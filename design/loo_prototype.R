# Run from the repository root: source("design/loo_prototype.R")
# Example-specific exploration, not a package API. Only the random slope is
# integrated out; population parameters retain their full-data posterior draws.
pkgload::load_all(helpers = FALSE, quiet = TRUE)
stopifnot(requireNamespace("bridgesampling", quietly = TRUE))

# Set reuse_prototype_fit <- TRUE only when the example objects below already
# exist in this session (useful for rerunning with more bridge draws).
if (!exists("reuse_prototype_fit") || !reuse_prototype_fit) {
    set.seed(129)
    sim_data <- SimJointData(
        design = list(
            SimGroup(50, "Arm-A", "Study-X"),
            SimGroup(50, "Arm-B", "Study-X")
        ),
        longitudinal = SimLongitudinalRandomSlope(
            times = c(1, 20, 50, 100, 150, 200, 250, 300),
            intercept = 30,
            slope_mu = c(1, 2),
            slope_sigma = 0.2,
            sigma = 20,
            link_dsld = 0.1
        ),
        survival = SimSurvivalWeibullPH(
            lambda = 1 / 300,
            gamma = 0.97,
            time_max = 2000,
            time_step = 1,
            lambda_cen = 1 / 9000,
            beta_cat = c(
                "A" = 0,
                "B" = -0.1,
                "C" = 0.5
            ),
            beta_cont = 0.3
        )
    )
    os_data <- sim_data@survival
    long_data <- sim_data@longitudinal

    joint_data <- DataJoint(
        subject = DataSubject(
            data = os_data,
            subject = "subject",
            arm = "arm",
            study = "study"
        ),
        survival = DataSurvival(
            data = os_data,
            formula = Surv(time, event) ~ cov_cat + cov_cont
        ),
        longitudinal = DataLongitudinal(
            data = long_data,
            formula = sld ~ time,
            threshold = 5
        )
    )
    simple_model <- JointModel(
        longitudinal = LongitudinalRandomSlope(),
        survival = SurvivalWeibullPH(),
        link = linkDSLD()
    )
    mcmc_results <- sampleStanModel(
        simple_model,
        data = joint_data,
        iter_sampling = 500,
        iter_warmup = 500,
        chains = 1,
        parallel_chains = 1,
        seed = 1443422138, # Fixed for the recorded prototype comparison.
        sig_figs = 18 # Retain precision for the R/Stan likelihood check.
    )
    stanmod <- cmdstanr::as.CmdStanMCMC(mcmc_results)
}

# Settings: use every posterior draw and every patient by default.
# A quick smoke run can set prototype_draw_ids <- seq_len(20) beforehand.
d <- as.list(joint_data)
all_draws <- posterior::as_draws_matrix(stanmod$draws())
all_draws <- matrix(as.numeric(all_draws), nrow(all_draws),
                    dimnames = dimnames(all_draws))
if (!exists("prototype_draw_ids")) {
    prototype_draw_ids <- seq_len(nrow(all_draws))
}
if (!exists("prototype_bridge_draws")) prototype_bridge_draws <- 1000L
stopifnot(length(prototype_draw_ids) >= 10, prototype_bridge_draws >= 100)
x <- all_draws[prototype_draw_ids, , drop = FALSE]
chain_id <- posterior::as_draws_df(stanmod$draws())$.chain[
    prototype_draw_ids
]
subjects <- seq_len(d$n_subjects)
subject_names <- names(d$subject_to_index)[
    order(unname(d$subject_to_index))
]
log_lik_laplace <- log_lik_bridge <- log_lik_quad <- matrix(
    NA_real_, nrow(x), length(subjects),
    dimnames = list(prototype_draw_ids, subject_names)
)
bridge_iterations <- bridge_relative_mse <- conditional_acceptance <-
    log_lik_bridge
conditional_error <- numeric()
set.seed(7319)
started <- proc.time()[[3]]

# Each loop constructs q(b) = p(y_long_i, y_surv_i | b, theta) p(b | theta).
# Constants matter: a whole-model marginal likelihood is NOT the input to loo.
for (i in subjects) {
    obs <- intersect(which(d$subject_tumour_index == i),
                     d$subject_tumour_index_obs)
    cens <- intersect(which(d$subject_tumour_index == i),
                      d$subject_tumour_index_cens)
    tt <- d$tumour_time[obs]
    yy <- d$tumour_value[obs]
    tc <- d$tumour_time[cens]
    event <- as.integer(i %in% d$subject_event_index)
    time <- d$event_times[i]
    arm <- d$subject_arm_index[i]
    study <- d$subject_study_index[i]

    for (s in seq_len(nrow(x))) {
        a <- x[s, paste0("lm_rs_intercept[", study, "]")]
        mu <- x[s, paste0("lm_rs_slope_mu[", arm, "]")]
        tau <- x[s, paste0("lm_rs_slope_sigma[", arm, "]")]
        sigma <- x[s, "lm_rs_sigma"]
        alpha <- x[s, "link_dsld"]
        lambda <- x[s, "sm_weibull_ph_lambda"]
        gamma <- x[s, "sm_weibull_ph_gamma"]
        beta <- x[s, paste0("beta_os_cov[",
                           seq_len(d$p_os_cov_design), "]")]
        covariate <- sum(d$os_cov_design[i, ] * beta)
        # Preserve Stan's Gauss-Legendre integration and hazard cap rather
        # than replacing it with the analytic Weibull cumulative hazard.
        node_log_hazard <- log(lambda) + log(gamma) + covariate +
            (gamma - 1) * log(time / 2 * (d$nodes + 1))
        log_hazard_at_event <- if (event) {
            log(lambda) + log(gamma) + (gamma - 1) * log(time) + covariate
        } else 0
        log_remainder <- function(b) {
            cumulative_hazard <- if (time > 0) {
                time / 2 * as.vector(pmin(
                    exp(outer(alpha * b, node_log_hazard, "+")), 10000
                ) %*% d$weights)
            } else rep(0, length(b))
            ans <- -cumulative_hazard
            for (j in seq_along(tc)) {
                ans <- ans + pnorm(d$tumour_value_lloq,
                                  a + b * tc[j], sigma, log.p = TRUE)
            }
            ans
        }

        # Complete the square for the Gaussian prior, observed longitudinal
        # likelihood and event's linear alpha*b term. This gives a NORMALISED
        # Gaussian envelope, with the remaining exp(-H)*censoring factors <= 1.
        precision <- 1 / tau^2 + sum(tt^2) / sigma^2
        envelope_sd <- 1 / sqrt(precision)
        envelope_mean <- (mu / tau^2 + sum(tt * (yy - a)) / sigma^2 +
                          event * alpha) / precision
        log_constant <- -log(tau) - 0.5 * log(2 * pi) -
            length(tt) * (log(sigma) + 0.5 * log(2 * pi)) -
            0.5 * (mu^2 / tau^2 + sum((yy - a)^2) / sigma^2) +
            event * log_hazard_at_event +
            0.5 * envelope_mean^2 * precision +
            log(envelope_sd) + 0.5 * log(2 * pi)
        # Work in standardised slope coordinates z, including db/dz.
        log_q_z <- function(z) {
            log_constant + dnorm(z, log = TRUE) +
                log_remainder(envelope_mean + envelope_sd * z)
        }

        # Check the independently reconstructed conditional likelihood
        # against the original Stan-generated quantity, for every matrix cell.
        b_original <- x[s, paste0("lm_rs_ind_rnd_slope[", i, "]")]
        z_original <- (b_original - envelope_mean) / envelope_sd
        reconstructed <- log_q_z(z_original) - log(envelope_sd) -
            dnorm(b_original, mu, tau, log = TRUE)
        conditional_error <- c(conditional_error,
            reconstructed - x[s, paste0("log_lik[", i, "]")])

        # Laplace: log q_z(mode) + log(2*pi)/2 - log(H)/2.
        opt <- optim(0, function(z) -log_q_z(z), method = "BFGS",
                     control = list(reltol = 1e-12))
        stopifnot(opt$convergence == 0)
        mode_z <- opt$par
        hessian <- as.numeric(optimHess(mode_z, function(z) -log_q_z(z)))
        stopifnot(is.finite(hessian), hessian > 0)
        peak <- log_q_z(mode_z)
        log_lik_laplace[s, i] <- peak + 0.5 * log(2 * pi / hessian)

        # Independent 1D quadrature reference, centred/scaled at the mode.
        quad <- integrate(function(u) {
            exp(log_q_z(mode_z + u / sqrt(hessian)) - peak)
        }, -Inf, Inf, rel.tol = 1e-9, stop.on.error = TRUE)
        log_lik_quad[s, i] <- peak - 0.5 * log(hessian) + log(quad$value)

        # Independent Metropolis sampler for p(z | patient data, theta).
        # A t(5) proposal centred at the conditional mode has heavier tails
        # than the approximately Gaussian target. Evaluate proposals in one
        # vectorised call. This also handles very long survival times, where
        # rejection from the longitudinal-only posterior can be inefficient.
        burnin <- 200L
        proposal_sd <- 1 / sqrt(hessian)
        proposals <- mode_z + proposal_sd * rt(
            burnin + prototype_bridge_draws, df = 5
        )
        log_weights <- log_q_z(proposals) -
            dt((proposals - mode_z) / proposal_sd, df = 5, log = TRUE) +
            log(proposal_sd)
        current <- mode_z
        current_weight <- peak - dt(0, df = 5, log = TRUE) + log(proposal_sd)
        conditional_chain <- numeric(length(proposals))
        n_accepted <- 0L
        log_uniform <- log(runif(length(proposals)))
        for (r in seq_along(proposals)) {
            if (log_uniform[r] < log_weights[r] - current_weight) {
                current <- proposals[r]
                current_weight <- log_weights[r]
                n_accepted <- n_accepted + 1L
            }
            conditional_chain[r] <- current
        }
        conditional_acceptance[s, i] <- n_accepted / length(proposals)
        conditional_samples <- matrix(
            tail(conditional_chain, prototype_bridge_draws), ncol = 1,
            dimnames = list(NULL, "z")
        )
        bridge <- bridgesampling::bridge_sampler(
            samples = conditional_samples,
            log_posterior = function(pars, data) log_q_z(pars[[1]]),
            data = NULL, lb = c(z = -Inf), ub = c(z = Inf),
            method = "normal", use_neff = TRUE, silent = TRUE
        )
        log_lik_bridge[s, i] <- bridge$logml
        bridge_iterations[s, i] <- bridge$niter
        bridge_relative_mse[s, i] <- bridgesampling::error_measures(
            bridge
        )$re2
        stopifnot(is.finite(bridge$logml), bridge$niter < 1000)
    }
    message("Patient ", i, "/", length(subjects), "; elapsed ",
            round(proc.time()[[3]] - started), " s")
}
stopifnot(max(abs(conditional_error)) < 1e-7)

# Account for autocorrelation in the OUTER full-model posterior draws.
# Column centring avoids underflow without changing relative_eff.
logo <- lapply(list(bridge = log_lik_bridge, laplace = log_lik_laplace,
                   quadrature = log_lik_quad), function(ll) {
    likelihood <- exp(sweep(ll, 2, apply(ll, 2, max), "-"))
    r_eff <- loo::relative_eff(likelihood, chain_id = chain_id)
    loo::loo(ll, r_eff = r_eff)
})
naive_logo <- stanmod$loo()
print(naive_logo)
for (method in names(logo)) {
    cat("\n", method, "\n")
    print(logo[[method]])
}
# Paired differences are approximation differences for the SAME model,
# not evidence of a difference in model predictive quality.
approximation_summary <- do.call(rbind, lapply(
    c("bridge", "laplace"), function(method) {
        ll <- if (method == "bridge") log_lik_bridge else log_lik_laplace
        diff <- ll - log_lik_quad
        elpd_diff <- logo[[method]]$pointwise[, "elpd_loo"] -
            logo$quadrature$pointwise[, "elpd_loo"]
        data.frame(method, mean_log_integral_error = mean(diff),
                   rms_log_integral_error = sqrt(mean(diff^2)),
                   max_abs_log_integral_error = max(abs(diff)),
                   elpd = logo[[method]]$estimates["elpd_loo", "Estimate"],
                   looic = logo[[method]]$estimates["looic", "Estimate"],
                   elpd_difference_from_quadrature = sum(elpd_diff),
                   max_abs_patient_elpd_difference = max(abs(elpd_diff)))
    }
))
print(approximation_summary, row.names = FALSE)
cat("Max conditional likelihood reconstruction error:",
    max(abs(conditional_error)), "\n")
cat("Min conditional MCMC acceptance:", min(conditional_acceptance), "\n")
cat("Max bridge iterations:", max(bridge_iterations), "\n")
cat("Max bridge estimated relative MSE:", max(bridge_relative_mse), "\n")
# Retain all matrices and diagnostics in this session. Optional persistence:
# saveRDS(list(logo = logo, summary = approximation_summary,
#              bridge = log_lik_bridge, laplace = log_lik_laplace,
#              quadrature = log_lik_quad), "<local scratch path>.rds")
