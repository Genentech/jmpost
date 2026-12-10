# Run from the repository root: source("design/loo_gsf_prototype.R")
# Example-specific script: four-dimensional patient-level Laplace + PSIS.
# No longitudinal covariates; LongitudinalGSF retains arm/study grouping.
pkgload::load_all(helpers = FALSE, quiet = TRUE)
stopifnot(requireNamespace("numDeriv", quietly = TRUE),
          requireNamespace("statmod", quietly = TRUE))

# Set gsf_reuse_fit <- TRUE to reuse gsf_joint_data and gsf_fit in this session.
if (!exists("gsf_reuse_fit") || !gsf_reuse_fit) {
    set.seed(6129)
    gsf_sim <- SimJointData(
        design = list(SimGroup(50, "Arm-A", "Study-X"),
                      SimGroup(50, "Arm-B", "Study-X")),
        longitudinal = SimLongitudinalGSF(
            times = c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 2.5, 3),
            mu_b = log(60), mu_s = log(c(0.6, 0.4)),
            mu_g = log(c(0.25, 0.35)), mu_phi = qlogis(c(0.6, 0.5)),
            omega_b = 0.25, omega_s = 0.3, omega_g = 0.3,
            omega_phi = 0.4, sigma = 5, scaled_variance = FALSE,
            link_dsld = 0.015
        ),
        survival = SimSurvivalWeibullPH(
            lambda = 0.25, gamma = 1.2, time_max = 4,
            time_step = 1 / 365, lambda_censor = 0.05,
            beta_cat = c(A = 0, B = -0.1, C = 0.5), beta_cont = 0.3
        ), .silent = TRUE
    )
    # SimJointData retains the complete simulated schedule and marks which
    # observations precede death/censoring. Use only these in follow-up.
    gsf_long <- subset(gsf_sim@longitudinal, observed)
    gsf_joint_data <- DataJoint(
        subject = DataSubject(gsf_sim@survival, subject = "subject",
                              arm = "arm", study = "study"),
        survival = DataSurvival(gsf_sim@survival,
            formula = Surv(time, event) ~ cov_cat + cov_cont),
        longitudinal = DataLongitudinal(gsf_long, formula = sld ~ time,
                                       threshold = 5)
    )
    gsf_model <- JointModel(
        longitudinal = LongitudinalGSF(
            mu_bsld = prior_normal(log(60), 0.5),
            mu_ks = prior_normal(log(0.5), 0.5),
            mu_kg = prior_normal(log(0.3), 0.5),
            mu_phi = prior_normal(0, 0.8),
            omega_bsld = prior_lognormal(log(0.25), 0.5),
            omega_ks = prior_lognormal(log(0.3), 0.5),
            omega_kg = prior_lognormal(log(0.3), 0.5),
            omega_phi = prior_lognormal(log(0.4), 0.5),
            sigma = prior_lognormal(log(5), 0.5),
            centred = FALSE, scaled_variance = FALSE
        ),
        survival = SurvivalWeibullPH(
            lambda = prior_lognormal(log(0.25), 0.7),
            gamma = prior_lognormal(log(1.2), 0.4)
        ),
        link = linkDSLD(prior = prior_normal(0, 0.05))
    )
    gsf_fit_started <- proc.time()[[3]]
    gsf_samples <- sampleStanModel(
        gsf_model, data = gsf_joint_data, chains = 4, parallel_chains = 4,
        iter_warmup = 1000, iter_sampling = 1000, adapt_delta = 0.95,
        seed = 6130, sig_figs = 18, refresh = 250
    )
    gsf_fit <- cmdstanr::as.CmdStanMCMC(gsf_samples)
    gsf_fit_seconds <- proc.time()[[3]] - gsf_fit_started
}
print(gsf_fit$diagnostic_summary())
# Inspect Rhat/ESS for population and latent parameters.
gsf_parameter_summary <- gsf_fit$summary(variables = c(
    "lm_gsf_mu_bsld", "lm_gsf_mu_ks", "lm_gsf_mu_kg", "lm_gsf_mu_phi",
    "lm_gsf_omega_bsld", "lm_gsf_omega_ks", "lm_gsf_omega_kg",
    "lm_gsf_omega_phi", "lm_gsf_sigma", "link_dsld",
    "sm_weibull_ph_lambda", "sm_weibull_ph_gamma", "beta_os_cov",
    "lm_gsf_eta_tilde_bsld", "lm_gsf_eta_tilde_ks",
    "lm_gsf_eta_tilde_kg", "lm_gsf_eta_tilde_phi"
))
print(gsf_parameter_summary)
cat("Maximum parameter Rhat:", max(gsf_parameter_summary$rhat), "\n")
cat("Minimum parameter bulk ESS:", min(gsf_parameter_summary$ess_bulk), "\n")

# Retain 100 evenly spaced draws per chain for this computational prototype.
# gsf_draw_ids can instead select all 4,000 draws, or a smaller smoke-test set.
gsf_d <- as.list(gsf_joint_data)
gsf_draws <- posterior::as_draws_df(gsf_fit$draws())
if (!exists("gsf_draw_ids")) {
    gsf_draw_ids <- unlist(lapply(split(seq_len(nrow(gsf_draws)),
                                     gsf_draws$.chain), function(ids) {
        ids[seq.int(1, length(ids), length.out = 100)]
    }), use.names = FALSE)
}
gsf_chain_id <- as.integer(factor(gsf_draws$.chain[gsf_draw_ids]))
gsf_x <- as.matrix(as.data.frame(gsf_draws)[gsf_draw_ids, , drop = FALSE])
gsf_n_draws <- nrow(gsf_x)
gsf_n_subjects <- gsf_d$n_subjects
if (!exists("gsf_subject_ids")) gsf_subject_ids <- seq_len(gsf_n_subjects)
if (!exists("gsf_run_checks")) gsf_run_checks <- TRUE
# This batch option is for exploratory partial runs. LOOIC is only computed
# when all patients have been processed.
gsf_log_lik_laplace <- matrix(
    NA_real_, gsf_n_draws, gsf_n_subjects,
    dimnames = list(gsf_draw_ids, names(gsf_d$subject_to_index)[
        order(unname(gsf_d$subject_to_index))])
)
gsf_modes <- array(NA_real_, c(gsf_n_draws, gsf_n_subjects, 4))
gsf_hessians <- array(NA_real_, c(gsf_n_draws, gsf_n_subjects, 4, 4))
gsf_conditional_errors <- gsf_gradient_max <- gsf_start_gap <-
    gsf_log_lik_laplace
gsf_laplace_seconds <- gsf_check_seconds <- 0
if (gsf_run_checks) {
    n_assessments <- tabulate(gsf_d$subject_tumour_index, gsf_n_subjects)
    # Assessment-count extremes and quantiles, plus both event statuses.
    gsf_check_patient_ids <- unique(c(
        order(n_assessments)[round(seq(1, gsf_n_subjects, length.out = 6))],
        which(!seq_len(gsf_n_subjects) %in% gsf_d$subject_event_index)[1],
        gsf_d$subject_event_index[1]
    ))
    gsf_check_patient_ids <- intersect(gsf_check_patient_ids, gsf_subject_ids)
    gsf_check_draw_rows <- unique(unlist(lapply(
        split(seq_len(gsf_n_draws), gsf_chain_id), function(ids) {
            ids[unique(round(seq(1, length(ids), length.out = 2)))]
        }
    )))
    gsf_quadrature_orders <- c(1, 3, 5, 7, 9, 13, 17)
    gsf_quadrature_grids <- lapply(gsf_quadrature_orders, function(k) {
        rule <- statmod::gauss.quad.prob(k, dist = "normal")
        indices <- as.matrix(expand.grid(rep(list(seq_len(k)), 4)))
        nodes <- matrix(rule$nodes[indices], ncol = 4)
        log_weights <- rowSums(matrix(log(rule$weights[indices]), ncol = 4))
        list(nodes = nodes, log_weights = log_weights,
             log_normal = rowSums(matrix(dnorm(nodes, log = TRUE), ncol = 4)))
    })
    gsf_quadrature_checks <- list()
}

# Short local closures keep the patient/draw calculations visible in this
# script. These are not generic package functions.
gsf_log_sum_exp <- function(v) {
    a <- max(v)
    a + log(sum(exp(v - a)))
}
gsf_approx_started <- proc.time()[[3]]
for (i in gsf_subject_ids) {
    obs <- intersect(which(gsf_d$subject_tumour_index == i),
                     gsf_d$subject_tumour_index_obs)
    cens <- intersect(which(gsf_d$subject_tumour_index == i),
                      gsf_d$subject_tumour_index_cens)
    n_obs <- length(obs)
    n_cens <- length(cens)
    ii_obs <- seq_len(n_obs)
    ii_cens <- n_obs + seq_len(n_cens)
    ii_nodes <- n_obs + n_cens + seq_len(gsf_d$n_nodes)
    event <- as.integer(i %in% gsf_d$subject_event_index)
    time <- gsf_d$event_times[i]
    eval_times <- c(gsf_d$tumour_time[obs], gsf_d$tumour_time[cens],
                    time / 2 * (gsf_d$nodes + 1), time)
    arm <- gsf_d$subject_arm_index[i]
    study <- gsf_d$subject_study_index[i]
    for (s in seq_len(gsf_n_draws)) {
        mu <- gsf_x[s, c(paste0("lm_gsf_mu_bsld[", study, "]"),
                        paste0("lm_gsf_mu_", c("ks", "kg", "phi"),
                               "[", arm, "]"))]
        omega <- gsf_x[s, c(paste0("lm_gsf_omega_bsld[", study, "]"),
                           paste0("lm_gsf_omega_", c("ks", "kg", "phi"),
                                  "[", arm, "]"))]
        sigma <- gsf_x[s, "lm_gsf_sigma"]
        alpha <- gsf_x[s, "link_dsld"]
        lambda <- gsf_x[s, "sm_weibull_ph_lambda"]
        gamma <- gsf_x[s, "sm_weibull_ph_gamma"]
        covariate <- sum(gsf_d$os_cov_design[i, ] * gsf_x[s,
            paste0("beta_os_cov[", seq_len(gsf_d$p_os_cov_design), "]")])
        baseline_log_hazard <- log(lambda) + log(gamma) + covariate +
            (gamma - 1) * log(eval_times[ii_nodes])
        event_log_hazard <- if (event) {
            log(lambda) + log(gamma) + (gamma - 1) * log(time) + covariate
        } else 0
        # z has independent standard-normal priors. Integration is directly
        # in the non-centred Stan parameterisation, so there is no missing
        # lognormal/logit transform Jacobian to add.
        gsf_log_q <- function(z) {
            if (is.null(dim(z))) z <- matrix(z, nrow = 1)
            pars <- sweep(sweep(z, 2, omega, "*"), 2, mu, "+")
            b <- exp(pars[, 1])
            shrink <- exp(pars[, 2])
            growth <- exp(pars[, 3])
            phi <- 1e-10 + (1 - 2e-10) * plogis(pars[, 4])
            phi_mat <- matrix(phi, nrow(z), length(eval_times))
            phi_mat[, eval_times < 0] <- 0
            exp_s <- exp(outer(-shrink, eval_times))
            exp_g <- exp(outer(growth, eval_times))
            pred <- pmin(b * (phi_mat * exp_s + (1 - phi_mat) * exp_g),
                         8000)
            dsld <- pmin(b * ((1 - phi_mat) * growth * exp_g -
                             phi_mat * shrink * exp_s), 8000)
            # Additive Gaussian errors, matching scaled_variance=FALSE.
            pred_obs <- pred[, ii_obs, drop = FALSE]
            sd_obs <- matrix(sigma, nrow(z), n_obs)
            residual <- sweep(pred_obs, 2, gsf_d$tumour_value[obs], "-")
            ll <- rowSums(-0.5 * (residual / sd_obs)^2 - log(sd_obs) -
                          0.5 * log(2 * pi))
            if (n_cens > 0) {
                pred_cens <- pred[, ii_cens, drop = FALSE]
                # Stan currently evaluates log(Phi(...)) for these terms.
                ll <- ll + rowSums(matrix(log(pnorm(
                    (gsf_d$tumour_value_lloq - pred_cens) /
                        sigma
                )), nrow(z)))
            }
            node_hazard <- exp(sweep(alpha * dsld[, ii_nodes, drop = FALSE],
                                     2, baseline_log_hazard, "+"))
            cumulative_hazard <- if (time > 0) {
                time / 2 * as.vector(pmin(node_hazard, 10000) %*% gsf_d$weights)
            } else rep(0, nrow(z))
            ll <- ll - cumulative_hazard
            if (event) ll <- ll + event_log_hazard +
                alpha * dsld[, length(eval_times)]
            ans <- ll - 0.5 * rowSums(z^2) - 2 * log(2 * pi)
            ans[!is.finite(ans)] <- -Inf
            ans
        }
        z_original <- gsf_x[s, paste0("lm_gsf_eta_tilde_",
                              c("bsld", "ks", "kg", "phi"), "[", i, "]")]
        gsf_conditional_errors[s, i] <- gsf_log_q(z_original) -
            sum(dnorm(z_original, log = TRUE)) -
            gsf_x[s, paste0("log_lik[", i, "]")]

        laplace_started <- proc.time()[[3]]
        # Two starts: the joint-posterior latent draw and the prior mean.
        fits <- lapply(list(z_original, rep(0, 4)), function(start) {
            optim(start, function(z) -gsf_log_q(z), method = "BFGS",
                  control = list(reltol = 1e-12, maxit = 300))
        })
        valid <- vapply(fits, function(f) f$convergence == 0 &&
                         is.finite(f$value), logical(1))
        if (!any(valid)) stop("Optimisation failed: patient ", i, ", draw ", s)
        opt <- fits[valid][[which.min(vapply(fits[valid], `[[`, 0, "value"))]]
        gsf_start_gap[s, i] <- if (all(valid)) abs(fits[[1]]$value -
                                                fits[[2]]$value) else NA_real_
        mode <- opt$par
        hessian <- numDeriv::hessian(function(z) -gsf_log_q(z), mode)
        chol_h <- tryCatch(chol(hessian), error = function(e) NULL)
        if (is.null(chol_h)) {
            stop("Non-positive Hessian: patient ", i, ", draw ", s)
        }
        gradient <- numDeriv::grad(gsf_log_q, mode)
        gsf_gradient_max[s, i] <- max(abs(gradient))
        if (max(abs(gradient)) > 0.01) {
            stop("Mode not stationary: patient ", i, ", draw ", s)
        }
        gsf_log_lik_laplace[s, i] <- gsf_log_q(mode) + 2 * log(2 * pi) -
            sum(log(diag(chol_h)))
        gsf_modes[s, i, ] <- mode
        gsf_hessians[s, i, , ] <- hessian
        gsf_laplace_seconds <- gsf_laplace_seconds +
            proc.time()[[3]] - laplace_started
        # A small deterministic accuracy check, timed separately.
        if (gsf_run_checks && i %in% gsf_check_patient_ids &&
            s %in% gsf_check_draw_rows) {
            check_started <- proc.time()[[3]]
            transform <- backsolve(chol_h, diag(4))
            for (j in seq_along(gsf_quadrature_orders)) {
                grid <- gsf_quadrature_grids[[j]]
                z <- sweep(grid$nodes %*% t(transform), 2, mode, "+")
                log_integral <- -sum(log(diag(chol_h))) +
                    gsf_log_sum_exp(grid$log_weights + gsf_log_q(z) -
                                    grid$log_normal)
                gsf_quadrature_checks[[length(gsf_quadrature_checks) + 1]] <-
                    data.frame(patient = i, draw_row = s,
                               order = gsf_quadrature_orders[j],
                               log_integral = log_integral,
                               laplace = gsf_log_lik_laplace[s, i])
            }
            gsf_check_seconds <- gsf_check_seconds +
                proc.time()[[3]] - check_started
        }
    }
    message("GSF patient ", i, "/", gsf_n_subjects,
            "; accumulated Laplace time ", round(gsf_laplace_seconds), " s")
}
stopifnot(max(abs(gsf_conditional_errors[, gsf_subject_ids])) < 1e-7)

if (setequal(gsf_subject_ids, seq_len(gsf_n_subjects))) {
    likelihood <- exp(sweep(gsf_log_lik_laplace, 2,
                           apply(gsf_log_lik_laplace, 2, max), "-"))
    gsf_loo_laplace <- loo::loo(gsf_log_lik_laplace,
        r_eff = loo::relative_eff(likelihood, chain_id = gsf_chain_id))
    conditional_ll <- gsf_x[, paste0("log_lik[",
                              seq_len(gsf_n_subjects), "]"), drop = FALSE]
    conditional_likelihood <- exp(sweep(conditional_ll, 2,
                                       apply(conditional_ll, 2, max), "-"))
    gsf_loo_conditional <- loo::loo(conditional_ll, r_eff =
        loo::relative_eff(conditional_likelihood, chain_id = gsf_chain_id))
    print(gsf_loo_laplace)
    print(gsf_loo_conditional)
}

# Higher-order quadrature checks only the selected integrals, not exact CV.
if (gsf_run_checks && length(gsf_quadrature_checks) > 0) {
    gsf_quadrature_checks <- do.call(rbind, gsf_quadrature_checks)
    gsf_check_high <- subset(gsf_quadrature_checks, order == 17)
    gsf_check_high$laplace_error <- gsf_check_high$laplace -
        gsf_check_high$log_integral
    gsf_check_previous <- subset(gsf_quadrature_checks, order == 13)
    gsf_check_high$last_order_change <- gsf_check_high$log_integral -
        gsf_check_previous$log_integral
    print(gsf_check_high)
    cat("RMS Laplace log-integral error on checked cells:",
        sqrt(mean(gsf_check_high$laplace_error^2)), "\n")
    cat("Max |17-node minus 13-node log integral|:",
        max(abs(gsf_check_high$last_order_change)), "\n")
    stopifnot(max(abs(subset(gsf_quadrature_checks, order == 1)$log_integral -
                      subset(gsf_quadrature_checks,
                             order == 1)$laplace)) < 1e-8)
}
gsf_total_approx_seconds <- proc.time()[[3]] - gsf_approx_started
cat("Total approximation/check/LOO time (seconds):",
    gsf_total_approx_seconds, "\n")
cat("Laplace optimisation/Hessian time (seconds):", gsf_laplace_seconds, "\n")
cat("Quadrature check time (seconds):", gsf_check_seconds, "\n")
cat("Max likelihood reconstruction error:",
    max(abs(gsf_conditional_errors[, gsf_subject_ids])), "\n")
cat("Max mode gradient:", max(gsf_gradient_max[, gsf_subject_ids]), "\n")
cat("Max difference between starting points:",
    max(gsf_start_gap[, gsf_subject_ids], na.rm = TRUE), "\n")
# Objects remain in the session. To persist, save gsf_fit with $save_object(),
# and saveRDS() the matrices, modes, Hessians and timings to scratch.
