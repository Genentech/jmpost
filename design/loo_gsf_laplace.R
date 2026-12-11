# Source from the repository root. Compile once per session, outside the timer.
gsf_compile_laplace <- function() {
    env <- new.env(parent = globalenv())
    cmdstanr:::rcpp_source_stan(
        paste(readLines("design/loo_gsf_laplace.cpp"), collapse = "\n"), env
    )
    env$gsf_patient_laplace
}

# Specialised to the non-centred, additive-error GSF/Weibull/DSLD example.
gsf_fast_laplace <- function(fit, joint_data, kernel, per_chain = 100L) {
    started <- proc.time()[[3]]
    stopifnot(any(grepl("safe_inv_logit(lm_gsf_psi_phi_logit, 0)",
                        fit$code(), fixed = TRUE)))
    d <- as.list(joint_data)
    effects <- c("bsld", "ks", "kg", "phi")
    variables <- c(unlist(lapply(c("mu", "omega", "eta_tilde"), function(type)
        paste0("lm_gsf_", type, "_", effects))), "lm_gsf_sigma", "link_dsld",
        "sm_weibull_ph_lambda", "sm_weibull_ph_gamma", "beta_os_cov", "log_lik")
    draws <- fit$draws(variables)
    stopifnot(per_chain >= 1, per_chain <= dim(draws)[1])
    ids <- as.integer(seq(1, dim(draws)[1], length.out = per_chain))
    x <- posterior::as_draws_matrix(posterior::subset_draws(draws, iteration = ids))
    chain <- rep(seq_len(dim(draws)[2]), each = length(ids))
    cols <- function(prefix, idx) paste0(prefix, "[", idx, "]")
    covariate <- x[, cols("beta_os_cov", seq_len(d$p_os_cov_design)), drop = FALSE] %*%
        t(d$os_cov_design)
    log_base <- log(x[, "sm_weibull_ph_lambda"]) + log(x[, "sm_weibull_ph_gamma"])
    marginal <- matrix(NA_real_, nrow(x), d$n_subjects,
                       dimnames = list(NULL, names(sort(d$subject_to_index))))
    max_error <- max_gradient <- 0
    prepared <- proc.time()[[3]]
    for (i in seq_len(d$n_subjects)) {
        group <- c(d$subject_study_index[i], rep(d$subject_arm_index[i], 3))
        pars <- function(type) cols(paste0("lm_gsf_", type, "_", effects), group)
        pop <- cbind(x[, c(pars("mu"), pars("omega"), "lm_gsf_sigma", "link_dsld")],
                     log_base + covariate[, i], x[, "sm_weibull_ph_gamma"])
        sampled <- x[, cols(paste0("lm_gsf_eta_tilde_", effects), i)]
        rows <- which(d$subject_tumour_index == i)
        obs <- intersect(rows, d$subject_tumour_index_obs)
        rows <- c(obs, intersect(rows, d$subject_tumour_index_cens))
        time <- d$event_times[i]
        event <- i %in% d$subject_event_index
        nodes <- if (time > 0) time / 2 * (1 + d$nodes) else numeric()
        weights <- if (time > 0) time / 2 * d$weights else numeric()
        ans <- kernel(t(pop), t(sampled), d$tumour_time[rows], d$tumour_value[rows],
                      length(obs), d$tumour_value_lloq, c(nodes, if (event) time),
                      weights, event)
        marginal[, i] <- ans[, 1]
        max_error <- max(max_error, abs(ans[, 2] - x[, cols("log_lik", i)]))
        max_gradient <- max(max_gradient, ans[, 3])
    }
    integrated <- proc.time()[[3]]
    stopifnot(max_error < 1e-7, max_gradient < 0.001, all(is.finite(marginal)))
    likelihood <- exp(sweep(marginal, 2, apply(marginal, 2, max), "-"))
    loo <- loo::loo(marginal, r_eff = loo::relative_eff(likelihood, chain_id = chain))
    list(log_lik = marginal, loo = loo, conditional_error = max_error,
         mode_gradient = max_gradient, seconds = c(prepare = prepared - started,
         laplace = integrated - prepared, psis = proc.time()[[3]] - integrated,
         total = proc.time()[[3]] - started))
}
