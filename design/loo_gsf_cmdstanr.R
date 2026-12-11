# Helpers for the opt-in comparison in loo_gsf_prototype.R.
# The default reduction uses non-centred GSF effects. Other prototypes supply
# their patient-local declarations by name and their conditional Stan prior.
gsf_patient_program <- function(model, profile_density = FALSE, draw_arguments = FALSE,
                                latent = NULL, conditional_prior = NULL) {
    blocks <- as.list(as.StanModule(model))
    declarations <- trimws(strsplit(blocks$parameters, "\n")[[1]])
    declarations <- declarations[nzchar(declarations)]
    pattern <- "^(vector(?:<[^>]+>)?\\[\\w+\\]|real(?:<[^>]+>)?) (\\w+);$"
    stopifnot(all(grepl(pattern, declarations, perl = TRUE)))
    names(declarations) <- sub(pattern, "\\2", declarations, perl = TRUE)
    if (is.null(latent)) {
        latent <- grep("^lm_gsf_eta_tilde_", names(declarations), value = TRUE)
        stopifnot(
            identical(latent, paste0("lm_gsf_eta_tilde_", c("bsld", "ks", "kg", "phi"))),
            all(declarations[latent] == paste0("vector[n_subjects] ", latent, ";")),
            all(paste0(latent, " ~ std_normal();") %in%
                    trimws(strsplit(blocks$model, "\n")[[1]]))
        )
        conditional_prior <- paste0("target += std_normal_lpdf(", latent, ");")
    }
    stopifnot(all(latent %in% names(declarations)), length(conditional_prior) > 0)
    fixed <- declarations[!names(declarations) %in% latent]

    # A censored patient has zero events and an empty event index.
    event_count <- "int<lower=1> n_subject_event;"
    stopifnot(grepl(event_count, blocks$data, fixed = TRUE))
    data <- sub(event_count, "int<lower=0> n_subject_event;", blocks$data,
                fixed = TRUE)
    # Drop hyperparameters of population priors when conditioning on a draw.
    data <- paste(grep("^\\s*real[^;]* prior_", strsplit(data, "\n")[[1]],
                       value = TRUE, invert = TRUE), collapse = "\n")
    block <- function(name, body) paste0(name, " {\n", paste(body, collapse = "\n"), "\n}")
    # With draw arguments the adapter supplies population values on their
    # fitted scale and optimises only the leading latent coordinates.
    fixed_data <- if (!draw_arguments) fixed
    fixed_args <- if (draw_arguments) sub("<[^>]+>", "", fixed)
    code <- paste(
        block("functions", blocks$functions),
        block("data", c(data, fixed_data)),
        block("transformed data", blocks$transformed_data),
        block("parameters", c(declarations[latent], fixed_args)),
        block("transformed parameters", blocks$transformed_parameters),
        block("model", c("target += log_lik[1];",
                         conditional_prior)),
        sep = "\n"
    )
    if (profile_density) code <- gsf_profile_stan(code)
    list(code = code, fixed = fixed)
}

# Wrap statements in place so the profiled model uses the same expressions.
gsf_profile_stan <- function(code) {
    # Use a capture for the complete statement in the replacement.
    wrap <- function(code, name, pattern) {
        pattern <- paste0("(", pattern, ")")
        matches <- gregexpr(pattern, code, perl = TRUE)[[1]]
        stopifnot(length(matches) == 1L, matches[1] > 0L)
        sub(pattern, paste0('profile("', name, '") {\n\\1\n}'),
            code, perl = TRUE)
    }
    code <- wrap(code, "trajectory", "Ypred = sld\\([^;]+;")
    code <- wrap(code, "observations",
                 "long_obvs_log_lik\\[subject_tumour_index_obs\\] = [^;]+;")
    code <- wrap(code, "below_quantification",
                 "long_obvs_log_lik\\[subject_tumour_index_cens\\] = [^;]+;")
    code <- wrap(code, "survival_integral",
                 "log_surv_fit_at_obs_times\\[time_positive_index\\] \\+= [^;]+;")
    code <- wrap(code, "event_hazard",
                 "os_subj_log_lik\\[subject_event_index\\] \\+= [^;]+;")
    # Keep the declarations in the enclosing scope for subsequent use.
    hazard_sections <- c(log_baseline = "baseline_hazard",
                         lm_link_contribution = "link_contribution")
    for (variable in names(hazard_sections)) {
        declaration <- paste0("matrix[rows(time), cols(time)] ", variable)
        stopifnot(grepl(paste0(declaration, " ="), code, fixed = TRUE))
        code <- sub(paste0(declaration, " ="),
                    paste0(declaration, ";\n", variable, " ="), code, fixed = TRUE)
        code <- wrap(code, hazard_sections[[variable]], paste0(variable, " = [^;]+;"))
    }
    code
}

gsf_patient_data <- function(d, i) {
    rows <- which(d$subject_tumour_index == i)
    obs <- which(rows %in% d$subject_tumour_index_obs)
    cens <- which(rows %in% d$subject_tumour_index_cens)
    stopifnot(length(obs) > 0)
    d$n_subjects <- 1L
    d$subject_arm_index <- d$subject_arm_index[i]
    d$subject_study_index <- d$subject_study_index[i]
    d$subject_event_index <- if (i %in% d$subject_event_index) 1L else integer()
    d$n_subject_event <- length(d$subject_event_index)
    d$event_times <- d$event_times[i]
    d$os_cov_design <- d$os_cov_design[i, , drop = FALSE]
    d$tumour_value <- d$tumour_value[rows]
    d$tumour_time <- d$tumour_time[rows]
    d$n_tumour_all <- length(rows)
    d$n_tumour_obs <- length(obs)
    d$n_tumour_cens <- length(cens)
    d$subject_tumour_index <- rep(1L, length(rows))
    d$subject_tumour_index_obs <- obs
    d$subject_tumour_index_cens <- cens
    for (group in c("all", "obs", "cens")) {
        count <- d[[paste0("n_tumour_", group)]]
        suffix <- paste0("_mat_inds_", group, "_y")
        d[[paste0("n", suffix)]] <- c(count, count, 2L)
        d[[paste0("w", suffix)]] <- rep(1, count)
        d[[paste0("v", suffix)]] <- seq_len(count)
        d[[paste0("u", suffix)]] <- c(1L, count + 1L)
    }
    d
}

gsf_patient_population <- function(fixed, d, draw) {
    lapply(fixed, function(declaration) {
        name <- sub("^.* (\\w+);$", "\\1", declaration)
        if (startsWith(declaration, "real")) {
            return(unname(draw[[name]]))
        }
        size <- sub("^.*\\[(\\w+)\\].*$", "\\1", declaration)
        # Preserve one-element vectors when CmdStanR serialises the data.
        array(unname(draw[paste0(name, "[", seq_len(d[[size]]), "]")]))
    })
}

gsf_init_batch_methods <- function(fit, profile_density = FALSE) {
    # Extend the same translation unit that CmdStanR uses for model methods.
    # These implementation details are specific to the design prototype.
    methods <- fit$runset$model_methods_env()
    stopifnot(is.environment(methods), length(methods$hpp_code_) > 0)
    code <- c(
        if (profile_density) "#define JMPOST_PROFILE_DENSITY",
        methods$hpp_code_,
        readLines(system.file("include", "model_methods.cpp",
                              package = "cmdstanr", mustWork = TRUE)),
        readLines("design/loo_gsf_batch.cpp")
    )
    cmdstanr:::rcpp_source_stan(paste(code, collapse = "\n"), methods)
    fit$init_model_methods()

    # CmdStanR refreshes this pointer in place when patient data change.
    active <- fit$.__enclos_env__$private$model_methods_env_
    stopifnot(is.environment(active), is.function(active$gsf_log_prob_rows))
    function(nodes) {
        if (profile_density) active$gsf_density_profile(TRUE)
        values <- active$gsf_log_prob_rows(active$model_ptr_, nodes)
        if (profile_density) {
            attr(values, "stan_profile") <- active$gsf_density_profile(FALSE)
        }
        values
    }
}

gsf_compiled_cell <- function(fit, z_original, log_q_r, grids, orders,
                              batch_log_q = NULL) {
    log_prob <- fit$log_prob
    grad_log_prob <- fit$grad_log_prob
    log_q <- function(z) log_prob(z, jacobian = FALSE)
    grad_q <- function(z) as.numeric(grad_log_prob(z, jacobian = FALSE))
    started <- proc.time()[[3]]
    fits <- lapply(list(z_original, rep(0, 4)), function(start) {
        optim(start, function(z) -log_q(z), function(z) -grad_q(z),
              method = "BFGS", control = list(reltol = 1e-12, maxit = 300))
    })
    valid <- Filter(function(f) f$convergence == 0 && is.finite(f$value), fits)
    stopifnot(length(valid) > 0)
    mode <- valid[[which.min(vapply(valid, `[[`, 0, "value"))]]$par
    hessian <- optimHess(mode, function(z) -log_q(z), function(z) -grad_q(z))
    chol_h <- chol(hessian)
    laplace <- log_q(mode) + 2 * log(2 * pi) - sum(log(diag(chol_h)))
    laplace_seconds <- proc.time()[[3]] - started

    probes <- rbind(z_original, rep(0, 4), mode, mode + c(0.3, -0.2, 0.1, 0.4))
    scalar_density <- apply(probes, 1, log_q)
    density_error <- max(abs(scalar_density - log_q_r(probes)))
    batch_error <- if (is.null(batch_log_q)) {
        NA_real_
    } else {
        max(abs(batch_log_q(probes) - scalar_density))
    }
    gradient_error <- max(apply(probes, 1, function(z) {
        max(abs(grad_q(z) - numDeriv::grad(log_q_r, z)))
    }))
    stationarity <- max(abs(grad_q(mode)))

    setup_started <- as.numeric(Sys.time())
    transform <- backsolve(chol_h, diag(4))
    log_det <- sum(log(diag(chol_h)))
    setup_seconds <- as.numeric(Sys.time()) - setup_started
    timings <- lapply(grids, function(grid) {
        started <- as.numeric(Sys.time())
        z <- sweep(grid$nodes %*% t(transform), 2, mode, "+")
        nodes_ready <- as.numeric(Sys.time())
        log_q_nodes <- if (is.null(batch_log_q)) {
            vapply(seq_len(nrow(z)), function(j) log_q(z[j, ]), 0)
        } else {
            batch_log_q(z)
        }
        density_ready <- as.numeric(Sys.time())
        log_integral <- -log_det +
            gsf_log_sum_exp(grid$log_weights + log_q_nodes - grid$log_normal)
        sum_ready <- as.numeric(Sys.time())
        profile <- attr(log_q_nodes, "stan_profile")
        if (!is.null(profile)) {
            sections <- c("trajectory", "observations", "below_quantification",
                          "survival_integral", "event_hazard", "baseline_hazard",
                          "link_contribution")
            section_seconds <- setNames(numeric(length(sections)), sections)
            section_seconds[names(profile)] <- profile
            stan_seconds <- attr(log_q_nodes, "stan_seconds")
            wrapper_seconds <- density_ready - nodes_ready - stan_seconds
            profile <- c(stan_seconds = stan_seconds,
                         wrapper_seconds = wrapper_seconds, section_seconds)
        }
        c(log_integral = log_integral,
          node_seconds = nodes_ready - started,
          density_seconds = density_ready - nodes_ready,
          sum_seconds = sum_ready - density_ready, profile)
    })
    timings <- as.data.frame(do.call(rbind, timings))
    timings$node_seconds[1] <- timings$node_seconds[1] + setup_seconds
    data.frame(
        order = orders, timings, laplace = laplace,
        density_error = density_error, batch_error = batch_error,
        gradient_error = gradient_error,
        stationarity = stationarity, laplace_seconds = laplace_seconds,
        quadrature_seconds = rowSums(timings[c("node_seconds", "density_seconds",
                                               "sum_seconds")])
    )
}
