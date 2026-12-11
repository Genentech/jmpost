# Run from the repository root. Reuse the existing GSF one-patient reduction.
source("design/loo_gsf_cmdstanr.R")

compile_patient_laplace <- function(model, latent = NULL, conditional_prior = NULL) {
    program <- gsf_patient_program(model, draw_arguments = TRUE, latent = latent,
                                   conditional_prior = conditional_prior)
    src <- tempfile(fileext = ".stan")
    hpp <- tempfile(fileext = ".hpp")
    on.exit(unlink(c(src, hpp)))
    writeLines(program$code, src)
    stanc <- file.path(cmdstanr::cmdstan_path(), "bin", "stanc")
    flags <- c("--name=patient", paste0("--o=", shQuote(hpp)), shQuote(src))
    status <- system2(stanc, flags)
    stopifnot(status == 0)
    info <- jsonlite::fromJSON(paste(system2(stanc, c("--info", shQuote(src)),
        stdout = TRUE), collapse = "\n"), simplifyVector = FALSE)
    env <- new.env(parent = globalenv())
    # Mixed-mode overloads must be visible when the model templates are parsed.
    code <- c("#include <stan/math/mix.hpp>", readLines(hpp, warn = FALSE),
              readLines("design/loo_stan_laplace.cpp"))
    cmdstanr:::rcpp_source_stan(paste(code, collapse = "\n"), env)
    list(kernel = env$stan_patient_laplace, fixed = program$fixed,
         inputs = info$inputs,
         latent = setdiff(names(info$parameters), names(program$fixed)))
}

gsf_stan_laplace <- function(fit, joint_data, compiled, per_chain = 100L,
                             ad_hessian = TRUE) {
    d <- as.list(joint_data)
    patient_stan_laplace(fit, d, compiled, per_chain, ad_hessian)
}

patient_stan_laplace <- function(fit, d, compiled, per_chain, ad_hessian = TRUE,
                                 subject_matrices = character(),
                                 unconstrain = identity,
                                 log_prior_jacobian = function(z, x, patient)
                                     colSums(matrix(dnorm(z, log = TRUE), nrow(z)))) {
    started <- proc.time()[[3]]
    latent <- compiled$latent
    fixed_names <- unlist(lapply(compiled$fixed, function(decl) {
        name <- sub("^.* (\\w+);$", "\\1", decl)
        if (startsWith(decl, "real")) return(name)
        size <- sub("^.*\\[(\\w+)\\].*$", "\\1", decl)
        if (d[[size]] == 0L) return(character())
        paste0(name, "[", seq_len(d[[size]]), "]")
    }), use.names = FALSE)
    draws <- fit$draws(c(latent, fixed_names, "log_lik"))
    stopifnot(per_chain >= 1, per_chain <= dim(draws)[1])
    ids <- as.integer(seq(1, dim(draws)[1], length.out = per_chain))
    x <- posterior::as_draws_matrix(posterior::subset_draws(draws, iteration = ids))
    x <- unclass(x)  # Use ordinary matrix subsetting, including dimension drops.
    chain <- rep(seq_len(dim(draws)[2]), each = length(ids))
    population <- t(x[, fixed_names, drop = FALSE])
    marginal <- matrix(NA_real_, nrow(x), d$n_subjects,
                       dimnames = list(NULL, names(sort(d$subject_to_index))))
    max_error <- max_gradient <- 0
    data_file <- tempfile(fileext = ".json")
    on.exit(unlink(data_file))
    for (i in seq_len(d$n_subjects)) {
        patient <- gsf_patient_data(d, i)
        for (nm in subject_matrices) patient[[nm]] <- d[[nm]][i, , drop = FALSE]
        # Preserve singleton vector dimensions using stanc’s input metadata.
        patient <- patient[names(compiled$inputs)]
        cmdstanr::write_stan_json(patient, data_file, variables = compiled$inputs)
        sampled <- t(x[, paste0(latent, "[", i, "]"), drop = FALSE])
        z <- unconstrain(sampled)
        ans <- compiled$kernel(data_file, population, z, ad_hessian)
        marginal[, i] <- ans[, 1]
        original <- x[, paste0("log_lik[", i, "]")] +
            log_prior_jacobian(z, x, patient)
        max_error <- max(max_error, abs(ans[, 2] - original))
        max_gradient <- max(max_gradient, ans[, 3])
    }
    if (max_error >= 1e-7 || max_gradient >= 0.001 || !all(is.finite(marginal))) {
        stop(sprintf("Validation failed: maximum density error %g, mode gradient %g",
                     max_error, max_gradient))
    }
    likelihood <- exp(sweep(marginal, 2, apply(marginal, 2, max), "-"))
    loo <- loo::loo(marginal, r_eff = loo::relative_eff(likelihood, chain_id = chain))
    list(log_lik = marginal, loo = loo, conditional_error = max_error,
         mode_gradient = max_gradient, seconds = proc.time()[[3]] - started)
}
