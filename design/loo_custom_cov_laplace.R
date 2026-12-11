# Run from the repo root after the fitting section of custom-cov-model.qmd,
# with its model, joint_data, fit and custom R methods available.
source("design/loo_stan_laplace.R")

compile_wang_laplace <- function(model) {
    # Use the author's source fragment. Composition also adds the shared
    # observation likelihood to the installed longitudinal module.
    effects <- c("baseline_idv", "shrinkage_idv", "growth_idv")
    declarations <- trimws(strsplit(as.list(as.StanModule(model))$parameters,
                                    "\n")[[1]])
    stopifnot(all(paste0("vector<lower=0>[n_subjects] ", effects, ";") %in%
                  declarations))
    fragment <- StanModule("vignettes/custom-cov-model.stan")
    compiled <- compile_patient_laplace(model, effects, as.list(fragment)$model)
    compiled$model <- model
    compiled
}

wang_stan_laplace <- function(fit, joint_data, compiled, per_chain = 100L,
                              ad_hessian = TRUE) {
    d <- as_stan_list(joint_data, model = compiled$model)
    # Independent check on the log coordinates: lognormal density plus the
    # transform Jacobian reduces to a normal density at each log effect.
    check_prior <- function(z, x, patient) {
        location <- function(intercept, beta, design) {
            cols <- paste0(beta, "[", seq_len(ncol(design)), "]")
            x[, intercept] + drop(x[, cols, drop = FALSE] %*% t(design))
        }
        dnorm(z[1, ], location("log_mu_baseline", "beta_baseline",
              patient$baseline_cov_design), x[, "sigma_baseline"], log = TRUE) +
            dnorm(z[2, ], log(x[, "mu_shrinkage"]), x[, "sigma_shrinkage"], log = TRUE) +
            dnorm(z[3, ], location("log_mu_growth", "beta_growth",
                  patient$growth_cov_design), x[, "sigma_growth"], log = TRUE)
    }
    patient_stan_laplace(fit, d, compiled, per_chain, ad_hessian,
                         c("baseline_cov_design", "growth_cov_design"),
                         unconstrain = log, log_prior_jacobian = check_prior)
}
