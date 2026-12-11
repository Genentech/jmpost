// Appended to CmdStanR's model-method translation unit by the GSF prototype.
// [[Rcpp::export]]
Rcpp::NumericVector gsf_log_prob_rows(SEXP model_ptr,
                                     const Rcpp::NumericMatrix& nodes) {
    Rcpp::XPtr<stan::model::model_base> model(model_ptr);
    if (model.get() == nullptr)
        Rcpp::stop("The Stan model pointer is null.");
    if (static_cast<size_t>(nodes.ncol()) != model->num_params_r())
        Rcpp::stop("The node matrix must have one column per Stan parameter.");

    Eigen::VectorXd z(nodes.ncol());
    Rcpp::NumericVector log_density(nodes.nrow());
#ifdef JMPOST_PROFILE_DENSITY
    using clock = std::chrono::steady_clock;
    clock::duration density_time{};
#endif
    for (R_xlen_t i = 0; i < nodes.nrow(); ++i) {
        if (i % 1024 == 0)
            Rcpp::checkUserInterrupt();
        for (int j = 0; j < nodes.ncol(); ++j)
            z[j] = nodes(i, j);
        // Full double-precision density in unconstrained coordinates.
#ifdef JMPOST_PROFILE_DENSITY
        const auto density_start = clock::now();
#endif
        log_density[i] = model->log_prob(z, &Rcpp::Rcout);
#ifdef JMPOST_PROFILE_DENSITY
        density_time += clock::now() - density_start;
#endif
    }
#ifdef JMPOST_PROFILE_DENSITY
    log_density.attr("stan_seconds") =
        std::chrono::duration<double>(density_time).count();
#endif
    return log_density;
}

// [[Rcpp::export]]
Rcpp::NumericVector gsf_density_profile(bool reset) {
#ifdef JMPOST_PROFILE_DENSITY
    auto& profiles = get_stan_profile_data();
    if (reset) {
        profiles.clear();
        return Rcpp::NumericVector();
    }
    Rcpp::NumericVector seconds(profiles.size());
    Rcpp::CharacterVector labels(profiles.size());
    int i = 0;
    for (const auto& entry : profiles) {
        labels[i] = entry.first.first;
        seconds[i++] = entry.second.get_fwd_time();
    }
    seconds.attr("names") = labels;
    return seconds;
#else
    Rcpp::stop("Density profiling is disabled.");
#endif
}
