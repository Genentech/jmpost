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
    for (R_xlen_t i = 0; i < nodes.nrow(); ++i) {
        if (i % 1024 == 0)
            Rcpp::checkUserInterrupt();
        for (int j = 0; j < nodes.ncol(); ++j)
            z[j] = nodes(i, j);
        // Full double-precision density in unconstrained coordinates.
        log_density[i] = model->log_prob(z, &Rcpp::Rcout);
    }
    return log_density;
}
