// Appended to the stanc-generated patient model. Its parameter vector contains
// the random effects first, followed by the fixed population draw.
#include <Rcpp.h>
#include <stan/math/mix.hpp>
#include <R_ext/Applic.h>
#include <stan/io/json/json_data.hpp>
#include <fstream>

using Eigen::VectorXd;
struct ConditionalTarget {
    stan_model& model;
    VectorXd parameters;

    template <typename T>
    T operator()(const Eigen::Matrix<T, -1, 1>& latent) const {
        Eigen::Matrix<T, -1, 1> full(parameters.size());
        full.head(latent.size()) = latent;
        full.tail(full.size() - latent.size()) =
            parameters.tail(full.size() - latent.size()).template cast<T>();
        return -model.log_prob<false, false>(full, nullptr);
    }
};

static double objective(int n, double* z, void* data) {
    return (*static_cast<ConditionalTarget*>(data))(VectorXd(Eigen::Map<VectorXd>(z, n)));
}

static void derivative(int n, double* z, double* gradient, void* data) {
    VectorXd g;
    double value;
    stan::math::gradient(*static_cast<ConditionalTarget*>(data),
                         VectorXd(Eigen::Map<VectorXd>(z, n)), value, g);
    Eigen::Map<VectorXd>(gradient, n) = g;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix stan_patient_laplace(std::string data_file,
        Rcpp::NumericMatrix population, Rcpp::NumericMatrix sampled, bool ad_hessian) {
    std::ifstream stream(data_file);
    if (!stream) Rcpp::stop("Cannot open patient data");
    stan::json::json_data context(stream);
    stan_model model(context, 1, nullptr);
    const int n = sampled.nrow();
    if (!n || population.ncol() != sampled.ncol() ||
        n + population.nrow() != model.num_params_r())
        Rcpp::stop("Draw dimensions disagree with generated model");
    ConditionalTarget cell{model, VectorXd(model.num_params_r())};
    Rcpp::NumericMatrix result(sampled.ncol(), 3);
    std::vector<int> mask(n, 1);
    for (int s = 0; s < sampled.ncol(); ++s) {
        Rcpp::checkUserInterrupt();
        cell.parameters.tail(population.nrow()) =
            Eigen::Map<VectorXd>(&population(0,s), population.nrow());
        VectorXd original = Eigen::Map<VectorXd>(&sampled(0,s), n);
        result(s,1) = -cell(original);
        VectorXd mode;
        double best = R_PosInf;
        for (int start = 0; start < 2; ++start) {
            VectorXd z = start ? VectorXd::Zero(n) : original;
            int fn, gr, fail;
            double value;
            vmmin(n, z.data(), &value, objective, derivative, 300, 0, mask.data(),
                  R_NegInf, 1e-12, 10, &cell, &fn, &gr, &fail);
            if (!fail && value < best) {
                mode = z;
                best = value;
            }
        }
        if (!std::isfinite(best)) Rcpp::stop("Mode search failed at draw %d", s+1);
        Eigen::MatrixXd h(n,n);
        VectorXd g(n), minus(n);
        if (ad_hessian) {
            stan::math::hessian(cell, mode, best, g, h);
            result(s,2) = g.cwiseAbs().maxCoeff();
        } else {
            derivative(n, mode.data(), g.data(), &cell);
            result(s,2) = g.cwiseAbs().maxCoeff();
            for (int j = 0; j < n; ++j) {
                VectorXd z = mode;
                z[j] += 0.001;
                derivative(n, z.data(), g.data(), &cell);
                z[j] -= 0.002;
                derivative(n, z.data(), minus.data(), &cell);
                h.col(j) = (g - minus) / 0.002;
            }
        }
        Eigen::LLT<Eigen::MatrixXd> chol((h + h.transpose()) * 0.5);
        if (chol.info() != Eigen::Success)
            Rcpp::stop("Indefinite Hessian at draw %d", s+1);
        result(s,0) = -best + 0.5 * n * std::log(2 * stan::math::pi()) -
            chol.matrixLLT().diagonal().array().log().sum();
    }
    return result;
}
