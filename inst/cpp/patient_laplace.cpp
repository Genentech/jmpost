#include <Rcpp.h>
#include <stan/math/mix.hpp>
#include <R_ext/Applic.h>
#include <stan/io/json/json_data.hpp>
#include <fstream>
#include <string>

using Eigen::VectorXd;

// See vignettes/loo-laplace.qmd for the marginal-likelihood derivation.
struct ConditionalTarget {
    stan_model& model;
    VectorXd parameters;

    // The Stan program puts the optimised patient effects first and fixed
    // population draws afterwards as plain coordinates. Minimise the negative,
    // fully normalised Stan log density, including patient-effect transforms.
    template <typename T>
    T operator()(const Eigen::Matrix<T, -1, 1>& latent) const {
        Eigen::Matrix<T, -1, 1> full(parameters.size());
        full.head(latent.size()) = latent;
        full.tail(full.size() - latent.size()) =
            parameters.tail(full.size() - latent.size()).template cast<T>();
        return -model.log_prob<false, true>(full, nullptr);
    }
};

static double objective(int n, double* z, void* data) {
    // Treat non-finite objectives and domain errors as uphill so BFGS can
    // backtrack.
    try {
        double value = (*static_cast<ConditionalTarget*>(data))(
            VectorXd(Eigen::Map<VectorXd>(z, n)));
        return std::isfinite(value) ? value : R_PosInf;
    } catch (const std::domain_error&) {
        return R_PosInf;
    }
}

static void derivative(int n, double* z, double* gradient, void* data) {
    // Stan Math differentiates the same target used by the optimiser.
    VectorXd g;
    double value;
    stan::math::gradient(
        *static_cast<ConditionalTarget*>(data),
        VectorXd(Eigen::Map<VectorXd>(z, n)),
        value,
        g
    );
    Eigen::Map<VectorXd>(gradient, n) = g;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix stan_patient_laplace(
    std::string data_file,
    Rcpp::NumericMatrix population,
    Rcpp::NumericMatrix sampled,
    std::string patient_id,
    Rcpp::CharacterVector draw_ids,
    double stationarity_tolerance,
    bool ad_hessian
) {
    // One JSON data set and Stan model are shared across this patient's draws.
    std::ifstream stream(data_file);
    if (!stream) {
        Rcpp::stop(
            "Cannot open patient data for patient '%s'",
            patient_id.c_str()
        );
    }
    stan::json::json_data context(stream);
    stan_model model(context, 1, nullptr);
    const int n = sampled.nrow();
    if (!n || population.ncol() != sampled.ncol() ||
        draw_ids.size() != sampled.ncol() ||
        n + population.nrow() != model.num_params_r()) {
        Rcpp::stop(
            "Draw dimensions disagree with generated model for patient '%s'",
            patient_id.c_str()
        );
    }

    ConditionalTarget cell{model, VectorXd(model.num_params_r())};
    // Columns contain the approximation, sampled target, and mode gradient.
    Rcpp::NumericMatrix result(sampled.ncol(), 3);
    std::vector<int> mask(n, 1);
    for (int s = 0; s < sampled.ncol(); ++s) {
        Rcpp::checkUserInterrupt();
        const std::string draw_id = Rcpp::as<std::string>(draw_ids[s]);
        // Replace the fixed population coordinates for this posterior draw.
        if (population.nrow() > 0) {
            cell.parameters.tail(population.nrow()) =
                Eigen::Map<VectorXd>(&population(0, s), population.nrow());
        }
        VectorXd original = Eigen::Map<VectorXd>(&sampled(0, s), n);
        result(s, 1) = -cell(original);
        if (!std::isfinite(result(s, 1))) {
            Rcpp::stop(
                "Non-finite conditional target for patient '%s', draw '%s'",
                patient_id.c_str(),
                draw_id.c_str()
            );
        }

        VectorXd mode;
        double best = R_PosInf;
        int best_fail = -1;
        // The sampled patient effect and zero provide alternative BFGS starts.
        for (int start = 0; start < 2; ++start) {
            VectorXd z = start ? VectorXd::Zero(n) : original;
            if (!std::isfinite(objective(n, z.data(), &cell))) {
                continue;
            }
            int fn;
            int gr;
            int fail;
            double value;
            vmmin(
                n,
                z.data(),
                &value,
                objective,
                derivative,
                300,
                0,
                mask.data(),
                R_NegInf,
                1e-14,
                10,
                &cell,
                &fn,
                &gr,
                &fail
            );
            if (!fail && value < best) {
                mode = z;
                best = value;
            } else {
                best_fail = fail;
            }
        }
        if (!std::isfinite(best)) {
            Rcpp::stop(
                "Mode search failed for patient '%s', draw '%s' "
                "(BFGS convergence code %d)",
                patient_id.c_str(),
                draw_id.c_str(),
                best_fail
            );
        }

        Eigen::MatrixXd h(n, n);
        VectorXd g(n);
        // The Hessian is for the negative log target, so a local minimum must
        // have positive curvature. Stan's forward-over-reverse autodiff is the
        // default; the alternative uses 0.001 central differences of gradients.
        if (ad_hessian) {
            stan::math::hessian(cell, mode, best, g, h);
        } else {
            derivative(n, mode.data(), g.data(), &cell);
        }
        const double max_gradient = g.cwiseAbs().maxCoeff();
        if (!std::isfinite(max_gradient) ||
            max_gradient > stationarity_tolerance) {
            Rcpp::stop(
                "Mode is not stationary for patient '%s', draw '%s' "
                "(maximum absolute gradient %g exceeds %g)",
                patient_id.c_str(),
                draw_id.c_str(),
                max_gradient,
                stationarity_tolerance
            );
        }

        if (!ad_hessian) {
            VectorXd plus(n);
            VectorXd minus(n);
            for (int j = 0; j < n; ++j) {
                VectorXd z = mode;
                z[j] += 0.001;
                derivative(n, z.data(), plus.data(), &cell);
                z[j] -= 0.002;
                derivative(n, z.data(), minus.data(), &cell);
                h.col(j) = (plus - minus) / 0.002;
            }
        }

        // Symmetrise numerical noise before checking curvature and evaluating
        // log|H| from the Cholesky factor.
        Eigen::LLT<Eigen::MatrixXd> chol((h + h.transpose()) * 0.5);
        if (chol.info() != Eigen::Success) {
            Rcpp::stop(
                "Hessian is not positive definite for patient '%s', draw '%s'",
                patient_id.c_str(),
                draw_id.c_str()
            );
        }
        // log integral ≈ -best + d/2 log(2π) - 1/2 log|H|.
        result(s, 0) = -best + 0.5 * n * std::log(2 * stan::math::pi()) -
            chol.matrixLLT().diagonal().array().log().sum();
        result(s, 2) = max_gradient;
    }
    return result;
}
