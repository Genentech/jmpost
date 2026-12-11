// GSF, additive measurement error, Weibull PH and DSLD only.
#include <Rcpp.h>
#include <R_ext/Applic.h>
#include <stan/math/rev.hpp>

using Eigen::VectorXd;

struct GsfCell {
    VectorXd times, values, hazard_times, weights, baseline;
    int observed;
    bool event;
    double threshold, sigma, alpha;
    VectorXd mu, omega;

    template <typename T>
    T operator()(const Eigen::Matrix<T, -1, 1>& z) const {
        using namespace stan::math;
        Eigen::Matrix<T, -1, 1> p = mu + omega.cwiseProduct(z);
        T b = exp(p[0]), ks = exp(p[1]), kg = exp(p[2]);
        T phi = inv_logit(p[3]);
        T nll = -std_normal_lpdf(z);
        for (int j = 0; j < times.size(); ++j) {
            T f = times[j] < 0 ? T(0) : phi;
            T pred = fmin(b * (f * exp(-ks * times[j]) +
                              (1 - f) * exp(kg * times[j])), 8000.0);
            if (j < observed)
                nll -= normal_lpdf(values[j], pred, sigma);
            else
                nll -= log(Phi((threshold - pred) / sigma));
        }
        for (int j = 0; j < hazard_times.size(); ++j) {
            double t = hazard_times[j];
            T slope = fmin(b * ((1 - phi) * kg * exp(kg * t) -
                                 phi * ks * exp(-ks * t)), 8000.0);
            T log_h = baseline[j] + alpha * slope;
            if (event && j == hazard_times.size() - 1)
                nll -= log_h;
            else
                nll += weights[j] * fmin(exp(log_h), 10000.0);
        }
        return nll;
    }
};

static double objective(int n, double* z, void* data) {
    return (*static_cast<GsfCell*>(data))(VectorXd(Eigen::Map<VectorXd>(z, n)));
}

static void derivative(int n, double* z, double* gradient, void* data) {
    VectorXd g;
    double value;
    stan::math::gradient(*static_cast<GsfCell*>(data),
                         VectorXd(Eigen::Map<VectorXd>(z, n)), value, g);
    Eigen::Map<VectorXd>(gradient, n) = g;
}

// One call per patient. Columns of the two input matrices are posterior draws.
// [[Rcpp::export]]
Rcpp::NumericMatrix gsf_patient_laplace(Rcpp::NumericMatrix population,
        Rcpp::NumericMatrix sampled, Rcpp::NumericVector times,
        Rcpp::NumericVector values, int observed, double threshold,
        Rcpp::NumericVector hazard_times, Rcpp::NumericVector weights,
        bool event) {
    GsfCell cell;
    auto copy = [](Rcpp::NumericVector v) -> VectorXd {
        return Eigen::Map<VectorXd>(v.begin(), v.size());
    };
    cell.times = copy(times);
    cell.values = copy(values);
    cell.hazard_times = copy(hazard_times);
    cell.weights = copy(weights);
    cell.event = event;
    cell.threshold = threshold;
    cell.observed = observed;
    Rcpp::NumericMatrix result(population.ncol(), 3);
    if (population.nrow() != 12 || sampled.nrow() != 4 ||
        sampled.ncol() != population.ncol() || times.size() != values.size() ||
        observed < 0 || observed > times.size() ||
        hazard_times.size() != weights.size() + int(event))
        Rcpp::stop("Inconsistent GSF input dimensions.");
    for (int s = 0; s < population.ncol(); ++s) {
        Rcpp::checkUserInterrupt();
        Eigen::Map<VectorXd> p(&population(0,s), 12);
        cell.mu = p.head(4);
        cell.omega = p.segment(4,4);
        cell.sigma = p[8];
        cell.alpha = p[9];
        cell.baseline = p[10] + (p[11] - 1) * cell.hazard_times.array().log();
        VectorXd original = Eigen::Map<VectorXd>(&sampled(0,s), 4);
        result(s,1) = -cell(original) - stan::math::std_normal_lpdf(original);
        VectorXd mode;
        double best = R_PosInf;
        for (int start = 0; start < 2; ++start) {
            VectorXd z = start ? VectorXd::Zero(4) : original;
            int mask[] = {1,1,1,1}, fn, gr, fail;
            double value;
            vmmin(4, z.data(), &value, objective, derivative, 300, 0, mask,
                  R_NegInf, 1e-12, 10, &cell, &fn, &gr, &fail);
            if (!fail && value < best) {
                mode = z;
                best = value;
            }
        }
        if (!std::isfinite(best)) Rcpp::stop("Mode search failed at draw %d", s+1);
        Eigen::Matrix4d h;
        VectorXd g(4), minus(4);
        derivative(4, mode.data(), g.data(), &cell);
        result(s,2) = g.cwiseAbs().maxCoeff();
        for (int j = 0; j < 4; ++j) {
            VectorXd z = mode;
            z[j] += 0.001;
            derivative(4, z.data(), g.data(), &cell);
            z[j] -= 0.002;
            derivative(4, z.data(), minus.data(), &cell);
            h.col(j) = (g - minus) / 0.002;
        }
        Eigen::LLT<Eigen::Matrix4d> chol((h + h.transpose()) * 0.5);
        if (chol.info() != Eigen::Success)
            Rcpp::stop("Indefinite Hessian at draw %d", s+1);
        result(s,0) = -best + 2 * std::log(2 * stan::math::pi()) -
            chol.matrixLLT().diagonal().array().log().sum();
    }
    return result;
}
