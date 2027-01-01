#include <cfloat>
#include <cmath>
#include <string>
#include <utility>
#include <vector>

// For R's Nelder-Mead solver
#include <R_ext/Applic.h>
#include <Rcpp.h>

#include "etsTargetFunction.h"

// [[Rcpp::export(rng = false)]]
bool admissible(double alpha,
                const Rcpp::Nullable<double> &beta,
                const Rcpp::Nullable<double> &gamma,
                const Rcpp::Nullable<double> &phi,
                int m) {
  return is_admissible(alpha,
                       beta.isNotNull() ? Rcpp::as<double>(beta) : 0,
                       gamma.isNotNull() ? Rcpp::as<double>(gamma) : 0,
                       phi.isNotNull() ? Rcpp::as<double>(phi) : 1,
                       m, beta.isNotNull(), gamma.isNotNull());
}

// [[Rcpp::export(rng = false)]]
Rcpp::List etsNelderMead(Rcpp::NumericVector par,
                         std::vector<double> y,
                         int nstate,
                         int errortype,
                         int trendtype,
                         int seasontype,
                         std::vector<double> lower,
                         std::vector<double> upper,
                         const std::string &opt_crit,
                         int nmse,
                         const std::string &bounds,
                         int m,
                         bool optAlpha,
                         bool optBeta,
                         bool optGamma,
                         bool optPhi,
                         bool givenBeta,
                         bool givenGamma,
                         double alpha,
                         double beta,
                         double gamma,
                         double phi,
                         int trace,
                         int maxit) {
  EtsTargetFunction target(std::move(y), nstate, errortype, trendtype, seasontype,
                           std::move(lower), std::move(upper), opt_crit, nmse, bounds, m,
                           optAlpha, optBeta, optGamma, optPhi, givenBeta, givenGamma,
                           alpha, beta, gamma, phi);

  // nmmin() would raise an R error here, which skips C++ destructors
  if (!R_FINITE(target.eval(par.begin(), par.size()))) {
    Rcpp::stop("function cannot be evaluated at initial parameters");
  }

  const auto objective = [](int n, double *par, void *ex) {
    return static_cast<EtsTargetFunction *>(ex)->eval(par, n);
  };
  int fncount = 0, fail = 0;
  double Fmin = 0.0;
  Rcpp::NumericVector opar(par.size());

  nmmin(par.size(), par.begin(), opar.begin(), &Fmin, objective, &fail, R_NegInf,
        std::sqrt(DBL_EPSILON), &target, 1.0, 0.5, 2.0, trace, &fncount, maxit);

  return Rcpp::List::create(
    Rcpp::Named("value") = Fmin,
    Rcpp::Named("par") = opar,
    Rcpp::Named("fail") = fail,
    Rcpp::Named("fncount") = fncount
  );
}
