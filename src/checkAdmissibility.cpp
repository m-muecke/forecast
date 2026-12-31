#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]

// Are all eigenvalues of D = F - g w' smaller than bound in absolute value?
//
// [[Rcpp::export(rng = false)]]
bool hasStableD(const arma::mat &F, const arma::mat &g, const arma::mat &wTranspose, double bound) {
  const arma::mat D = F - g * wTranspose;
  arma::cx_vec eigenvalues;
  if (!D.is_finite() || !arma::eig_gen(eigenvalues, D)) return false;
  return arma::all(arma::abs(eigenvalues) < bound);
}
