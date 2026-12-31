#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]

// [[Rcpp::export(rng = false)]]
void calcBATS(const arma::mat& y,
              arma::mat& yHat,
              const arma::mat& wTranspose,
              const arma::mat& F,
              arma::mat& x,
              const arma::mat& g,
              arma::mat& e) {
  for (arma::uword t = 1; t < y.n_cols; t++) {
    yHat.col(t) = wTranspose * x.col(t - 1);
    e(0, t) = y(0, t) - yHat(0, t);
    x.col(t) = F * x.col(t - 1) + g * e(0, t);
  }
}

// [[Rcpp::export(rng = false)]]
void calcWTilda(arma::mat& wTildaTranspose, const arma::mat& D) {
  for (arma::uword t = 1; t < wTildaTranspose.n_rows; t++) {
    wTildaTranspose.row(t) = wTildaTranspose.row(t - 1) * D;
  }
}
