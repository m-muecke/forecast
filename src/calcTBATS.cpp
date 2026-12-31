#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]

#include <cstddef>
#include <vector>

// Filter y with the innovations state space model of bats() and tbats():
//   y[t] = w'x[t-1] + e[t]
//   x[t] = F x[t-1] + g e[t]
// Most elements of F and w are zero, so only the nonzero ones are used.
//
// [[Rcpp::export(rng = false)]]
void calcTBATSFaster(const arma::mat &y,
                     arma::mat &yHat,
                     const arma::mat &wTranspose,
                     const arma::mat &F,
                     arma::mat &x,
                     const arma::mat &g,
                     arma::mat &e,
                     const arma::mat &xNought) {
  const arma::uword nStates = F.n_rows;

  // Row i of F has the values fValue[k] in the columns fCol[k], for k from
  // rowStart[i] up to rowStart[i + 1]
  std::vector<double> fValue, wValue;
  std::vector<arma::uword> fCol, wCol;
  std::vector<std::size_t> rowStart(1, 0);
  for (arma::uword i = 0; i < nStates; i++) {
    for (arma::uword j = 0; j < nStates; j++) {
      if (F(i, j) != 0) {
        fValue.push_back(F(i, j));
        fCol.push_back(j);
      }
    }
    rowStart.push_back(fValue.size());
    if (wTranspose(0, i) != 0) {
      wValue.push_back(wTranspose(0, i));
      wCol.push_back(i);
    }
  }

  const double *previous = xNought.memptr();
  for (arma::uword t = 0; t < y.n_cols; t++) {
    double fit = 0;
    for (std::size_t k = 0; k < wValue.size(); k++) {
      fit += wValue[k] * previous[wCol[k]];
    }
    const double error = y(0, t) - fit;
    yHat(0, t) = fit;
    e(0, t) = error;

    double *current = x.colptr(t);
    for (arma::uword i = 0; i < nStates; i++) {
      double sum = 0;
      for (std::size_t k = rowStart[i]; k < rowStart[i + 1]; k++) {
        sum += fValue[k] * previous[fCol[k]];
      }
      current[i] = sum + g(i, 0) * error;
    }
    previous = current;
  }
}
