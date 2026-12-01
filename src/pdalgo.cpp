#include <RcppArmadillo.h>

using namespace Rcpp;

// [[Rcpp::depends(RcppArmadillo)]]

// dom(i, j) = 1 if row i is dominated by row j, i.e. c * B(i, k) <= c * B(j, k) for all
// compared columns k (c = -1 for costs). Without `map`, the columns i and j are skipped;
// with `map`, the rows are sorted decreasingly first and all columns are compared.
// [[Rcpp::export(rng = false)]]
arma::imat matdom(arma::mat B, bool map, bool benefit) {
  arma::uword n = B.n_rows;
  arma::uword m = B.n_cols;
  if (!map && m != n) {
    Rcpp::stop("A must be a square matrix if map = FALSE");
  }
  if (map) {
    B = arma::sort(B, "descend", 1);
  }
  if (!benefit) {
    B *= -1;
  }
  arma::imat dom(n, n, arma::fill::zeros);
  for (arma::uword i = 0; i < n; ++i) {
    Rcpp::checkUserInterrupt();
    for (arma::uword j = 0; j < n; ++j) {
      if (i == j) {
        continue;
      }
      bool dominated = true;
      for (arma::uword k = 0; k < m && dominated; ++k) {
        if (!map && (k == i || k == j)) {
          continue;
        }
        dominated = B(i, k) <= B(j, k);
      }
      dom(i, j) = dominated;
    }
  }
  return dom;
}
