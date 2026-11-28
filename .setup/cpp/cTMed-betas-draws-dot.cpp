// -----------------------------------------------------------------------------
// edit .setup/cpp/cTMed-betas-draws-dot.cpp
// Ivan Jacob Agaloos Pesigan
// -----------------------------------------------------------------------------

#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
//' Total Effect Matrix for a List of Draws
//'
//' @author Ivan Jacob Agaloos Pesigan
//'
//' @param draws List of numeric matrices.
//'   Draws of the drift matrix.
//' @param delta_t Numeric vector.
//'   Time intervals.
//'
//' @return A list with one matrix per time interval,
//'   with one row per draw,
//'   the vectorized total effect matrix in the columns,
//'   and a last column for the time interval,
//'   as given by `.TotalDeltaT()`.
//'
//' @keywords cTMed internal
//' @noRd
// [[Rcpp::export(.BetasDraws)]]
Rcpp::List BetasDraws(const Rcpp::List& draws, const arma::vec& delta_t) {
  arma::uword r_n = draws.size();
  arma::uword t_n = delta_t.n_elem;
  arma::uword q = Rcpp::as<arma::mat>(draws[0]).n_elem + 1;
  arma::cube output(r_n, q, t_n, arma::fill::none);
  for (arma::uword r = 0; r < r_n; ++r) {
    arma::mat phi_r = Rcpp::as<arma::mat>(draws[r]);
    for (arma::uword t = 0; t < t_n; ++t) {
      Rcpp::NumericVector out = TotalDeltaT(phi_r, delta_t[t]);
      for (arma::uword k = 0; k < q; ++k) {
        output(r, k, t) = out[k];
      }
    }
  }
  Rcpp::List result(t_n);
  for (arma::uword t = 0; t < t_n; ++t) {
    result[t] = output.slice(t);
  }
  return result;
}
