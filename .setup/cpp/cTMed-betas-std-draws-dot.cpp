// -----------------------------------------------------------------------------
// edit .setup/cpp/cTMed-betas-std-draws-dot.cpp
// Ivan Jacob Agaloos Pesigan
// -----------------------------------------------------------------------------

#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
//' Standardized Total Effect Matrix for a List of Draws
//'
//' @author Ivan Jacob Agaloos Pesigan
//'
//' @param draws List.
//'   Each element is a list of two numeric matrices:
//'   a draw of the drift matrix
//'   and a draw of the process noise covariance matrix.
//' @param delta_t Numeric vector.
//'   Time intervals.
//'
//' @return A list with one matrix per time interval,
//'   with one row per draw,
//'   the vectorized standardized total effect matrix in the columns,
//'   and a last column for the time interval,
//'   as given by `.TotalStdDeltaT()`.
//'
//' @keywords cTMed internal
//' @noRd
// [[Rcpp::export(.BetasStdDraws)]]
Rcpp::List BetasStdDraws(const Rcpp::List& draws, const arma::vec& delta_t) {
  arma::uword r_n = draws.size();
  arma::uword t_n = delta_t.n_elem;
  Rcpp::List draw = draws[0];
  arma::uword q = Rcpp::as<arma::mat>(draw[0]).n_elem + 1;
  arma::cube output(r_n, q, t_n, arma::fill::none);
  for (arma::uword r = 0; r < r_n; ++r) {
    draw = draws[r];
    arma::mat phi_r = Rcpp::as<arma::mat>(draw[0]);
    arma::mat sigma_r = Rcpp::as<arma::mat>(draw[1]);
    for (arma::uword t = 0; t < t_n; ++t) {
      Rcpp::NumericVector out = TotalStdDeltaT(phi_r, sigma_r, delta_t[t]);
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
