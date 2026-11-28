// -----------------------------------------------------------------------------
// edit .setup/cpp/cTMed-meds-draws-dot.cpp
// Ivan Jacob Agaloos Pesigan
// -----------------------------------------------------------------------------

#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
//' Total, Direct, and Indirect Effects for a List of Draws
//'
//' @author Ivan Jacob Agaloos Pesigan
//'
//' @param draws List of numeric matrices.
//'   Draws of the drift matrix.
//' @param delta_t Numeric vector.
//'   Time intervals.
//' @param from Positive integer.
//'   Index of the independent variable.
//' @param to Positive integer.
//'   Index of the dependent variable.
//' @param med Numeric vector.
//'   Indices of the mediator variables.
//'
//' @return A list with one matrix per time interval,
//'   with one row per draw and the columns
//'   total, direct, indirect, and interval,
//'   as given by `.Med()`.
//'
//' @keywords cTMed internal
//' @noRd
// [[Rcpp::export(.MedsDraws)]]
Rcpp::List MedsDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                     const arma::uword& from, const arma::uword& to,
                     const arma::vec& med) {
  arma::uword r_n = draws.size();
  arma::uword t_n = delta_t.n_elem;
  arma::cube output(r_n, 4, t_n, arma::fill::none);
  for (arma::uword r = 0; r < r_n; ++r) {
    arma::mat phi_r = Rcpp::as<arma::mat>(draws[r]);
    for (arma::uword t = 0; t < t_n; ++t) {
      Rcpp::NumericVector out = Med(phi_r, delta_t[t], from, to, med);
      for (arma::uword k = 0; k < 4; ++k) {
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
