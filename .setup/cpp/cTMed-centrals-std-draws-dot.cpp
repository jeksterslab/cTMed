// -----------------------------------------------------------------------------
// edit .setup/cpp/cTMed-centrals-std-draws-dot.cpp
// Ivan Jacob Agaloos Pesigan
// -----------------------------------------------------------------------------

#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
//' Standardized Effect Centrality for a List of Draws
//'
//' @author Ivan Jacob Agaloos Pesigan
//'
//' @param draws List.
//'   Each element is a list of two numeric matrices:
//'   a draw of the drift matrix
//'   and a draw of the process noise covariance matrix.
//' @param delta_t Numeric vector.
//'   Time intervals.
//' @param type Character string.
//'   `"total"`, `"direct"`, or `"indirect"`.
//'
//' @return A list with one matrix per time interval,
//'   with one row per draw,
//'   one column per variable,
//'   and a last column for the time interval,
//'   as given by `.TotalCentralStd()`, `.DirectCentralStd()`,
//'   or `.IndirectCentralStd()`.
//'
//' @keywords cTMed internal
//' @noRd
// [[Rcpp::export(.CentralsStdDraws)]]
Rcpp::List CentralsStdDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                            const std::string& type) {
  arma::uword r_n = draws.size();
  arma::uword t_n = delta_t.n_elem;
  Rcpp::List draw = draws[0];
  arma::uword p = Rcpp::as<arma::mat>(draw[0]).n_rows;
  int fun = 0;
  if (type == "direct") {
    fun = 1;
  } else if (type == "indirect") {
    fun = 2;
  }
  arma::cube output(r_n, p + 1, t_n, arma::fill::none);
  Rcpp::NumericVector out(p);
  for (arma::uword r = 0; r < r_n; ++r) {
    draw = draws[r];
    arma::mat phi_r = Rcpp::as<arma::mat>(draw[0]);
    arma::mat sigma_r = Rcpp::as<arma::mat>(draw[1]);
    for (arma::uword t = 0; t < t_n; ++t) {
      if (fun == 0) {
        out = TotalCentralStd(phi_r, sigma_r, delta_t[t]);
      } else if (fun == 1) {
        out = DirectCentralStd(phi_r, sigma_r, delta_t[t]);
      } else {
        out = IndirectCentralStd(phi_r, sigma_r, delta_t[t]);
      }
      for (arma::uword k = 0; k < p; ++k) {
        output(r, k, t) = out[k];
      }
      output(r, p, t) = delta_t[t];
    }
  }
  Rcpp::List result(t_n);
  for (arma::uword t = 0; t < t_n; ++t) {
    result[t] = output.slice(t);
  }
  return result;
}
