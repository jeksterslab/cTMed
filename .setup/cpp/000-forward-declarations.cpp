// -----------------------------------------------------------------------------
// edit .setup/cpp/000-forward-declarations.cpp
// Ivan Jacob Agaloos Pesigan
// -----------------------------------------------------------------------------

#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]

Rcpp::List BetasDraws(const Rcpp::List& draws, const arma::vec& delta_t);

Rcpp::List BetasStdDraws(const Rcpp::List& draws, const arma::vec& delta_t);

Rcpp::List CentralsDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                         const std::string& type);

Rcpp::List CentralsStdDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                            const std::string& type);

arma::mat DirectCentrals(const arma::mat& phi, const arma::vec& delta_t);

arma::mat DirectCentralStds(const arma::mat& phi, const arma::mat& sigma,
                            const arma::vec& delta_t);

arma::vec DirectCentralStdVec(const arma::vec& v, const double& delta_t,
                              const bool& sigma_diag);

Rcpp::NumericVector DirectCentralStd(const arma::mat& phi,
                                     const arma::mat& sigma,
                                     const double& delta_t);

Rcpp::NumericVector DirectCentralVec(const arma::vec& phi_vec,
                                     const double& delta_t);

Rcpp::NumericVector DirectCentral(const arma::mat& phi, const double& delta_t);

double DirectStd(const arma::mat& phi, const arma::mat& sigma,
                 const double& delta_t, const arma::uword& from,
                 const arma::uword& to, const arma::vec& med);

double Direct(const arma::mat& phi, const double& delta_t,
              const arma::uword& from, const arma::uword& to,
              const arma::vec& med);

arma::mat IndirectCentrals(const arma::mat& phi, const arma::vec& delta_t);

arma::mat IndirectCentralStds(const arma::mat& phi, const arma::mat& sigma,
                              const arma::vec& delta_t);

arma::vec IndirectCentralStdVec(const arma::vec& v, const double& delta_t,
                                const bool& sigma_diag);

Rcpp::NumericVector IndirectCentralStd(const arma::mat& phi,
                                       const arma::mat& sigma,
                                       const double& delta_t);

Rcpp::NumericVector IndirectCentralVec(const arma::vec& phi_vec,
                                       const double& delta_t);

Rcpp::NumericVector IndirectCentral(const arma::mat& phi,
                                    const double& delta_t);

double IndirectStd(const arma::mat& phi, const arma::mat& sigma,
                   const double& delta_t, const arma::uword& from,
                   const arma::uword& to, const arma::vec& med);

double Indirect(const arma::mat& phi, const double& delta_t,
                const arma::uword& from, const arma::uword& to,
                const arma::vec& med);

arma::mat MCPhiI(const arma::mat& phi, const arma::mat& vcov_phi_vec_l,
                 bool test_phi);

Rcpp::List MCPhiSigmaI(const arma::vec& theta, const arma::mat& vcov_theta,
                       bool test_phi, bool sigma_diag);

Rcpp::List MCPhiSigma(const arma::vec& theta, const arma::mat& vcov_theta,
                      const arma::uword& r_n, bool test_phi, bool sigma_diag);

Rcpp::List MCPhi(const arma::mat& phi, const arma::mat& vcov_phi_vec_l,
                 const arma::uword& r_n, bool test_phi);

arma::mat Meds(const arma::mat& phi, const arma::vec& delta_t,
               const arma::uword& from, const arma::uword& to,
               const arma::vec& med);

arma::mat MedStds(const arma::mat& phi, const arma::mat& sigma,
                  const arma::vec& delta_t, const arma::uword& from,
                  const arma::uword& to, const arma::vec& med);

Rcpp::NumericVector MedStdVec(const arma::vec& v, const double& delta_t,
                              const arma::uword& from, const arma::uword& to,
                              const arma::vec& med, const bool& sigma_diag);

Rcpp::NumericVector MedStd(const arma::mat& phi, const arma::mat& sigma,
                           const double& delta_t, const arma::uword& from,
                           const arma::uword& to, const arma::vec& med);

Rcpp::NumericVector MedVec(const arma::vec& phi_vec, const double& delta_t,
                           const arma::uword& from, const arma::uword& to,
                           const arma::vec& med);

Rcpp::NumericVector Med(const arma::mat& phi, const double& delta_t,
                        const arma::uword& from, const arma::uword& to,
                        const arma::vec& med);

Rcpp::List MedsDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                     const arma::uword& from, const arma::uword& to,
                     const arma::vec& med);

Rcpp::List MedsStdDraws(const Rcpp::List& draws, const arma::vec& delta_t,
                        const arma::uword& from, const arma::uword& to,
                        const arma::vec& med);

Rcpp::NumericVector Quantile(const arma::vec& x, const arma::vec& probs);

bool TestPhi(const arma::mat& phi);

bool TestStable(const arma::mat& x);

arma::mat TotalCentrals(const arma::mat& phi, const arma::vec& delta_t);

arma::mat TotalCentralStds(const arma::mat& phi, const arma::mat& sigma,
                           const arma::vec& delta_t);

arma::vec TotalCentralStdVec(const arma::vec& v, const double& delta_t,
                             const bool& sigma_diag);

Rcpp::NumericVector TotalCentralStd(const arma::mat& phi,
                                    const arma::mat& sigma,
                                    const double& delta_t);

Rcpp::NumericVector TotalCentralVec(const arma::vec& phi_vec,
                                    const double& delta_t);

Rcpp::NumericVector TotalCentral(const arma::mat& phi, const double& delta_t);

Rcpp::NumericVector TotalDeltaT(const arma::mat& phi, const double& delta_t);

Rcpp::NumericVector TotalStdDeltaT(const arma::mat& phi, const arma::mat& sigma,
                                   const double& delta_t);

arma::vec TotalStdVec(const arma::vec& v, const double& delta_t,
                      const bool& sigma_diag);

arma::mat TotalStd(const arma::mat& phi, const arma::mat& sigma,
                   const double& delta_t);

arma::vec TotalVec(const arma::vec& phi_vec, const double& delta_t);

arma::mat Total(const arma::mat& phi, const double& delta_t);
