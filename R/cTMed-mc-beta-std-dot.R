#' Monte Carlo Draws of the Standardized Total Effect Matrix
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi Numeric matrix.
#'   Drift matrix.
#' @param sigma Numeric matrix.
#'   Process noise covariance matrix.
#' @param vcov_theta Numeric matrix.
#'   Sampling variance-covariance matrix of `phi` and `sigma`.
#' @param test_phi Logical.
#'   If `TRUE`, keep only draws with a stable drift matrix.
#' @param sigma_diag Logical.
#'   If `TRUE`, `sigma` is diagonal.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.MCBetaStd <- function(phi,
                       sigma,
                       vcov_theta,
                       delta_t,
                       R,
                       test_phi = TRUE,
                       sigma_diag = FALSE,
                       ncores = NULL,
                       seed = NULL) {
  .BetaDraws(
    delta_t = delta_t,
    varnames = colnames(x = phi),
    phi_hat = phi,
    sigma_hat = sigma,
    mc = .MCTheta(
      phi = phi,
      sigma = sigma,
      vcov_theta = vcov_theta,
      test_phi = test_phi,
      sigma_diag = sigma_diag
    ),
    R = R,
    ncores = ncores,
    seed = seed
  )
}
