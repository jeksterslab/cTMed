#' Monte Carlo Draws of the Total Effect Matrix
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi Numeric matrix.
#'   Drift matrix.
#' @param vcov_phi_vec Numeric matrix.
#'   Sampling variance-covariance matrix of `vec(phi)`.
#' @param test_phi Logical.
#'   If `TRUE`, keep only draws with a stable drift matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.MCBeta <- function(phi,
                    vcov_phi_vec,
                    delta_t,
                    R,
                    test_phi = TRUE,
                    ncores = NULL,
                    seed = NULL) {
  .BetaDraws(
    delta_t = delta_t,
    varnames = colnames(x = phi),
    phi_hat = phi,
    mc = list(
      phi = phi,
      vcov_phi_vec_l = t(x = chol(x = vcov_phi_vec)),
      test_phi = test_phi
    ),
    R = R,
    ncores = ncores,
    seed = seed
  )
}
