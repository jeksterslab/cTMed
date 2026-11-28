#' Monte Carlo Settings for the Drift and Process Noise Matrices
#'
#' Stacks `vec(phi)` and `vech(sigma)` (or `diag(sigma)`)
#' into the mean vector of the Monte Carlo draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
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
#' @return A list with the elements
#'   `theta`, `vcov_theta`, `test_phi`, and `sigma_diag`,
#'   the arguments of `.MCPhiSigma()` without `r_n`.
#'
#' @keywords cTMed internal
#' @noRd
.MCTheta <- function(phi,
                     sigma,
                     vcov_theta,
                     test_phi,
                     sigma_diag) {
  if (sigma_diag) {
    theta <- c(
      .Vec(x = phi),
      diag(x = sigma)
    )
  } else {
    theta <- c(
      .Vec(x = phi),
      .Vech(x = sigma)
    )
  }
  list(
    theta = theta,
    vcov_theta = vcov_theta,
    test_phi = test_phi,
    sigma_diag = sigma_diag
  )
}
