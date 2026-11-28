#' Monte Carlo Draws of the Effect Centrality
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
#' @param type Character string.
#'   `"total"`, `"direct"`, or `"indirect"`.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.MCCentral <- function(phi,
                       vcov_phi_vec,
                       delta_t,
                       type,
                       R,
                       test_phi = TRUE,
                       ncores = NULL,
                       seed = NULL) {
  .CentralDraws(
    delta_t = delta_t,
    type = type,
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
