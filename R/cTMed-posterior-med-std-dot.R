#' Posterior Draws of the Standardized Total, Direct, and Indirect Effects
#'
#' The point estimates are the means of the draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .MedDraws
#' @param phi List of numeric matrices.
#'   Posterior draws of the drift matrix.
#' @param sigma List of numeric matrices.
#'   Posterior draws of the process noise covariance matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorMedStd <- function(phi,
                             sigma,
                             delta_t,
                             from,
                             to,
                             med,
                             ncores = NULL) {
  .MedDraws(
    delta_t = delta_t,
    from = from,
    to = to,
    med = med,
    phi = phi,
    sigma = sigma,
    ncores = ncores
  )
}
