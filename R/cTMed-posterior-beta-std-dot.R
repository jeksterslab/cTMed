#' Posterior Draws of the Standardized Total Effect Matrix
#'
#' The point estimates are the means of the draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Posterior draws of the drift matrix.
#' @param sigma List of numeric matrices.
#'   Posterior draws of the process noise covariance matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorBetaStd <- function(phi,
                              sigma,
                              delta_t,
                              ncores = NULL) {
  .BetaDraws(
    delta_t = delta_t,
    varnames = colnames(x = phi[[1]]),
    phi = phi,
    sigma = sigma,
    ncores = ncores
  )
}
