#' Posterior Draws of the Standardized Effect Centrality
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
#' @param type Character string.
#'   `"total"`, `"direct"`, or `"indirect"`.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorCentralStd <- function(phi,
                                 sigma,
                                 delta_t,
                                 type,
                                 ncores = NULL) {
  .CentralDraws(
    delta_t = delta_t,
    type = type,
    varnames = colnames(x = phi[[1]]),
    phi = phi,
    sigma = sigma,
    ncores = ncores
  )
}
