#' Posterior Draws of the Effect Centrality
#'
#' The point estimates are the means of the draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Posterior draws of the drift matrix.
#' @param type Character string.
#'   `"total"`, `"direct"`, or `"indirect"`.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorCentral <- function(phi,
                              delta_t,
                              type,
                              ncores = NULL) {
  .CentralDraws(
    delta_t = delta_t,
    type = type,
    varnames = colnames(x = phi[[1]]),
    phi = phi,
    ncores = ncores
  )
}
