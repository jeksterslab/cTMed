#' Posterior Draws of the Total, Direct, and Indirect Effects
#'
#' The point estimates are the means of the draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .MedDraws
#' @param phi List of numeric matrices.
#'   Posterior draws of the drift matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorMed <- function(phi,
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
    ncores = ncores
  )
}
