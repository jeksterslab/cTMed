#' Posterior Draws of the Total Effect Matrix
#'
#' The point estimates are the total effects
#' of the mean of the drift matrix draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Posterior draws of the drift matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.PosteriorBeta <- function(phi,
                           delta_t,
                           ncores = NULL) {
  varnames <- colnames(x = phi[[1]])
  p <- dim(x = phi[[1]])[1]
  x <- do.call(
    what = "rbind",
    args = lapply(
      X = phi,
      FUN = function(x) {
        dim(x = x) <- NULL
        x
      }
    )
  )
  phi_mean <- matrix(
    data = colMeans(x = x),
    nrow = p
  )
  colnames(x = phi_mean) <- rownames(x = phi_mean) <- varnames
  .BetaDraws(
    delta_t = delta_t,
    varnames = varnames,
    phi = phi,
    phi_hat = phi_mean,
    ncores = ncores
  )
}
