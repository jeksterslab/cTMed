#' Bootstrap Draws of the Total Effect Matrix
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Bootstrap draws of the drift matrix.
#' @param phi_hat Numeric matrix.
#'   Estimated drift matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.BootBeta <- function(phi,
                      phi_hat,
                      delta_t,
                      ncores = NULL) {
  .BetaDraws(
    delta_t = delta_t,
    varnames = colnames(x = phi_hat),
    phi = phi,
    phi_hat = phi_hat,
    ncores = ncores
  )
}
