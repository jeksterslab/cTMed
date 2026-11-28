#' Bootstrap Draws of the Effect Centrality
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Bootstrap draws of the drift matrix.
#' @param phi_hat Numeric matrix.
#'   Estimated drift matrix.
#' @param type Character string.
#'   `"total"`, `"direct"`, or `"indirect"`.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.BootCentral <- function(phi,
                         phi_hat,
                         delta_t,
                         type,
                         ncores = NULL) {
  .CentralDraws(
    delta_t = delta_t,
    type = type,
    varnames = colnames(x = phi_hat),
    phi = phi,
    phi_hat = phi_hat,
    ncores = ncores
  )
}
