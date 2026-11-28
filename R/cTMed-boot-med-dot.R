#' Bootstrap Draws of the Total, Direct, and Indirect Effects
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .MedDraws
#' @param phi List of numeric matrices.
#'   Bootstrap draws of the drift matrix.
#' @param phi_hat Numeric matrix.
#'   Estimated drift matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.BootMed <- function(phi,
                     phi_hat,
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
    phi_hat = phi_hat,
    ncores = ncores
  )
}
