#' Bootstrap Draws of the Standardized Total Effect Matrix
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param phi List of numeric matrices.
#'   Bootstrap draws of the drift matrix.
#' @param sigma List of numeric matrices.
#'   Bootstrap draws of the process noise covariance matrix.
#' @param phi_hat Numeric matrix.
#'   Estimated drift matrix.
#' @param sigma_hat Numeric matrix.
#'   Estimated process noise covariance matrix.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.BootBetaStd <- function(phi,
                         sigma,
                         phi_hat,
                         sigma_hat,
                         delta_t,
                         ncores = NULL) {
  .BetaDraws(
    delta_t = delta_t,
    varnames = colnames(x = phi_hat),
    phi = phi,
    sigma = sigma,
    phi_hat = phi_hat,
    sigma_hat = sigma_hat,
    ncores = ncores
  )
}
