#' Bootstrap Draws of the Standardized Total, Direct, and Indirect Effects
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .MedDraws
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
.BootMedStd <- function(phi,
                        sigma,
                        phi_hat,
                        sigma_hat,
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
    phi_hat = phi_hat,
    sigma_hat = sigma_hat,
    ncores = ncores
  )
}
