#' Total, Direct, and Indirect Effects Over Draws
#'
#' The engine of `.MCMed()`, `.MCMedStd()`, `.BootMed()`,
#' `.BootMedStd()`, `.PosteriorMed()`, and `.PosteriorMedStd()`.
#' The effects are standardized when `sigma` or `mc$theta` is given.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param from Positive integer.
#'   Index of the independent variable.
#' @param to Positive integer.
#'   Index of the dependent variable.
#' @param med Numeric vector.
#'   Indices of the mediator variables.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.MedDraws <- function(delta_t,
                      from,
                      to,
                      med,
                      phi = NULL,
                      sigma = NULL,
                      phi_hat = NULL,
                      sigma_hat = NULL,
                      mc = NULL,
                      R = NULL,
                      ncores = NULL,
                      seed = NULL) {
  if (is.null(x = sigma) && is.null(x = mc$theta)) {
    eval_fun <- .MedsDraws
  } else {
    eval_fun <- .MedsStdDraws
  }
  .Draws(
    eval_fun = eval_fun,
    args = list(
      from = from,
      to = to,
      med = med
    ),
    varnames = c(
      "total",
      "direct",
      "indirect",
      "interval"
    ),
    delta_t = delta_t,
    phi = phi,
    sigma = sigma,
    phi_hat = phi_hat,
    sigma_hat = sigma_hat,
    mc = mc,
    R = R,
    ncores = ncores,
    seed = seed
  )
}
