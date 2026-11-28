#' Effect Centrality Over Draws
#'
#' The engine of `.MCCentral()`, `.MCCentralStd()`, `.BootCentral()`,
#' `.BootCentralStd()`, `.PosteriorCentral()`, and
#' `.PosteriorCentralStd()`.
#' The effects are standardized when `sigma` or `mc$theta` is given.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param type Character string.
#'   `"total"`, `"direct"`, or `"indirect"`.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.CentralDraws <- function(delta_t,
                          type,
                          varnames,
                          phi = NULL,
                          sigma = NULL,
                          phi_hat = NULL,
                          sigma_hat = NULL,
                          mc = NULL,
                          R = NULL,
                          ncores = NULL,
                          seed = NULL) {
  if (is.null(x = sigma) && is.null(x = mc$theta)) {
    eval_fun <- .CentralsDraws
  } else {
    eval_fun <- .CentralsStdDraws
  }
  .Draws(
    eval_fun = eval_fun,
    args = list(type = type),
    varnames = c(
      varnames,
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
