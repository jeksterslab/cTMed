#' Total Effect Matrix Over Draws
#'
#' The engine of `.MCBeta()`, `.MCBetaStd()`, `.BootBeta()`,
#' `.BootBetaStd()`, `.PosteriorBeta()`, and `.PosteriorBetaStd()`.
#' The effects are standardized when `sigma` or `mc$theta` is given.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams .Draws
#' @param varnames Character vector.
#'   Variable names.
#'
#' @return See `.Draws()`.
#'
#' @keywords cTMed internal
#' @noRd
.BetaDraws <- function(delta_t,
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
    eval_fun <- .BetasDraws
  } else {
    eval_fun <- .BetasStdDraws
  }
  .Draws(
    eval_fun = eval_fun,
    args = list(),
    varnames = .BetaVarnames(varnames = varnames),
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
