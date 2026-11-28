#' Make the Function Applied to Each Chunk of Draws
#'
#' Returns the function that [.Draws()] passes to [.Lapply()].
#' It is made here, and not inside [.Draws()],
#' so that its environment holds only `eval_fun`, `args`, and `mc`.
#' A PSOCK cluster then gets a small closure,
#' and not every draw with it.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param eval_fun Function.
#'   The C++ function that evaluates a list of draws
#'   (`.MedsDraws()`, `.CentralsDraws()`, `.BetasDraws()`,
#'   or their standardized versions).
#' @param args Named list.
#'   Further arguments to `eval_fun`.
#' @param mc List or `NULL`.
#'   `NULL` when the draws are given (bootstrap and posterior).
#'   Otherwise, the arguments of `.MCPhi()`
#'   (`phi`, `vcov_phi_vec_l`, and `test_phi`)
#'   or of `.MCPhiSigma()`
#'   (`theta`, `vcov_theta`, `test_phi`, and `sigma_diag`),
#'   without `r_n`.
#'
#' @return A function of one argument.
#'   With `mc = NULL`, it takes a list of draws.
#'   Otherwise, it takes the number of draws to generate.
#'   It returns the output of `eval_fun`.
#'
#' @keywords cTMed internal
#' @noRd
.DrawsFun <- function(eval_fun,
                      args,
                      mc = NULL) {
  force(x = eval_fun)
  force(x = args)
  force(x = mc)
  if (is.null(x = mc)) {
    function(x) {
      do.call(
        what = eval_fun,
        args = c(list(draws = x), args)
      )
    }
  } else {
    function(x) {
      if (is.null(x = mc$theta)) {
        draws <- .MCPhi(
          phi = mc$phi,
          vcov_phi_vec_l = mc$vcov_phi_vec_l,
          r_n = x,
          test_phi = mc$test_phi
        )
      } else {
        draws <- .MCPhiSigma(
          theta = mc$theta,
          vcov_theta = mc$vcov_theta,
          r_n = x,
          test_phi = mc$test_phi,
          sigma_diag = mc$sigma_diag
        )
      }
      do.call(
        what = eval_fun,
        args = c(list(draws = draws), args)
      )
    }
  }
}
