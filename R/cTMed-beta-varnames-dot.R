#' Column Names of the Vectorized Total Effect Matrix
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param varnames Character vector.
#'   Variable names.
#'
#' @return A character vector,
#'   `"from <j> to <i>"` in column-major order,
#'   followed by `"interval"`.
#'
#' @examples
#' .BetaVarnames(varnames = c("x", "m", "y"))
#'
#' @keywords cTMed internal
#' @noRd
.BetaVarnames <- function(varnames) {
  x <- expand.grid(
    to = varnames,
    from = varnames
  )
  c(
    sapply(
      X = seq_len(length.out = dim(x = x)[1]),
      FUN = function(i) {
        paste0("from ", x[i, 2], " to ", x[i, 1])
      }
    ),
    "interval"
  )
}
