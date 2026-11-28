#' Confidence Intervals for the Effects
#'
#' Shared by `confint.ctmeddelta()`, `confint.ctmedmc()`,
#' and `confint.ctmedboot()`.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param object Object of class `ctmeddelta`, `ctmedmc`, or `ctmedboot`.
#' @param ci List of matrices.
#'   Output of `.DeltaCI()`, `.MCCI()`, or `.BootCI()`.
#' @param parm Integer vector.
#'   Rows of each matrix in `ci` to keep.
#' @param cols Integer vector.
#'   Columns of each matrix in `ci` to keep:
#'   the estimate and the two confidence limits.
#'
#' @return A data frame of confidence intervals.
#'
#' @keywords cTMed internal
#' @noRd
.ConfintCI <- function(object,
                       ci,
                       parm,
                       cols) {
  ci <- lapply(
    X = ci,
    FUN = function(i) {
      out <- i[parm, cols, drop = FALSE]
      colnames(x = out) <- gsub(
        pattern = "%",
        replacement = " %",
        x = colnames(x = out)
      )
      out
    }
  )
  .CIFrame(
    ci = ci,
    network = object$args$network
  )
}
