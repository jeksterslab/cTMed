#' Stack Per-Interval Confidence Intervals Into a Data Frame
#'
#' Shared by the `summary` and `confint` methods
#' of `ctmeddelta`, `ctmedmc`, and `ctmedboot`.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param ci List of matrices.
#'   One matrix per time interval,
#'   with the effects in the rows.
#' @param network Logical.
#'   If `TRUE`, the first column is `variable`;
#'   otherwise, it is `effect`.
#'
#' @return A data frame with the effect (or variable) names
#'   in the first column, then the columns of `ci`.
#'
#' @keywords cTMed internal
#' @noRd
.CIFrame <- function(ci,
                     network) {
  ci <- do.call(
    what = "rbind",
    args = ci
  )
  effect <- rownames(x = ci)
  ci <- as.data.frame(
    x = ci
  )
  if (network) {
    ci$variable <- effect
  } else {
    ci$effect <- effect
  }
  rownames(x = ci) <- NULL
  varnames <- colnames(x = ci)
  p <- dim(x = ci)[2]
  varnames <- varnames[c(p, 1:(p - 1))]
  ci[, varnames]
}
