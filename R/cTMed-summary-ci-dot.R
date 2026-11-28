#' Summary of the Confidence Intervals
#'
#' Shared by `summary.ctmeddelta()`, `summary.ctmedmc()`,
#' and `summary.ctmedboot()`.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param object Object of class `ctmeddelta`, `ctmedmc`, or `ctmedboot`.
#' @param ci List of matrices.
#'   Output of `.DeltaCI()`, `.MCCI()`, or `.BootCI()`.
#' @param alpha Numeric vector.
#'   Significance level.
#' @param digits Integer.
#'   Number of decimal places to display.
#' @param class Character string.
#'   Class of the output.
#' @param type Character string or `NULL`.
#'   Bootstrap confidence interval type.
#'   `NULL` for the delta and Monte Carlo methods.
#'
#' @return A data frame of class `class`,
#'   with the attributes `fit`, `print_summary`, `alpha`,
#'   `type` (when given), and `digits`.
#'
#' @keywords cTMed internal
#' @noRd
.SummaryCI <- function(object,
                       ci,
                       alpha,
                       digits,
                       class,
                       type = NULL) {
  ci <- .CIFrame(
    ci = ci,
    network = object$args$network
  )
  print_summary <- ci
  num_cols <- sapply(
    X = print_summary,
    FUN = is.numeric
  )
  print_summary[num_cols] <- lapply(
    X = print_summary[num_cols],
    FUN = round,
    digits = digits
  )
  attr(
    x = ci,
    which = "fit"
  ) <- object
  attr(
    x = ci,
    which = "print_summary"
  ) <- print_summary
  attr(
    x = ci,
    which = "alpha"
  ) <- alpha
  if (!is.null(x = type)) {
    attr(
      x = ci,
      which = "type"
    ) <- type
  }
  attr(
    x = ci,
    which = "digits"
  ) <- digits
  class(ci) <- class
  ci
}
