#' Plot the Confidence Intervals
#'
#' Shared by `plot.ctmeddelta()`, `plot.ctmedmc()`, and
#' `plot.ctmedboot()`.
#' It calls `.PlotCentralCI()`, `.PlotMedCI()`, or `.PlotBetaCI()`.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param x Object of class `ctmeddelta`, `ctmedmc`, or `ctmedboot`.
#' @param alpha Numeric.
#'   Significance level.
#' @param col Character vector or `NULL`.
#'   Colors.
#' @param type Character string or `NULL`.
#'   Bootstrap confidence interval type,
#'   passed to `.PlotCentralCI()`, `.PlotMedCI()`, and `.PlotBetaCI()`.
#'   `NULL` uses their default.
#'
#' @return Returns `NULL` invisibly, as the plot functions do.
#'
#' @keywords cTMed internal
#' @noRd
.PlotCI <- function(x,
                    alpha,
                    col,
                    type = NULL) {
  args <- list(
    object = x,
    alpha = alpha,
    col = col
  )
  if (!is.null(x = type)) {
    args$type <- type
  }
  if (x$args$network) {
    do.call(
      what = .PlotCentralCI,
      args = args
    )
  } else {
    if (grepl(pattern = "Med", x = x$fun)) {
      do.call(
        what = .PlotMedCI,
        args = args
      )
    }
    if (grepl(pattern = "Beta", x = x$fun)) {
      do.call(
        what = .PlotBetaCI,
        args = args
      )
    }
  }
}
