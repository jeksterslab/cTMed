#' Print the Summary of the Confidence Intervals
#'
#' Shared by the `print` methods of
#' `summary.ctmeddelta`, `summary.ctmedmc`, and `summary.ctmedboot`.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param x Output of `.SummaryCI()`.
#'
#' @return Returns `x` invisibly.
#'
#' @keywords cTMed internal
#' @noRd
.PrintCI <- function(x) {
  print_summary <- attr(
    x = x,
    which = "print_summary"
  )
  object <- attr(
    x = x,
    which = "fit"
  )
  type <- attr(
    x = x,
    which = "type"
  )
  if (is.null(x = type)) {
    type_line <- ""
  } else {
    type_line <- paste0("type = ", type, "\n")
  }
  cat("Call:\n")
  base::print(x = object$call)
  if (object$args$network) {
    effect <- c(
      total = "Total",
      direct = "Direct",
      indirect = "Indirect"
    )[object$args$type]
    cat(
      paste0(
        "\n", effect, " Effect Centrality\n",
        type_line
      )
    )
  } else {
    # the *Beta* functions: elements of the matrix of lagged coefficients
    if (grepl(pattern = "Beta", x = object$fun)) {
      header <- "\nElements of the matrix of lagged coefficients\n"
    } else {
      header <- "\nTotal, Direct, and Indirect Effects\n"
    }
    if (is.null(x = type)) {
      type_line <- "\n"
    }
    cat(
      paste0(
        header,
        type_line
      )
    )
  }
  print(x = print_summary)
  invisible(x = x)
}
