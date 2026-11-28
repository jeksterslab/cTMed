#' Split Indices Into Contiguous Chunks
#'
#' Splits `seq_len(n)` into one contiguous chunk per core,
#' so that each parallel worker gets one chunk of draws.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param n Positive integer.
#'   Number of draws.
#' @param ncores Positive integer or `NULL`.
#'   Number of cores.
#'   `NULL` or a value less than two gives one chunk.
#'
#' @return A list of integer vectors.
#'   There are `min(ncores, n)` chunks, of near-equal sizes.
#'
#' @examples
#' .Chunks(n = 10, ncores = 3)
#'
#' @keywords cTMed internal
#' @noRd
.Chunks <- function(n,
                    ncores = NULL) {
  k <- 1L
  if (!is.null(x = ncores)) {
    k <- max(1L, min(as.integer(x = ncores), as.integer(x = n)))
  }
  if (k == 1L) {
    list(seq_len(length.out = n))
  } else {
    unname(
      obj = split(
        x = seq_len(length.out = n),
        f = cut(
          x = seq_len(length.out = n),
          breaks = k,
          labels = FALSE
        )
      )
    )
  }
}
