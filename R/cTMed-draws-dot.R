#' Evaluate Draws Over Every Time Interval
#'
#' The engine of the Monte Carlo, bootstrap, and posterior helpers.
#' It splits the draws into one chunk per core,
#' evaluates every chunk over every time interval in one C++ call,
#' and returns the per-interval output.
#' The Monte Carlo draws are generated in the workers, one chunk each.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param eval_fun Function.
#'   The C++ function that evaluates a list of draws.
#'   See `.DrawsFun()`.
#' @param args Named list.
#'   Further arguments to `eval_fun`, other than `draws` and `delta_t`.
#' @param varnames Character vector.
#'   Column names of the output.
#' @param delta_t Numeric vector.
#'   Time intervals.
#' @param phi List of numeric matrices or `NULL`.
#'   Draws of the drift matrix (bootstrap and posterior).
#' @param sigma List of numeric matrices or `NULL`.
#'   Draws of the process noise covariance matrix
#'   (standardized effects).
#' @param phi_hat Numeric matrix or `NULL`.
#'   The drift matrix that gives the point estimate.
#'   `NULL` uses the means of the draws.
#' @param sigma_hat Numeric matrix or `NULL`.
#'   The process noise covariance matrix that gives the point estimate
#'   (standardized effects).
#' @param mc List or `NULL`.
#'   Monte Carlo settings. See `.DrawsFun()`.
#' @param R Positive integer or `NULL`.
#'   Number of Monte Carlo draws.
#' @param ncores Positive integer or `NULL`.
#'   Number of cores.
#' @param seed Integer or `NULL`.
#'   Random seed.
#'
#' @return A list with one element per time interval,
#'   each a list with the elements
#'   `delta_t`, `est`, and `thetahatstar`.
#'
#' @keywords cTMed internal
#' @noRd
.Draws <- function(eval_fun,
                   args,
                   varnames,
                   delta_t,
                   phi = NULL,
                   sigma = NULL,
                   phi_hat = NULL,
                   sigma_hat = NULL,
                   mc = NULL,
                   R = NULL,
                   ncores = NULL,
                   seed = NULL) {
  args <- c(list(delta_t = delta_t), args)
  if (is.null(x = mc)) {
    R <- length(x = phi)
  }
  chunks <- .Chunks(
    n = R,
    ncores = ncores
  )
  if (is.null(x = mc)) {
    if (is.null(x = sigma)) {
      x <- lapply(
        X = chunks,
        FUN = function(i) {
          phi[i]
        }
      )
    } else {
      x <- lapply(
        X = chunks,
        FUN = function(i) {
          lapply(
            X = i,
            FUN = function(j) {
              list(
                phi[[j]],
                sigma[[j]]
              )
            }
          )
        }
      )
    }
  } else {
    x <- lapply(
      X = chunks,
      FUN = length
    )
  }
  out <- .Lapply(
    X = x,
    FUN = .DrawsFun(
      eval_fun = eval_fun,
      args = args,
      mc = mc
    ),
    ncores = ncores,
    seed = seed
  )
  if (!is.null(x = phi_hat)) {
    if (is.null(x = sigma_hat)) {
      hat <- list(phi_hat)
    } else {
      hat <- list(
        list(
          phi_hat,
          sigma_hat
        )
      )
    }
    est <- do.call(
      what = eval_fun,
      args = c(list(draws = hat), args)
    )
  }
  lapply(
    X = seq_along(along.with = delta_t),
    FUN = function(t) {
      thetahatstar <- do.call(
        what = "rbind",
        args = lapply(
          X = out,
          FUN = function(x) {
            x[[t]]
          }
        )
      )
      colnames(x = thetahatstar) <- varnames
      if (is.null(x = phi_hat)) {
        est_t <- colMeans(x = thetahatstar)
      } else {
        est_t <- est[[t]][1, ]
        names(x = est_t) <- varnames
      }
      list(
        delta_t = delta_t[t],
        est = est_t,
        thetahatstar = thetahatstar
      )
    }
  )
}
