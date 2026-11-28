#' Posterior Distribution
#' for the Elements of the Standardized Matrix of Lagged Coefficients
#' Over a Specific Time Interval
#' or a Range of Time Intervals
#'
#' This function generates a posterior
#' distribution
#' for the elements of the standardized matrix of lagged coefficients
#' \eqn{\boldsymbol{\beta}}
#' over a specific time interval \eqn{\Delta t}
#' or a range of time intervals
#' using the posterior distribution
#' of the first-order stochastic differential equation model
#' drift matrix \eqn{\boldsymbol{\Phi}} and
#' process noise covariance matrix \eqn{\boldsymbol{\Sigma}}.
#'
#' @details See [TotalStd()] for more details.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @inheritParams PosteriorBeta
#' @param sigma List of numeric matrices.
#'   Each element of the list is a sample
#'   from the posterior distribution
#'   of the process noise covariance matrix
#'   (\eqn{\boldsymbol{\Sigma}}).
#'   Each matrix should have row and column names
#'   pertaining to the variables in the system.
#'
#' @inherit IndirectStd references
#'
#' @return Returns an object
#'   of class `ctmedmc` which is a list with the following elements:
#'   \describe{
#'     \item{call}{Function call.}
#'     \item{args}{Function arguments.}
#'     \item{fun}{Function used ("PosteriorBetaStd").}
#'     \item{output}{A list of length `length(delta_t)`.}
#'   }
#'   Each element in the `output` list has the following elements:
#'   \describe{
#'     \item{est}{Mean of the posterior distribution
#'       of the elements of the standardized matrix of lagged coefficients.}
#'     \item{thetahatstar}{Posterior distribution of the
#'       elements of the standardized matrix of lagged coefficients.}
#'   }
#'
#' @examples
#' set.seed(42)
#' phi <- matrix(
#'   data = c(
#'     -0.357, 0.771, -0.450,
#'     0.000, -0.511, 0.729,
#'     0.000, 0.000, -0.693
#'   ),
#'   nrow = 3
#' )
#' colnames(phi) <- rownames(phi) <- c("x", "m", "y")
#' sigma <- matrix(
#'   data = c(
#'     0.24455556, 0.02201587, -0.05004762,
#'     0.02201587, 0.07067800, 0.01539456,
#'     -0.05004762, 0.01539456, 0.07553061
#'   ),
#'   nrow = 3
#' )
#' colnames(sigma) <- rownames(sigma) <- c("x", "m", "y")
#' input <- MCPhiSigma(
#'   phi = phi,
#'   sigma = sigma,
#'   vcov_theta = 0.001 * diag(15),
#'   R = 100L,
#'   seed = 42
#' )$output
#' phi <- lapply(
#'   X = input,
#'   FUN = function(x) {
#'     x[[1]]
#'   }
#' )
#' sigma <- lapply(
#'   X = input,
#'   FUN = function(x) {
#'     x[[2]]
#'   }
#' )
#'
#' # Specific time interval ----------------------------------------------------
#' PosteriorBetaStd(
#'   phi = phi,
#'   sigma = sigma,
#'   delta_t = 1
#' )
#'
#' # Range of time intervals ---------------------------------------------------
#' posterior <- PosteriorBetaStd(
#'   phi = phi,
#'   sigma = sigma,
#'   delta_t = 1:5
#' )
#' plot(posterior)
#'
#' # Methods -------------------------------------------------------------------
#' # PosteriorBetaStd has a number of methods including
#' # print, summary, confint, and plot
#' print(posterior)
#' summary(posterior)
#' confint(posterior, level = 0.95)
#' plot(posterior)
#'
#' @family Continuous-Time Mediation Functions
#' @keywords cTMed beta posterior
#' @export
PosteriorBetaStd <- function(phi,
                             sigma,
                             delta_t,
                             ncores = NULL,
                             tol = 0.001) {
  stopifnot(
    is.list(x = phi),
    is.list(x = sigma),
    length(x = phi) == length(x = sigma),
    length(x = phi) > 0,
    is.matrix(x = phi[[1]]),
    is.matrix(x = sigma[[1]])
  )
  idx <- rownames(x = phi[[1]])
  stopifnot(
    idx == colnames(x = phi[[1]]),
    idx == rownames(x = sigma[[1]]),
    idx == colnames(x = sigma[[1]])
  )
  delta_t <- sort(
    x = unique(
      x = pmax(
        delta_t,
        tol
      )
    )
  )
  args <- list(
    phi = phi,
    sigma = sigma,
    delta_t = delta_t,
    ncores = ncores,
    method = "posterior",
    network = FALSE,
    standardized = TRUE
  )
  output <- .PosteriorBetaStd(
    phi = phi,
    sigma = sigma,
    delta_t = delta_t,
    ncores = ncores
  )
  names(x = output) <- delta_t
  out <- list(
    call = match.call(),
    args = args,
    fun = "PosteriorBetaStd",
    output = output
  )
  class(x = out) <- c(
    "ctmedmc",
    class(x = out)
  )
  out
}
