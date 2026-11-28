#' Apply a Function Over a List, Serially or in Parallel
#'
#' The parallel engine of the sampling helpers.
#' It applies `FUN` to each element of `X`
#' serially (`ncores` is `NULL` or less than two),
#' with forked workers ([parallel::mclapply()], on Linux and macOS),
#' or with a PSOCK cluster ([parallel::parLapply()], elsewhere).
#'
#' @details
#' Seeding.
#' On the serial path,
#' `set.seed(seed)` is called when `seed` is not `NULL`,
#' and the random number generator state advances,
#' as in a plain call to [lapply()].
#' On the parallel paths with a `seed`,
#' each worker gets its own L'Ecuyer-CMRG stream:
#' `RNGkind("L'Ecuyer-CMRG")` and `set.seed(seed)`
#' before [parallel::mclapply()] with `mc.set.seed = TRUE` (fork),
#' or [parallel::clusterSetRNGStream()] (PSOCK).
#' The same `seed` with the same `ncores` gives the same output.
#' The user's random number generator kind and `.Random.seed`
#' are restored on exit.
#' On the parallel paths without a `seed`,
#' the seed of the streams is drawn from the user's generator,
#' so `set.seed()` before the call also gives reproducible output,
#' and the user's generator advances by one draw.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param X List or vector.
#'   The elements to apply `FUN` to.
#' @param FUN Function.
#'   The function applied to each element of `X`.
#' @param ... Further arguments passed to `FUN`.
#' @param ncores Positive integer or `NULL`.
#'   Number of cores.
#'   `NULL` or a value less than two runs serially.
#'   A value greater than `length(X)` is set to `length(X)`.
#' @param seed Integer or `NULL`.
#'   Random seed.
#' @param fork Logical or `NULL`.
#'   `TRUE` uses forked workers,
#'   `FALSE` a PSOCK cluster.
#'   `NULL` uses forked workers on Linux and macOS,
#'   and a PSOCK cluster elsewhere.
#'
#' @return A list of the same length as `X`,
#'   as returned by [lapply()].
#'
#' @examples
#' out <- .Lapply(
#'   X = seq_len(4),
#'   FUN = function(i) {
#'     stats::rnorm(n = 1)
#'   },
#'   ncores = 2,
#'   seed = 42
#' )
#'
#' @keywords cTMed internal
#' @noRd
.Lapply <- function(X,
                    FUN,
                    ...,
                    ncores = NULL,
                    seed = NULL,
                    fork = NULL) {
  par <- FALSE
  if (!is.null(x = ncores)) {
    ncores <- as.integer(x = ncores)
    if (ncores > length(x = X)) {
      ncores <- length(x = X)
    }
    if (ncores > 1) {
      par <- TRUE
    }
  }
  if (par) {
    if (is.null(x = fork)) {
      fork <- Sys.info()["sysname"] %in% c("Linux", "Darwin")
    }
    if (is.null(x = seed)) {
      # streams from the user's generator: set.seed() is enough
      seed <- sample.int(n = .Machine$integer.max, size = 1)
    } else if (
      !exists(x = ".Random.seed", envir = globalenv(), inherits = FALSE)
    ) {
      # a session that has not used its generator yet has no .Random.seed
      stats::runif(n = 1)
    }
    # the seed vector also holds the generator kinds
    old_seed <- get(
      x = ".Random.seed",
      envir = globalenv(),
      inherits = FALSE
    )
    on.exit(
      expr = assign(
        x = ".Random.seed", # nolint: object_name_linter. Reason: R's name.
        value = old_seed,
        envir = globalenv()
      ),
      add = TRUE
    )
    if (fork) {
      RNGkind(kind = "L'Ecuyer-CMRG")
      set.seed(seed = seed)
      parallel::mclapply(
        X = X,
        FUN = FUN,
        ...,
        mc.cores = ncores,
        mc.set.seed = TRUE
      )
    } else {
      cl <- parallel::makeCluster(spec = ncores)
      on.exit(
        expr = parallel::stopCluster(cl = cl),
        add = TRUE
      )
      parallel::clusterSetRNGStream(
        cl = cl,
        iseed = seed
      )
      parallel::parLapply(
        cl = cl,
        X = X,
        fun = FUN,
        ...
      )
    }
  } else {
    if (!is.null(x = seed)) {
      set.seed(seed = seed)
    }
    lapply(
      X = X,
      FUN = FUN,
      ...
    )
  }
}
