## ---- test-cTMed-lapply
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    testthat::skip_on_cran()
    draw <- function(i) {
      stats::rnorm(n = 3)
    }
    testthat::test_that(
      desc = paste(text, "serial"),
      code = {
        set.seed(seed = 42)
        expected <- lapply(
          X = seq_len(length.out = 4),
          FUN = draw
        )
        testthat::expect_identical(
          object = cTMed:::.Lapply(
            X = seq_len(length.out = 4),
            FUN = draw,
            seed = 42
          ),
          expected = expected
        )
        testthat::expect_identical(
          object = cTMed:::.Lapply(
            X = seq_len(length.out = 4),
            FUN = draw,
            ncores = 1,
            seed = 42
          ),
          expected = expected
        )
      }
    )
    lapply(
      X = c(TRUE, FALSE),
      FUN = function(fork) {
        testthat::test_that(
          desc = paste(text, "parallel, fork =", fork),
          code = {
            if (fork) {
              testthat::skip_on_os(os = "windows")
            }
            set.seed(seed = 1)
            before <- .Random.seed
            kind <- RNGkind()
            out_1 <- cTMed:::.Lapply(
              X = seq_len(length.out = 4),
              FUN = draw,
              ncores = 2,
              seed = 42,
              fork = fork
            )
            # the user's generator is restored
            testthat::expect_identical(
              object = .Random.seed,
              expected = before
            )
            testthat::expect_identical(
              object = RNGkind(),
              expected = kind
            )
            out_2 <- cTMed:::.Lapply(
              X = seq_len(length.out = 4),
              FUN = draw,
              ncores = 2,
              seed = 42,
              fork = fork
            )
            # same seed, same output
            testthat::expect_identical(
              object = out_1,
              expected = out_2
            )
            # the workers draw from different streams
            testthat::expect_false(
              object = isTRUE(
                x = all.equal(
                  target = out_1[[1]],
                  current = out_1[[2]]
                )
              )
            )
            testthat::expect_length(
              object = out_1,
              n = 4
            )
          }
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "parallel, set.seed() without seed"),
      code = {
        testthat::skip_on_os(os = "windows")
        set.seed(seed = 42)
        out_1 <- cTMed:::.Lapply(
          X = seq_len(length.out = 4),
          FUN = draw,
          ncores = 2
        )
        after_1 <- .Random.seed
        set.seed(seed = 42)
        out_2 <- cTMed:::.Lapply(
          X = seq_len(length.out = 4),
          FUN = draw,
          ncores = 2
        )
        testthat::expect_identical(
          object = out_1,
          expected = out_2
        )
        # the user's generator advanced by one draw, the same each time
        testthat::expect_identical(
          object = .Random.seed,
          expected = after_1
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "ncores above length(X)"),
      code = {
        testthat::skip_on_os(os = "windows")
        testthat::expect_identical(
          object = cTMed:::.Lapply(
            X = 1,
            FUN = function(i) {
              i + 1
            },
            ncores = 2
          ),
          expected = list(2)
        )
      }
    )
  },
  text = "test-cTMed-lapply"
)
