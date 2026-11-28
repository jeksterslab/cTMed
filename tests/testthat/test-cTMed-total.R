## ---- test-cTMed-total
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "Total"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
        testthat::expect_true(
          object = (
            answer - Total(
              phi = phi,
              delta_t = delta_t
            )$output[3, 1]
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "TotalVec"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
        testthat::expect_true(
          object = all(
            (
              as.vector(
                x = expm::expm(x = delta_t * phi)
              ) - as.vector(
                x = cTMed:::.TotalVec(
                  phi_vec = as.vector(x = phi),
                  delta_t = delta_t
                )
              )
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "TotalDeltaT"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
        testthat::expect_true(
          object = all(
            (
              as.vector(
                x = expm::expm(x = delta_t * phi)
              ) - as.vector(
                x = cTMed:::.TotalDeltaT(
                  phi = phi,
                  delta_t = delta_t
                )
              )[seq_len(length.out = 3 * 3)]
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "Med"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
        testthat::expect_true(
          object = (
            answer - Med(
              phi = phi,
              delta_t = delta_t,
              from = "x",
              to = "y",
              med = "m"
            )$output[, "total"]
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        med <- Med(
          phi = phi,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = med)
        summary(object = med)
        plot(x = med)
        plot(x = med, col = 1:3)
        med <- Med(
          phi = phi,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = med)
        summary(object = med)
        testthat::expect_error(
          object = plot(x = med)
        )
        total <- Total(
          phi = phi,
          delta_t = 2
        )
        print(x = total)
      }
    )
  },
  text = "test-cTMed-total",
  tol = 0.01
)
