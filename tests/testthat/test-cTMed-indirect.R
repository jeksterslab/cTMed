## ---- test-cTMed-indirect
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "Indirect"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.4008043
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
        testthat::expect_true(
          object = (
            answer - Indirect(
              phi = phi,
              delta_t = delta_t,
              from = "x",
              to = "y",
              med = "m"
            )$output
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "Med"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.4008043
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
            )$output[, "indirect"]
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.4008043
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        delta_t <- 2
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
        indirect <- Indirect(
          phi = phi,
          delta_t = delta_t,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = indirect)
      }
    )
  },
  text = "test-cTMed-indirect",
  tol = 0.01
)
