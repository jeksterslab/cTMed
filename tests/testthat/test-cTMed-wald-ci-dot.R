## ---- test-cTMed-wald-ci-dot
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 n,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "t"),
      code = {
        testthat::skip_on_cran()
        x <- data.frame(
          x1 = stats::rnorm(n = n),
          x2 = stats::rnorm(n = n),
          x3 = stats::rnorm(n = n)
        )
        x$y <- data.matrix(frame = x) %*% c(.5, .25, 0) + stats::rnorm(n = n)
        lm_obj <- stats::lm(
          formula = y ~ .,
          data = x
        )
        lm_ci <- stats::confint(object = lm_obj)
        k <- ncol(x = x)
        student <- cTMed:::.CIWald(
          est = stats::coef(object = lm_obj),
          se = sqrt(x = diag(x = stats::vcov(object = lm_obj))),
          alpha = 0.05,
          z = FALSE,
          df = n - k,
          test = FALSE
        )
        z <- cTMed:::.CIWald(
          est = stats::coef(object = lm_obj),
          se = sqrt(x = diag(x = stats::vcov(object = lm_obj))),
          alpha = 0.05,
          z = TRUE,
          test = FALSE
        )
        testthat::expect_true(
          object = all(
            abs(
              x = lm_ci[, 1] - student[, 6]
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = lm_ci[, 2] - student[, 7]
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "z"),
      code = {
        testthat::skip_on_cran()
        x <- data.frame(
          x1 = stats::rnorm(n = n),
          x2 = stats::rnorm(n = n),
          x3 = stats::rnorm(n = n)
        )
        x$y <- data.matrix(frame = x) %*% c(.5, .25, 0) + stats::rnorm(n = n)
        lm_obj <- stats::lm(
          formula = y ~ .,
          data = x
        )
        lm_ci <- stats::confint(object = lm_obj)
        k <- ncol(x = x)
        student <- cTMed:::.CIWald(
          est = stats::coef(object = lm_obj),
          se = sqrt(x = diag(x = stats::vcov(object = lm_obj))),
          alpha = 0.05,
          z = FALSE,
          df = n - k,
          test = FALSE
        )
        z <- cTMed:::.CIWald(
          est = stats::coef(object = lm_obj),
          se = sqrt(x = diag(x = stats::vcov(object = lm_obj))),
          alpha = 0.05,
          z = TRUE,
          test = FALSE
        )
        testthat::expect_true(
          object = all(
            abs(
              x = lm_ci[, 1] - z[, 5]
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = lm_ci[, 2] - z[, 6]
            ) <= tol
          )
        )
      }
    )
  },
  text = "test-cTMed-wald-ci-dot",
  n = 10^6,
  tol = 0.01
)
