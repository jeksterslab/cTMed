## ---- test-cTMed-posterior-med-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "PosteriorMedStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")
        delta_t <- 2
        answer <- MedStd(
          phi = phi,
          sigma = sigma,
          delta_t = delta_t,
          from = "x",
          to = "y",
          med = "m"
        )$output[1, 1:3]
        posterior <- PosteriorMedStd(
          phi = rep(
            x = list(phi),
            times = 10
          ),
          sigma = rep(
            x = list(sigma),
            times = 10
          ),
          delta_t = delta_t,
          from = "x",
          to = "y",
          med = "m"
        )
        testthat::expect_true(
          object = all(
            abs(
              x = answer - summary(object = posterior)$est
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")
        posterior <- PosteriorMedStd(
          phi = rep(
            x = list(phi),
            times = 10
          ),
          sigma = rep(
            x = list(sigma),
            times = 10
          ),
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = posterior)
        summary(object = posterior)
        stats::confint(object = posterior, level = 0.95)
        plot(x = posterior)
        posterior <- PosteriorMedStd(
          phi = rep(
            x = list(phi),
            times = 10
          ),
          sigma = rep(
            x = list(sigma),
            times = 10
          ),
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = posterior)
        summary(object = posterior)
        stats::confint(object = posterior, level = 0.95)
        testthat::expect_error(
          object = plot(x = posterior)
        )
      }
    )
  },
  text = "test-cTMed-posterior-med-std",
  tol = 1e-06
)
