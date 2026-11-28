## ---- test-cTMed-mc-med-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCMedStd"),
      code = {
        testthat::skip_on_cran()
        total <- 0.0854
        direct <- -0.3429
        indirect <- 0.4283
        answer <- c(
          total,
          direct,
          indirect
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 2,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          seed = 42
        )
        testthat::expect_true(
          object = all(
            (
              answer - summary(object = mc)$est
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        total <- 0.0854
        direct <- -0.3429
        indirect <- 0.4283
        answer <- c(
          total,
          direct,
          indirect
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          seed = NULL,
          test_phi = FALSE
        )
        print(x = mc)
        summary(object = mc)
        stats::confint(object = mc, level = 0.95)
        plot(x = mc)
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          seed = NULL,
          test_phi = FALSE
        )
        print(x = mc)
        summary(object = mc)
        stats::confint(object = mc, level = 0.95)
        testthat::expect_error(
          object = plot(x = mc)
        )
      }
    )
  },
  text = "test-cTMed-mc-med-std",
  tol = 0.01
)
