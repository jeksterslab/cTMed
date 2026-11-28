## ---- test-cTMed-boot-med-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "BootMedStd"),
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
        delta_t <- 2
        R <- 1000
        mc <- MCPhiSigma(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          R = R,
          seed = 42
        )$output
        mc_phi <- lapply(
          X = mc,
          FUN = function(i) {
            i[[1]]
          }
        )
        mc_sigma <- lapply(
          X = mc,
          FUN = function(i) {
            i[[2]]
          }
        )
        boot <- BootMedStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = delta_t,
          from = "x",
          to = "y",
          med = "m"
        )
        testthat::expect_true(
          object = all(
            (
              answer - summary(object = boot)$est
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
        delta_t <- 2
        R <- 1000
        mc <- MCPhiSigma(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          R = R,
          seed = 42
        )$output
        mc_phi <- lapply(
          X = mc,
          FUN = function(i) {
            i[[1]]
          }
        )
        mc_sigma <- lapply(
          X = mc,
          FUN = function(i) {
            i[[2]]
          }
        )
        boot <- BootMedStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = boot)
        summary(object = boot)
        stats::confint(object = boot)
        plot(x = boot)
        print(x = boot, type = "bc")
        summary(object = boot, type = "bc")
        stats::confint(object = boot, type = "bc")
        plot(x = boot, type = "bc")
        boot <- BootMedStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = boot)
        summary(object = boot)
        stats::confint(object = boot, level = 0.95)
        print(x = boot, type = "bc")
        summary(object = boot, type = "bc")
        stats::confint(object = boot, type = "bc", level = 0.95)
        testthat::expect_error(
          object = plot(x = boot)
        )
      }
    )
  },
  text = "test-cTMed-boot-med-std",
  tol = 0.01
)
