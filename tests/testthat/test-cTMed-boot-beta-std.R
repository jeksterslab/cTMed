## ---- test-cTMed-boot-beta-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "BootBetaStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        answer <- as.vector(
          x = total_std
        )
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
        boot <- BootBetaStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = delta_t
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
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        answer <- as.vector(
          x = total_std
        )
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
        boot <- BootBetaStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = 1:5
        )
        print(x = boot)
        summary(object = boot)
        stats::confint(object = boot)
        plot(x = boot)
        print(x = boot, type = "bc")
        summary(object = boot, type = "bc")
        stats::confint(object = boot, type = "bc")
        plot(x = boot, type = "bc")
        boot <- BootBetaStd(
          phi = mc_phi,
          sigma = mc_sigma,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = 1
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
  text = "test-cTMed-boot-beta-std",
  tol = 0.01
)
