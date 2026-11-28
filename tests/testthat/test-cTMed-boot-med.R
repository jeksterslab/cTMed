## ---- test-cTMed-boot-med
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "BootMed"),
      code = {
        testthat::skip_on_cran()
        total <- 0.0799008
        direct <- -0.3209035
        indirect <- 0.4008043
        answer <- c(
          total,
          direct,
          indirect
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        R <- 1000
        mc <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = R,
          seed = 42
        )$output
        boot <- BootMed(
          phi = mc,
          phi_hat = phi,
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
        total <- 0.0799008
        direct <- -0.3209035
        indirect <- 0.4008043
        answer <- c(
          total,
          direct,
          indirect
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        R <- 1000
        mc <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = R,
          seed = 42
        )$output
        boot <- BootMed(
          phi = mc,
          phi_hat = phi,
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
        boot <- BootMed(
          phi = mc,
          phi_hat = phi,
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
  text = "test-cTMed-boot-med",
  tol = 0.01
)
