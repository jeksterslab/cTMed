## ---- test-cTMed-boot-indirect-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "BootIndirectCentral"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        answer <- c(
          0.0000000,
          0.4008043,
          0.0000000
        )
        R <- 1000
        mc <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = R,
          seed = 42
        )$output
        boot <- BootIndirectCentral(
          phi = mc,
          phi_hat = phi,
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
        vcov_phi_vec <- .FixtureVcovPhiVec()
        R <- 1000
        mc <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = R,
          seed = 42
        )$output
        boot <- BootIndirectCentral(
          phi = mc,
          phi_hat = phi,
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
        boot <- BootIndirectCentral(
          phi = mc,
          phi_hat = phi,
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
  text = "test-cTMed-boot-indirect-central",
  tol = 0.01
)
