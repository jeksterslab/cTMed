## ---- test-cTMed-mc-indirect-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCIndirectCentral"),
      code = {
        testthat::skip_on_cran()
        answer <- c(
          0.0000000,
          0.4008043,
          0.0000000
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        mc <- MCIndirectCentral(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = delta_t,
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
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        mc <- MCIndirectCentral(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1:5,
          R = 1000,
          seed = NULL,
          test_phi = FALSE
        )
        print(x = mc)
        summary(object = mc)
        stats::confint(object = mc, level = 0.95)
        plot(x = mc)
        mc <- MCIndirectCentral(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1,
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
  text = "test-cTMed-mc-indirect-central",
  tol = 0.01
)
