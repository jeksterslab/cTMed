## ---- test-cTMed-mc-beta
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCBeta"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        answer <- as.vector(
          x = expm::expm(x = delta_t * phi)
        )
        mc <- MCBeta(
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
        delta_t <- 2
        answer <- as.vector(
          x = expm::expm(x = delta_t * phi)
        )
        mc <- MCBeta(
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
        mc <- MCBeta(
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
  text = "test-cTMed-mc-beta",
  tol = 0.01
)
