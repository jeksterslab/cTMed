## ---- test-cTMed-mc-total-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCTotalCentral"),
      code = {
        testthat::skip_on_cran()
        answer <- c(
          0.7297791,
          0.4398068,
          0.0000000
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        mc <- MCTotalCentral(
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
        mc <- MCTotalCentral(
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
        mc <- MCTotalCentral(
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
  text = "test-cTMed-mc-total-central",
  tol = 0.01
)
