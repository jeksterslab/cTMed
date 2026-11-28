## ---- test-cTMed-posterior-indirect-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "PosteriorIndirectCentral"),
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
        phi <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = 1000L,
          seed = 42
        )$output
        posterior <- PosteriorIndirectCentral(
          phi = phi,
          delta_t = delta_t
        )
        testthat::expect_true(
          object = all(
            (
              answer - summary(object = posterior)$est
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
        phi <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = 1000L,
          seed = 42
        )$output
        posterior <- PosteriorIndirectCentral(
          phi = phi,
          delta_t = 1:5
        )
        print(x = posterior)
        summary(object = posterior)
        stats::confint(object = posterior, level = 0.95)
        plot(x = posterior)
        posterior <- PosteriorIndirectCentral(
          phi = phi,
          delta_t = 1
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
  text = "test-cTMed-posterior-indirect-central",
  tol = 0.01
)
