## ---- test-cTMed-delta-beta
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "DeltaBeta"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        vcov_phi_vec <- .FixtureVcovPhiVec()
        delta_t <- 2
        answer <- as.vector(
          x = expm::expm(x = delta_t * phi)
        )
        delta <- DeltaBeta(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = delta_t
        )
        testthat::expect_true(
          object = all(
            (
              answer - summary(object = delta)$est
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
        delta <- DeltaBeta(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1:5
        )
        print(x = delta)
        summary(object = delta)
        stats::confint(object = delta, level = 0.95)
        plot(x = delta)
        delta <- DeltaBeta(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1
        )
        print(x = delta)
        summary(object = delta)
        stats::confint(object = delta, level = 0.95)
        testthat::expect_error(
          object = plot(x = delta)
        )
      }
    )
  },
  text = "test-cTMed-delta-beta",
  tol = 0.01
)
