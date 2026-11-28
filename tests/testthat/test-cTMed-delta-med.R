## ---- test-cTMed-delta-med
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "DeltaMed"),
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
        delta <- DeltaMed(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 2,
          from = "x",
          to = "y",
          med = "m"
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
        delta <- DeltaMed(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = delta)
        summary(object = delta)
        stats::confint(object = delta, level = 0.95)
        plot(x = delta)
        delta <- DeltaMed(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m"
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
  text = "test-cTMed-delta-med",
  tol = 0.01
)
