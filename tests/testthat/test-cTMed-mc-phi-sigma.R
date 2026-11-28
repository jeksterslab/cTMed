## ---- test-cTMed-mc-phi-sigma
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCPhiSigma"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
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
        mc_phi <- (1 / R) * Reduce(f = `+`, x = mc_phi)
        mc_sigma <- lapply(
          X = mc,
          FUN = function(i) {
            i[[2]]
          }
        )
        mc_sigma <- (1 / R) * Reduce(f = `+`, x = mc_sigma)
        testthat::expect_true(
          object = all(
            (
              as.vector(x = sigma - mc_sigma)
            ) <= tol
          )
        )
        mc <- MCPhiSigma(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          R = R,
          test_phi = FALSE,
          seed = 42
        )
        print(x = mc)
      }
    )
  },
  text = "test-cTMed-mc-phi-sigma",
  tol = 0.01
)
