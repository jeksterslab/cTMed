## ---- test-cTMed-mc-phi-sigma-diag
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = text,
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
        sigma <- diag(
          x = diag(x = sigma),
          nrow = nrow(x = sigma),
          ncol = ncol(x = sigma)
        )
        colnames(x = sigma) <- rownames(x = sigma) <- colnames(x = phi)
        sigma_vech_diag <- c(1, 4, 6)
        q <- length(x = phi)
        keep <- c(
          seq_len(length.out = q),
          q + sigma_vech_diag
        )
        vcov_theta <- vcov_theta[keep, keep, drop = FALSE]
        R <- 1000
        mc <- MCPhiSigma(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          R = R,
          sigma_diag = TRUE,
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
            abs(
              x = as.vector(x = sigma - mc_sigma)
            ) <= tol
          )
        )
        testthat::expect_true(
          object = all(
            abs(
              x = mc_sigma[lower.tri(x = mc_sigma) | upper.tri(x = mc_sigma)]
            ) <= .Machine$double.eps
          )
        )
        mc <- MCPhiSigma(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          R = R,
          test_phi = FALSE,
          sigma_diag = TRUE,
          seed = 42
        )
        print(x = mc)
      }
    )
  },
  text = "test-cTMed-mc-phi-sigma-diag",
  tol = 0.01
)
