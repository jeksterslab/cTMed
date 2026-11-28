## ---- test-cTMed-mc-phi
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCPhi"),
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
        mc <- (1 / R) * Reduce(f = `+`, x = mc)
        testthat::expect_true(
          object = all(
            (
              as.vector(x = phi - mc)
            ) <= tol
          )
        )
        mc <- MCPhi(
          phi = phi,
          vcov_phi_vec = vcov_phi_vec,
          R = R,
          test_phi = FALSE,
          seed = 42
        )
        print(x = mc)
      }
    )
  },
  text = "test-cTMed-mc-phi",
  tol = 0.01
)
