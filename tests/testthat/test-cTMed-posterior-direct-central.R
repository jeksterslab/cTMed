## ---- test-cTMed-posterior-direct-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    if (requireNamespace(package = "expm")) {
      testthat::test_that(
        desc = paste(text, "PosteriorDirectCentral"),
        code = {
          testthat::skip_on_cran()
          phi <- .FixturePhi()
          colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
          vcov_phi_vec <- .FixtureVcovPhiVec()
          delta_t <- 2
          answer <- rep(
            x = 0.0,
            times = nrow(x = phi)
          )
          for (m in seq_len(length.out = nrow(x = phi))) {
            d <- diag(x = nrow(x = phi))
            d[m, m] <- 0
            direct <- expm::expm(
              x = delta_t * d %*% phi %*% d
            )
            for (j in seq_len(length.out = nrow(x = phi))) {
              for (i in seq_len(length.out = nrow(x = phi))) {
                if (!(m == i || m == j || i == j)) {
                  answer[m] <- answer[m] + direct[i, j]
                }
              }
            }
          }
          phi <- MCPhi(
            phi = phi,
            vcov_phi_vec = vcov_phi_vec,
            R = 1000L,
            seed = 42
          )$output
          posterior <- PosteriorDirectCentral(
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
          posterior <- PosteriorDirectCentral(
            phi = phi,
            delta_t = 1:5
          )
          print(x = posterior)
          summary(object = posterior)
          stats::confint(object = posterior, level = 0.95)
          plot(x = posterior)
          posterior <- PosteriorDirectCentral(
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
    }
  },
  text = "test-cTMed-posterior-direct-central",
  tol = 0.01
)
