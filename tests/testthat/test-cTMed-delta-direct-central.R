## ---- test-cTMed-delta-direct-central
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
        desc = paste(text, "DeltaDirectCentral"),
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
          delta <- DeltaDirectCentral(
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
          delta <- DeltaDirectCentral(
            phi = phi,
            vcov_phi_vec = vcov_phi_vec,
            delta_t = 1:5
          )
          print(x = delta)
          summary(object = delta)
          stats::confint(object = delta, level = 0.95)
          plot(x = delta)
          delta <- DeltaDirectCentral(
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
    }
  },
  text = "test-cTMed-delta-direct-central",
  tol = 0.01
)
