## ---- test-cTMed-boot-direct-central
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
        desc = paste(text, "BootDirectCentral"),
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
          R <- 1000
          mc <- MCPhi(
            phi = phi,
            vcov_phi_vec = vcov_phi_vec,
            R = R,
            seed = 42
          )$output
          boot <- BootDirectCentral(
            phi = mc,
            phi_hat = phi,
            delta_t = delta_t
          )
          testthat::expect_true(
            object = all(
              (
                answer - summary(object = boot)$est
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
          R <- 1000
          mc <- MCPhi(
            phi = phi,
            vcov_phi_vec = vcov_phi_vec,
            R = R,
            seed = 42
          )$output
          boot <- BootDirectCentral(
            phi = mc,
            phi_hat = phi,
            delta_t = 1:5
          )
          print(x = boot)
          summary(object = boot)
          stats::confint(object = boot)
          plot(x = boot)
          print(x = boot, type = "bc")
          summary(object = boot, type = "bc")
          stats::confint(object = boot, type = "bc")
          plot(x = boot, type = "bc")
          boot <- BootDirectCentral(
            phi = mc,
            phi_hat = phi,
            delta_t = 1
          )
          print(x = boot)
          summary(object = boot)
          stats::confint(object = boot, level = 0.95)
          print(x = boot, type = "bc")
          summary(object = boot, type = "bc")
          stats::confint(object = boot, type = "bc", level = 0.95)
          testthat::expect_error(
            object = plot(x = boot)
          )
        }
      )
    }
  },
  text = "test-cTMed-boot-direct-central",
  tol = 0.01
)
