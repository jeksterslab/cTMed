## ---- test-cTMed-direct-central-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    if (
      requireNamespace(package = "expm") &&
        requireNamespace(package = "simStateSpace")
    ) {
      phi <- .FixturePhi()
      colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")

      sigma <- .FixtureSigma()
      colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

      testthat::test_that(
        desc = paste(text, "DirectCentralStd"),
        code = {
          testthat::skip_on_cran()
          p <- nrow(x = phi)
          delta_t <- 2
          cov_eta <- simStateSpace::LinSDECovEta(
            phi = phi,
            sigma = sigma
          )
          expected <- rep(
            x = 0.0,
            times = p
          )
          for (m in seq_len(length.out = p)) {
            d <- diag(x = p)
            d[m, m] <- 0
            direct <- expm::expm(
              x = delta_t * d %*% phi %*% d
            )
            direct_std <- direct
            for (j in seq_len(length.out = ncol(x = direct))) {
              for (i in seq_len(length.out = nrow(x = direct))) {
                direct_std[i, j] <- sqrt(x = cov_eta[j, j]) * direct[i, j] /
                  sqrt(x = cov_eta[i, i])
              }
            }
            for (j in seq_len(length.out = p)) {
              for (i in seq_len(length.out = p)) {
                if (!(m == i || m == j || i == j)) {
                  expected[m] <- expected[m] + direct_std[i, j]
                }
              }
            }
          }
          expected <- c(
            expected,
            delta_t
          )
          obtained <- DirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = delta_t
          )$output
          testthat::expect_true(
            object = all(abs(x = expected - obtained) <= tol)
          )
        }
      )
      testthat::test_that(
        desc = paste(text, "DirectCentralStds"),
        code = {
          testthat::skip_on_cran()
          p <- nrow(x = phi)
          delta_t <- 2
          cov_eta <- simStateSpace::LinSDECovEta(
            phi = phi,
            sigma = sigma
          )
          expected <- rep(
            x = 0.0,
            times = p
          )
          for (m in seq_len(length.out = p)) {
            d <- diag(x = p)
            d[m, m] <- 0
            direct <- expm::expm(
              x = delta_t * d %*% phi %*% d
            )
            direct_std <- direct
            for (j in seq_len(length.out = ncol(x = direct))) {
              for (i in seq_len(length.out = nrow(x = direct))) {
                direct_std[i, j] <- sqrt(x = cov_eta[j, j]) * direct[i, j] /
                  sqrt(x = cov_eta[i, i])
              }
            }
            for (j in seq_len(length.out = p)) {
              for (i in seq_len(length.out = p)) {
                if (!(m == i || m == j || i == j)) {
                  expected[m] <- expected[m] + direct_std[i, j]
                }
              }
            }
          }
          expected <- c(
            expected,
            delta_t
          )
          obtained <- c(
            as.vector(
              x = cTMed:::.DirectCentralStds(
                phi = phi,
                sigma = sigma,
                delta_t = delta_t
              )
            ),
            delta_t
          )
          testthat::expect_true(
            object = all(abs(x = expected - obtained) <= tol)
          )
        }
      )
      testthat::test_that(
        desc = paste(text, "plot error"),
        code = {
          testthat::skip_on_cran()
          direct_central <- DirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1:5
          )
          print(x = direct_central)
          summary(object = direct_central)
          plot(x = direct_central)
          direct_central <- DirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )
          print(x = direct_central)
          summary(object = direct_central)
          testthat::expect_error(
            object = plot(x = direct_central)
          )
        }
      )
    }
  },
  text = "test-cTMed-direct-central-std",
  tol = 0.01
)
