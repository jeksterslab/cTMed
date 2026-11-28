## ---- test-cTMed-indirect-central-std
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
        desc = paste(text, "IndirectCentralStd"),
        code = {
          testthat::skip_on_cran()
          p <- nrow(x = phi)
          delta_t <- 2
          total <- expm::expm(x = delta_t * phi)
          cov_eta <- simStateSpace::LinSDECovEta(
            phi = phi,
            sigma = sigma
          )
          total_std <- total
          for (j in seq_len(length.out = ncol(x = total))) {
            for (i in seq_len(length.out = nrow(x = total))) {
              total_std[i, j] <- sqrt(x = cov_eta[j, j]) * total[i, j] /
                sqrt(x = cov_eta[i, i])
            }
          }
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
                  expected[m] <- expected[m] + total_std[i, j] -
                    direct_std[i, j]
                }
              }
            }
          }
          expected <- c(
            expected,
            delta_t
          )
          obtained <- IndirectCentralStd(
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
        desc = paste(text, "IndirectCentralStds"),
        code = {
          testthat::skip_on_cran()
          p <- nrow(x = phi)
          delta_t <- 2
          total <- expm::expm(x = delta_t * phi)
          cov_eta <- simStateSpace::LinSDECovEta(
            phi = phi,
            sigma = sigma
          )
          total_std <- total
          for (j in seq_len(length.out = ncol(x = total))) {
            for (i in seq_len(length.out = nrow(x = total))) {
              total_std[i, j] <- sqrt(x = cov_eta[j, j]) * total[i, j] /
                sqrt(x = cov_eta[i, i])
            }
          }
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
                  expected[m] <- expected[m] + total_std[i, j] -
                    direct_std[i, j]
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
              x = cTMed:::.IndirectCentralStds(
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
          indirect_central <- IndirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1:5
          )
          print(x = indirect_central)
          summary(object = indirect_central)
          plot(x = indirect_central)
          indirect_central <- IndirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )
          print(x = indirect_central)
          summary(object = indirect_central)
          testthat::expect_error(
            object = plot(x = indirect_central)
          )
        }
      )
    }
  },
  text = "test-cTMed-indirect-central-std",
  tol = 0.01
)
