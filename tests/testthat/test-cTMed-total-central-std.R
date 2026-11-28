## ---- test-cTMed-total-central-std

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
        desc = paste(text, "TotalCentralStd"),
        code = {
          testthat::skip_on_cran()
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
          expected <- c(
            as.vector(x = colSums(x = total_std) - diag(x = total_std)),
            delta_t
          )
          obtained <- TotalCentralStd(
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
        desc = paste(text, "TotalCentralStds"),
        code = {
          testthat::skip_on_cran()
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
          expected <- c(
            as.vector(x = colSums(x = total_std) - diag(x = total_std)),
            delta_t
          )
          obtained <- c(
            as.vector(
              x = cTMed:::.TotalCentralStds(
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
          total_central <- TotalCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1:5
          )
          print(x = total_central)
          summary(object = total_central)
          plot(x = total_central)
          total_central <- TotalCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )
          print(x = total_central)
          summary(object = total_central)
          testthat::expect_error(
            object = plot(x = total_central)
          )
        }
      )
    }
  },
  text = "test-cTMed-total-central-std",
  tol = 0.01
)
