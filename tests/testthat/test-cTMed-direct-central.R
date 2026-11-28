## ---- test-cTMed-direct-central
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
        desc = paste(text, "DirectCentral"),
        code = {
          testthat::skip_on_cran()
          phi <- .FixturePhi()
          colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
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
          obtained <- as.numeric(
            x = DirectCentral(
              phi = phi,
              delta_t = delta_t
            )$output[1, colnames(x = phi)]
          )
          testthat::expect_equal(
            object = obtained,
            expected = answer,
            tolerance = tol
          )
        }
      )
      testthat::test_that(
        desc = paste(text, "DirectCentrals"),
        code = {
          testthat::skip_on_cran()
          phi <- .FixturePhi()
          colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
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
          obtained <- as.vector(
            x = cTMed:::.DirectCentrals(
              phi = phi,
              delta_t = delta_t
            )
          )
          testthat::expect_equal(
            object = obtained,
            expected = answer,
            tolerance = tol
          )
        }
      )
      testthat::test_that(
        desc = paste(text, "plot error"),
        code = {
          testthat::skip_on_cran()
          phi <- .FixturePhi()
          colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
          direct_central <- DirectCentral(
            phi = phi,
            delta_t = 1:5
          )
          print(x = direct_central)
          summary(object = direct_central)
          plot(x = direct_central)
          direct_central <- DirectCentral(
            phi = phi,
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
  text = "test-cTMed-direct-central",
  tol = 0.01
)
