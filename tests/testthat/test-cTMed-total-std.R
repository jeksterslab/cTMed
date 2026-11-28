## ---- test-cTMed-total-std
# nolint start: cyclocomp_linter. Reason: many checks in one test.
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "TotalStd"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0854
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        testthat::expect_true(
          object = (
            answer - TotalStd(
              phi = phi,
              sigma = sigma,
              delta_t = delta_t
            )$output[3, 1]
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "TotalStdVec"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0854
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        testthat::expect_true(
          object = all(
            (
              as.vector(
                x = total_std
              ) - as.vector(
                x = cTMed:::.TotalStdVec(
                  v = c(cTMed:::.Vec(phi), cTMed:::.Vech(sigma)),
                  delta_t = delta_t
                )
              )
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "TotalStdDeltaT"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0854
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        testthat::expect_true(
          object = all(
            (
              as.vector(
                x = total_std
              ) - as.vector(
                x = cTMed:::.TotalStdDeltaT(
                  phi = phi,
                  sigma = sigma,
                  delta_t = delta_t
                )
              )[seq_len(length.out = 3 * 3)]
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "MedStd"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0854
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        delta_t <- 2
        total <- expm::expm(x = delta_t * phi)
        total_cov <- simStateSpace::LinSDECovEta(
          phi = phi,
          sigma = sigma
        )
        total_std <- matrix(
          data = 0.0,
          nrow = 3,
          ncol = 3
        )
        for (j in 1:3) {
          for (i in 1:3) {
            total_std[i, j] <- (
              sqrt(x = total_cov[j, j]) * total[i, j]
            ) * (1 / sqrt(x = total_cov[i, i]))
          }
        }
        testthat::expect_true(
          object = (
            answer - MedStd(
              phi = phi,
              sigma = sigma,
              delta_t = delta_t,
              from = "x",
              to = "y",
              med = "m"
            )$output[, "total"]
          ) <= tol
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0854
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        med <- MedStd(
          phi = phi,
          sigma = sigma,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = med)
        summary(object = med)
        plot(x = med)
        plot(x = med, col = 1:3)
        med <- MedStd(
          phi = phi,
          sigma = sigma,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m"
        )
        print(x = med)
        summary(object = med)
        testthat::expect_error(
          object = plot(x = med)
        )
        total <- TotalStd(
          phi = phi,
          sigma = sigma,
          delta_t = 2
        )
        print(x = total)
      }
    )
  },
  text = "test-cTMed-total-std",
  tol = 0.01
)
# nolint end
