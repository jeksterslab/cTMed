## ---- test-cTMed-delta-beta-std-diag
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "DeltaBetaStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        vcov_theta <- .FixtureVcovTheta()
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
        answer <- as.vector(
          x = total_std
        )
        delta <- DeltaBetaStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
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
        answer <- as.vector(
          x = total_std
        )
        delta <- DeltaBetaStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1:5,
          sigma_diag = TRUE
        )
        print(x = delta)
        summary(object = delta)
        stats::confint(object = delta, level = 0.95)
        plot(x = delta)
        delta <- DeltaBetaStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1,
          sigma_diag = TRUE
        )
        print(x = delta)
        summary(object = delta)
        stats::confint(object = delta, level = 0.95)
        testthat::expect_error(
          object = plot(x = delta)
        )
      }
    )
  },
  text = "test-cTMed-delta-beta-std-diag",
  tol = 0.01
)
