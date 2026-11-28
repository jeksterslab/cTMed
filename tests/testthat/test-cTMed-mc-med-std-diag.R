## ---- test-cTMed-mc-med-std-diag
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = text,
      code = {
        testthat::skip_on_cran()
        total <- 0.0895
        direct <- -0.3595
        indirect <- 0.4491
        answer <- c(
          total,
          direct,
          indirect
        )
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
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 2,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          sigma_diag = TRUE,
          seed = 42
        )
        testthat::expect_true(
          object = all(
            abs(
              x = answer - summary(object = mc)$est
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        total <- 0.0895
        direct <- -0.3595
        indirect <- 0.4491
        answer <- c(
          total,
          direct,
          indirect
        )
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
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1:5,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          seed = NULL,
          test_phi = FALSE,
          sigma_diag = TRUE
        )
        print(x = mc)
        summary(object = mc)
        stats::confint(object = mc, level = 0.95)
        plot(x = mc)
        mc <- MCMedStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1,
          from = "x",
          to = "y",
          med = "m",
          R = 1000,
          seed = NULL,
          test_phi = FALSE,
          sigma_diag = TRUE
        )
        print(x = mc)
        summary(object = mc)
        stats::confint(object = mc, level = 0.95)
        testthat::expect_error(
          object = plot(x = mc)
        )
      }
    )
  },
  text = "test-cTMed-mc-med-std-diag",
  tol = 0.01
)
