## ---- test-cTMed-mc-indirect-central-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "MCIndirectCentralStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

        q <- length(x = cTMed:::.Vec(phi)) + length(x = cTMed:::.Vech(sigma))
        vcov_theta <- diag(x = 1.0e-8, nrow = q)
        delta_t <- 1:2
        output <- MCIndirectCentralStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = delta_t,
          R = 10L,
          test_phi = FALSE,
          seed = 42
        )
        testthat::expect_s3_class(object = output, class = "ctmedmc")
        testthat::expect_true(object = output$args$standardized)
        testthat::expect_equal(
          object = as.numeric(x = output$output[[1]]$est),
          expected = as.numeric(x = IndirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )$output[1, ]),
          tolerance = tol
        )
        testthat::expect_equal(
          object = dim(x = output$output[[1]]$thetahatstar),
          expected = c(10L, 4L)
        )
        testthat::expect_equal(
          object = colnames(x = output$output[[1]]$thetahatstar),
          expected = c("x", "m", "y", "interval")
        )
        print(x = output)
        summary(object = output)
        stats::confint(object = output)
        plot(x = output)
      }
    )
  },
  text = "test-cTMed-mc-indirect-central-std",
  tol = 0.01
)
