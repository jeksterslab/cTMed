## ---- test-cTMed-delta-indirect-central-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "DeltaIndirectCentralStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

        q <- length(x = cTMed:::.Vec(phi)) + length(x = cTMed:::.Vech(sigma))
        vcov_theta <- diag(x = 1.0e-6, nrow = q)
        delta_t <- 1:2
        output <- DeltaIndirectCentralStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = delta_t
        )
        testthat::expect_s3_class(object = output, class = "ctmeddelta")
        testthat::expect_true(object = output$args$standardized)
        testthat::expect_equal(
          object = as.numeric(x = output$output[[1]]$est),
          expected = as.numeric(x = IndirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )$output[1, c("x", "m", "y")]),
          tolerance = tol
        )
        testthat::expect_equal(
          object = dim(x = output$output[[1]]$jacobian),
          expected = c(3L, q)
        )
        testthat::expect_equal(
          object = dim(x = output$output[[1]]$vcov),
          expected = c(3L, 3L)
        )
        print(x = output)
        summary(object = output)
        stats::confint(object = output)
        plot(x = output)
      }
    )
    testthat::test_that(
      desc = paste(text, "DeltaIndirectCentralStd diagonal sigma"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

        sigma <- diag(x = diag(x = sigma))
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")
        q <- length(x = cTMed:::.Vec(phi)) + length(x = diag(x = sigma))
        vcov_theta <- diag(x = 1.0e-6, nrow = q)
        output <- DeltaIndirectCentralStd(
          phi = phi,
          sigma = sigma,
          vcov_theta = vcov_theta,
          delta_t = 1,
          sigma_diag = TRUE
        )
        testthat::expect_s3_class(object = output, class = "ctmeddelta")
        testthat::expect_equal(
          object = as.numeric(x = output$output[[1]]$est),
          expected = as.numeric(x = IndirectCentralStd(
            phi = phi,
            sigma = sigma,
            delta_t = 1
          )$output[1, c("x", "m", "y")]),
          tolerance = tol
        )
        testthat::expect_equal(
          object = dim(x = output$output[[1]]$jacobian),
          expected = c(3L, q)
        )
      }
    )
  },
  text = "test-cTMed-delta-indirect-central-std",
  tol = 0.01
)
