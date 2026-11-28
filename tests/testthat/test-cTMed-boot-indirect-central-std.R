## ---- test-cTMed-boot-indirect-central-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "BootIndirectCentralStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

        phi_boot <- lapply(
          X = seq_len(length.out = 10),
          FUN = function(j) {
            out <- phi
            out[1, 1] <- out[1, 1] - (j - 5) * 0.0001
            out[2, 2] <- out[2, 2] - (j - 5) * 0.0001
            out
          }
        )
        sigma_boot <- lapply(
          X = seq_len(length.out = 10),
          FUN = function(j) {
            out <- sigma
            diag(x = out) <- diag(x = out) + j * 0.0001
            out
          }
        )
        delta_t <- 1:2
        output <- BootIndirectCentralStd(
          phi = phi_boot,
          sigma = sigma_boot,
          phi_hat = phi,
          sigma_hat = sigma,
          delta_t = delta_t
        )
        testthat::expect_s3_class(object = output, class = "ctmedboot")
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
  text = "test-cTMed-boot-indirect-central-std",
  tol = 0.01
)
