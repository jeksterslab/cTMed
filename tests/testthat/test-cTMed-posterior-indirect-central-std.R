## ---- test-cTMed-posterior-indirect-central-std
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "PosteriorIndirectCentralStd"),
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        sigma <- .FixtureSigma()
        colnames(x = sigma) <- rownames(x = sigma) <- c("x", "m", "y")

        phi_post <- lapply(
          X = seq_len(length.out = 10),
          FUN = function(j) {
            out <- phi
            out[1, 1] <- out[1, 1] - (j - 5) * 0.0001
            out[2, 2] <- out[2, 2] - (j - 5) * 0.0001
            out
          }
        )
        sigma_post <- lapply(
          X = seq_len(length.out = 10),
          FUN = function(j) {
            out <- sigma
            diag(x = out) <- diag(x = out) + j * 0.0001
            out
          }
        )
        output <- PosteriorIndirectCentralStd(
          phi = phi_post,
          sigma = sigma_post,
          delta_t = 1:2
        )
        testthat::expect_s3_class(object = output, class = "ctmedmc")
        testthat::expect_true(object = output$args$standardized)
        testthat::expect_equal(
          object = output$output[[1]]$est,
          expected = colMeans(x = output$output[[1]]$thetahatstar),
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
  text = "test-cTMed-posterior-indirect-central-std",
  tol = 0.01
)
