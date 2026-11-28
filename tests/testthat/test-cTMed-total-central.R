## ---- test-cTMed-total-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "TotalCentral"),
      code = {
        testthat::skip_on_cran()
        delta_t <- 2
        answer <- c(
          0.7297791,
          0.4398068,
          0.0000000,
          delta_t
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        testthat::expect_true(
          object = all(
            (
              answer - TotalCentral(
                phi = phi,
                delta_t = delta_t
              )$output
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "TotalCentrals"),
      code = {
        testthat::skip_on_cran()
        delta_t <- 2
        answer <- c(
          0.7297791,
          0.4398068,
          0.0000000,
          delta_t
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        testthat::expect_true(
          object = all(
            (
              answer - c(
                as.vector(
                  x = cTMed:::.TotalCentrals(
                    phi = phi,
                    delta_t = delta_t
                  )
                ),
                delta_t
              )
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "plot error"),
      code = {
        testthat::skip_on_cran()
        delta_t <- 2
        answer <- c(
          0.7297791,
          0.4398068,
          0.0000000,
          delta_t
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        total_central <- TotalCentral(
          phi = phi,
          delta_t = 1:5
        )
        print(x = total_central)
        summary(object = total_central)
        plot(x = total_central)
        total_central <- TotalCentral(
          phi = phi,
          delta_t = 1
        )
        print(x = total_central)
        summary(object = total_central)
        testthat::expect_error(
          object = plot(x = total_central)
        )
      }
    )
  },
  text = "test-cTMed-total-central",
  tol = 0.01
)
