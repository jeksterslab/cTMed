## ---- test-cTMed-indirect-central
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "IndirectCentral"),
      code = {
        testthat::skip_on_cran()
        delta_t <- 2
        answer <- c(
          0.0000000,
          0.4008043,
          0.0000000,
          delta_t
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        testthat::expect_true(
          object = all(
            (
              answer - IndirectCentral(
                phi = phi,
                delta_t = delta_t
              )$output
            ) <= tol
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "IndirectCentrals"),
      code = {
        testthat::skip_on_cran()
        delta_t <- 2
        answer <- c(
          0.0000000,
          0.4008043,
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
                  x = cTMed:::.IndirectCentrals(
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
          0.0000000,
          0.4008043,
          0.0000000,
          delta_t
        )
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        indirect_central <- IndirectCentral(
          phi = phi,
          delta_t = 1:5
        )
        print(x = indirect_central)
        summary(object = indirect_central)
        plot(x = indirect_central)
        indirect_central <- IndirectCentral(
          phi = phi,
          delta_t = 1
        )
        print(x = indirect_central)
        summary(object = indirect_central)
        testthat::expect_error(
          object = plot(x = indirect_central)
        )
      }
    )
  },
  text = "test-cTMed-indirect-central",
  tol = 0.01
)
