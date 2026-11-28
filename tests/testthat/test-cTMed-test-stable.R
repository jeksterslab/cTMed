## ---- test-cTMed-stable
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 tol) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "TestStable"),
      code = {
        testthat::skip_on_cran()
        answer <- 0.0799008
        phi <- .FixturePhi()
        testthat::expect_true(
          object = cTMed:::.TestStable(phi)
        )
      }
    )
  },
  text = "test-cTMed-stable",
  tol = 0.01
)
