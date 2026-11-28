## ---- test-cTMed-trajectory
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    set.seed(seed = 42)
    testthat::skip_on_cran()
    testthat::test_that(
      desc = text,
      code = {
        testthat::skip_on_cran()
        phi <- .FixturePhi()
        colnames(x = phi) <- rownames(x = phi) <- c("x", "m", "y")
        traj <- Trajectory(
          mu0 = c(3, 3, -3),
          time = 150,
          phi = phi,
          med = "m"
        )
        plot(x = traj)
        traj <- Trajectory(
          mu0 = c(3, 3, -3),
          time = 25,
          phi = phi,
          med = "m"
        )
        print(x = traj)
        summary(object = traj)
        plot(x = traj, total = FALSE)
        testthat::expect_true(
          object = TRUE
        )
      }
    )
  },
  text = "test-cTMed-trajectory"
)
