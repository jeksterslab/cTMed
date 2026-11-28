# Bootstrap Sampling Distribution of Standardized Total, Direct, and Indirect Effects of X on Y Through M Over a Specific Time Interval or a Range of Time Intervals

This function generates a bootstrap method sampling distribution of the
standardized total, direct and indirect effects of the independent
variable \\(X\\) on the dependent variable \\(Y\\) through mediator
variables \\(\boldsymbol{m}\\) over a specific time interval \\(\Delta
t\\) or a range of time intervals using the first-order stochastic
differential equation model drift matrix \\(\boldsymbol{\Phi}\\) and
process noise covariance matrix \\(\boldsymbol{\Sigma}\\).

## Usage

``` r
BootMedStd(
  phi,
  sigma,
  phi_hat,
  sigma_hat,
  delta_t,
  from,
  to,
  med,
  ncores = NULL,
  tol = 0.001
)
```

## Arguments

- phi:

  List of numeric matrices. Each element of the list is a bootstrap
  estimate of the drift matrix (\\(\boldsymbol{\Phi}\\)).

- sigma:

  List of numeric matrices. Each element of the list is a bootstrap
  estimate of the process noise covariance matrix
  (\\(\boldsymbol{\Sigma}\\)).

- phi_hat:

  Numeric matrix. The estimated drift matrix
  (\\(\hat{\boldsymbol{\Phi}}\\)) from the original data set. `phi_hat`
  should have row and column names pertaining to the variables in the
  system.

- sigma_hat:

  Numeric matrix. The estimated process noise covariance matrix
  (\\(\hat{\boldsymbol{\Sigma}}\\)) from the original data set.

- delta_t:

  Numeric. Time interval (\\(\Delta t\\)).

- from:

  Character string. Name of the independent variable \\(X\\) in `phi`.

- to:

  Character string. Name of the dependent variable \\(Y\\) in `phi`.

- med:

  Character vector. Name/s of the mediator variable/s in `phi`.

- ncores:

  Positive integer. Number of cores to use. If `ncores = NULL`, use a
  single core. Consider using multiple cores when number of replications
  `R` is a large value. With more than one core, limit the BLAS library
  to one thread (for example, set the environment variable
  `OPENBLAS_NUM_THREADS=1` before starting R); otherwise the workers can
  oversubscribe the cores.

- tol:

  Numeric. Smallest possible time interval to allow.

## Value

Returns an object of class `ctmedboot` which is a list with the
following elements:

- call:

  Function call.

- args:

  Function arguments.

- fun:

  Function used ("BootMedStd").

- output:

  A list of length `length(delta_t)`.

Each element in the `output` list has the following elements:

- est:

  A vector of standardized total, direct, and indirect effects.

- thetahatstar:

  A matrix of bootstrap standardized total, direct, and indirect
  effects.

## Details

See
[`TotalStd()`](https://jeksterslab.github.io/cTMed/reference/TotalStd.md),
[`DirectStd()`](https://jeksterslab.github.io/cTMed/reference/DirectStd.md),
and
[`IndirectStd()`](https://jeksterslab.github.io/cTMed/reference/IndirectStd.md)
for more details.

## References

Bollen, K. A. (1987). Total, direct, and indirect effects in structural
equation models. Sociological Methodology, 17, 37.
[doi:10.2307/271028](https://doi.org/10.2307/271028)

Deboeck, P. R., & Preacher, K. J. (2015). No need to be discrete: A
method for continuous time mediation analysis. Structural Equation
Modeling: A Multidisciplinary Journal, 23 (1), 61-75.
[doi:10.1080/10705511.2014.973960](https://doi.org/10.1080/10705511.2014.973960)

Pesigan, I. J. A., Russell, M. A., & Chow, S.-M. (2025). Inferences and
effect sizes for direct, indirect, and total effects in continuous-time
mediation models. Psychological Methods.
[doi:10.1037/met0000779](https://doi.org/10.1037/met0000779)

Ryan, O., & Hamaker, E. L. (2021). Time to intervene: A continuous-time
approach to network analysis and centrality. Psychometrika, 87 (1),
214-252.
[doi:10.1007/s11336-021-09767-0](https://doi.org/10.1007/s11336-021-09767-0)

## See also

Other Continuous-Time Mediation Functions:
[`BootBeta()`](https://jeksterslab.github.io/cTMed/reference/BootBeta.md),
[`BootBetaStd()`](https://jeksterslab.github.io/cTMed/reference/BootBetaStd.md),
[`BootDirectCentral()`](https://jeksterslab.github.io/cTMed/reference/BootDirectCentral.md),
[`BootDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/BootDirectCentralStd.md),
[`BootIndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/BootIndirectCentral.md),
[`BootIndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/BootIndirectCentralStd.md),
[`BootMed()`](https://jeksterslab.github.io/cTMed/reference/BootMed.md),
[`BootTotalCentral()`](https://jeksterslab.github.io/cTMed/reference/BootTotalCentral.md),
[`BootTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/BootTotalCentralStd.md),
[`DeltaBeta()`](https://jeksterslab.github.io/cTMed/reference/DeltaBeta.md),
[`DeltaBetaStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaBetaStd.md),
[`DeltaDirectCentral()`](https://jeksterslab.github.io/cTMed/reference/DeltaDirectCentral.md),
[`DeltaDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaDirectCentralStd.md),
[`DeltaIndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/DeltaIndirectCentral.md),
[`DeltaMed()`](https://jeksterslab.github.io/cTMed/reference/DeltaMed.md),
[`DeltaMedStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaMedStd.md),
[`DeltaTotalCentral()`](https://jeksterslab.github.io/cTMed/reference/DeltaTotalCentral.md),
[`DeltaTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaTotalCentralStd.md),
[`Direct()`](https://jeksterslab.github.io/cTMed/reference/Direct.md),
[`DirectCentral()`](https://jeksterslab.github.io/cTMed/reference/DirectCentral.md),
[`DirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DirectCentralStd.md),
[`DirectStd()`](https://jeksterslab.github.io/cTMed/reference/DirectStd.md),
[`Indirect()`](https://jeksterslab.github.io/cTMed/reference/Indirect.md),
[`IndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/IndirectCentral.md),
[`IndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/IndirectCentralStd.md),
[`IndirectStd()`](https://jeksterslab.github.io/cTMed/reference/IndirectStd.md),
[`MCBeta()`](https://jeksterslab.github.io/cTMed/reference/MCBeta.md),
[`MCBetaStd()`](https://jeksterslab.github.io/cTMed/reference/MCBetaStd.md),
[`MCDirectCentral()`](https://jeksterslab.github.io/cTMed/reference/MCDirectCentral.md),
[`MCDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCDirectCentralStd.md),
[`MCIndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/MCIndirectCentral.md),
[`MCIndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCIndirectCentralStd.md),
[`MCMed()`](https://jeksterslab.github.io/cTMed/reference/MCMed.md),
[`MCMedStd()`](https://jeksterslab.github.io/cTMed/reference/MCMedStd.md),
[`MCPhi()`](https://jeksterslab.github.io/cTMed/reference/MCPhi.md),
[`MCPhiSigma()`](https://jeksterslab.github.io/cTMed/reference/MCPhiSigma.md),
[`MCTotalCentral()`](https://jeksterslab.github.io/cTMed/reference/MCTotalCentral.md),
[`MCTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCTotalCentralStd.md),
[`Med()`](https://jeksterslab.github.io/cTMed/reference/Med.md),
[`MedStd()`](https://jeksterslab.github.io/cTMed/reference/MedStd.md),
[`PosteriorBeta()`](https://jeksterslab.github.io/cTMed/reference/PosteriorBeta.md),
[`PosteriorBetaStd()`](https://jeksterslab.github.io/cTMed/reference/PosteriorBetaStd.md),
[`PosteriorDirectCentral()`](https://jeksterslab.github.io/cTMed/reference/PosteriorDirectCentral.md),
[`PosteriorDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/PosteriorDirectCentralStd.md),
[`PosteriorIndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/PosteriorIndirectCentral.md),
[`PosteriorIndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/PosteriorIndirectCentralStd.md),
[`PosteriorMed()`](https://jeksterslab.github.io/cTMed/reference/PosteriorMed.md),
[`PosteriorMedStd()`](https://jeksterslab.github.io/cTMed/reference/PosteriorMedStd.md),
[`PosteriorTotalCentral()`](https://jeksterslab.github.io/cTMed/reference/PosteriorTotalCentral.md),
[`PosteriorTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/PosteriorTotalCentralStd.md),
[`Total()`](https://jeksterslab.github.io/cTMed/reference/Total.md),
[`TotalCentral()`](https://jeksterslab.github.io/cTMed/reference/TotalCentral.md),
[`TotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/TotalCentralStd.md),
[`TotalStd()`](https://jeksterslab.github.io/cTMed/reference/TotalStd.md),
[`Trajectory()`](https://jeksterslab.github.io/cTMed/reference/Trajectory.md)

## Author

Ivan Jacob Agaloos Pesigan

## Examples

``` r
if (FALSE) { # \dontrun{
library(bootStateSpace)
# prepare parameters
## number of individuals
n <- 50
## time points
time <- 100
delta_t <- 0.10
## dynamic structure
p <- 3
mu0 <- rep(x = 0, times = p)
sigma0 <- matrix(
  data = c(
    1.0,
    0.2,
    0.2,
    0.2,
    1.0,
    0.2,
    0.2,
    0.2,
    1.0
  ),
  nrow = p
)
sigma0_l <- t(chol(sigma0))
mu <- rep(x = 0, times = p)
phi <- matrix(
  data = c(
    -0.357,
    0.771,
    -0.450,
    0.0,
    -0.511,
    0.729,
    0,
    0,
    -0.693
  ),
  nrow = p
)
sigma <- matrix(
  data = c(
    0.24455556,
    0.02201587,
    -0.05004762,
    0.02201587,
    0.07067800,
    0.01539456,
    -0.05004762,
    0.01539456,
    0.07553061
  ),
  nrow = p
)
sigma_l <- t(chol(sigma))
## measurement model
k <- 3
nu <- rep(x = 0, times = k)
lambda <- diag(k)
theta <- 0.2 * diag(k)
theta_l <- t(chol(theta))

boot <- PBSSMOUFixed(
  R = 10L, # use at least 1000 in actual research
  path = getwd(),
  prefix = "ou",
  n = n,
  time = time,
  delta_t = delta_t,
  mu0 = mu0,
  sigma0_l = sigma0_l,
  mu = mu,
  phi = phi,
  sigma_l = sigma_l,
  nu = nu,
  lambda = lambda,
  theta_l = theta_l,
  ncores = NULL, # consider using multiple cores
  seed = 42
)
phi_hat <- phi
colnames(phi_hat) <- rownames(phi_hat) <- c("x", "m", "y")
sigma_hat <- sigma
phi <- extract(object = boot, what = "phi")
sigma <- extract(object = boot, what = "sigma")

# Specific time interval ----------------------------------------------------
BootMedStd(
  phi = phi,
  sigma = sigma,
  phi_hat = phi_hat,
  sigma_hat = sigma_hat,
  delta_t = 1,
  from = "x",
  to = "y",
  med = "m"
)

# Range of time intervals ---------------------------------------------------
boot <- BootMedStd(
  phi = phi,
  sigma = sigma,
  phi_hat = phi_hat,
  sigma_hat = sigma_hat,
  delta_t = 1:5,
  from = "x",
  to = "y",
  med = "m"
)
plot(boot)
plot(boot, type = "bc") # bias-corrected

# Methods -------------------------------------------------------------------
# BootMedStd has a number of methods including
# print, summary, confint, and plot
print(boot)
summary(boot)
confint(boot, level = 0.95)
print(boot, type = "bc") # bias-corrected
summary(boot, type = "bc")
confint(boot, level = 0.95, type = "bc")
} # }
```
