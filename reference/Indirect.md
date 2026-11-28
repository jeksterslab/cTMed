# Indirect Effect of X on Y Through M Over a Specific Time Interval

This function computes the indirect effect of the independent variable
\\(X\\) on the dependent variable \\(Y\\) through mediator variables
\\(\boldsymbol{m}\\) over a specific time interval \\(\Delta t\\) using
the first-order stochastic differential equation model's drift matrix
\\(\boldsymbol{\Phi}\\).

## Usage

``` r
Indirect(phi, delta_t, from, to, med)
```

## Arguments

- phi:

  Numeric matrix. The drift matrix (\\(\boldsymbol{\Phi}\\)). `phi`
  should have row and column names pertaining to the variables in the
  system.

- delta_t:

  Numeric. Time interval (\\(\Delta t\\)).

- from:

  Character string. Name of the independent variable \\(X\\) in `phi`.

- to:

  Character string. Name of the dependent variable \\(Y\\) in `phi`.

- med:

  Character vector. Name/s of the mediator variable/s in `phi`.

## Value

Returns an object of class `ctmedeffect` which is a list with the
following elements:

- call:

  Function call.

- args:

  Function arguments.

- fun:

  Function used ("Indirect").

- output:

  The indirect effect.

## Details

The indirect effect of the independent variable \\(X\\) on the dependent
variable \\(Y\\) relative to some mediator variables
\\(\boldsymbol{m}\\) over a specific time interval \\(\Delta t\\) is
given by \$\$ \operatorname{Indirect}\_{{\Delta t}\_{i, j}} = \exp
\left( \Delta t \boldsymbol{\Phi} \right)\_{i, j} - \exp \left( \Delta t
\boldsymbol{D}\_{\boldsymbol{m}} \boldsymbol{\Phi}
\boldsymbol{D}\_{\boldsymbol{m}} \right)\_{i, j} \$\$ where
\\(\boldsymbol{\Phi}\\) denotes the drift matrix,
\\(\boldsymbol{D}\_{\boldsymbol{m}}\\) a matrix where the off diagonal
elements are zeros and the diagonal elements are zero for the
index/indices of mediator variables \\(\boldsymbol{m}\\) and one
otherwise, \\(i\\) the row index of \\(Y\\) in \\(\boldsymbol{\Phi}\\),
\\(j\\) the column index of \\(X\\) in \\(\boldsymbol{\Phi}\\), and
\\(\Delta t\\) the time interval.

### Linear Stochastic Differential Equation Model

The measurement model is given by \$\$ \boldsymbol{y}\_{i, t} =
\boldsymbol{\nu} + \boldsymbol{\Lambda} \boldsymbol{\eta}\_{i, t} +
\boldsymbol{\varepsilon}\_{i, t}, \quad \operatorname{with} \quad
\boldsymbol{\varepsilon}\_{i, t} \sim \mathcal{N} \left( \boldsymbol{0},
\boldsymbol{\Theta} \right) \$\$ where \\(\boldsymbol{y}\_{i, t}\\),
\\(\boldsymbol{\eta}\_{i, t}\\), and \\(\boldsymbol{\varepsilon}\_{i,
t}\\) are random variables and \\(\boldsymbol{\nu}\\),
\\(\boldsymbol{\Lambda}\\), and \\(\boldsymbol{\Theta}\\) are model
parameters. \\(\boldsymbol{y}\_{i, t}\\) represents a vector of observed
random variables, \\(\boldsymbol{\eta}\_{i, t}\\) a vector of latent
random variables, and \\(\boldsymbol{\varepsilon}\_{i, t}\\) a vector of
random measurement errors, at time \\(t\\) and individual \\(i\\).
\\(\boldsymbol{\nu}\\) denotes a vector of intercepts,
\\(\boldsymbol{\Lambda}\\) a matrix of factor loadings, and
\\(\boldsymbol{\Theta}\\) the covariance matrix of
\\(\boldsymbol{\varepsilon}\\).

An alternative representation of the measurement error is given by \$\$
\boldsymbol{\varepsilon}\_{i, t} = \boldsymbol{\Theta}^{\frac{1}{2}}
\boldsymbol{z}\_{i, t}, \quad \operatorname{with} \quad
\boldsymbol{z}\_{i, t} \sim \mathcal{N} \left( \boldsymbol{0},
\boldsymbol{I} \right) \$\$ where \\(\boldsymbol{z}\_{i, t}\\) is a
vector of independent standard normal random variables and \\( \left(
\boldsymbol{\Theta}^{\frac{1}{2}} \right) \left(
\boldsymbol{\Theta}^{\frac{1}{2}} \right)^{\prime} = \boldsymbol{\Theta}
. \\)

The dynamic structure is given by \$\$ \mathrm{d} \boldsymbol{\eta}\_{i,
t} = \left( \boldsymbol{\iota} + \boldsymbol{\Phi}
\boldsymbol{\eta}\_{i, t} \right) \mathrm{d}t +
\boldsymbol{\Sigma}^{\frac{1}{2}} \mathrm{d} \boldsymbol{W}\_{i, t} \$\$
where \\(\boldsymbol{\iota}\\) is a term which is unobserved and
constant over time, \\(\boldsymbol{\Phi}\\) is the drift matrix which
represents the rate of change of the solution in the absence of any
random fluctuations, \\(\boldsymbol{\Sigma}\\) is the matrix of
volatility or randomness in the process, and
\\(\mathrm{d}\boldsymbol{W}\\) is a Wiener process or Brownian motion,
which represents random fluctuations.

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
[`BootMedStd()`](https://jeksterslab.github.io/cTMed/reference/BootMedStd.md),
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
phi <- matrix(
  data = c(
    -0.357, 0.771, -0.450,
    0.0, -0.511, 0.729,
    0, 0, -0.693
  ),
  nrow = 3
)
colnames(phi) <- rownames(phi) <- c("x", "m", "y")
delta_t <- 1
Indirect(
  phi = phi,
  delta_t = delta_t,
  from = "x",
  to = "y",
  med = "m"
)
#> [1] 0.1674
phi <- matrix(
  data = c(
    -6, 5.5, 0, 0,
    1.25, -2.5, 5.9, -7.3,
    0, 0, -6, 2.5,
    5, 0, 0, -6
  ),
  nrow = 4
)
colnames(phi) <- rownames(phi) <- paste0("y", 1:4)
Indirect(
  phi = phi,
  delta_t = delta_t,
  from = "y2",
  to = "y4",
  med = c("y1", "y3")
)
#> [1] 0.2427
```
