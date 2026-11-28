# Changelog

## cTMed 1.0.11

### Patch

- Internal refactor of the Monte Carlo, bootstrap, and posterior
  sampling code: one parallel engine and one pass over the draws for all
  time intervals, in C++. The sampling functions are faster, most of all
  with `ncores > 1`. The exported functions, their arguments, and their
  output are unchanged.
- Results with `ncores = NULL` (serial) are identical to 1.0.10 for a
  given seed.
- With `ncores > 1`, the Monte Carlo draws now use L’Ecuyer-CMRG
  streams, one per worker, so a given seed (`seed`, or
  [`set.seed()`](https://rdrr.io/r/base/Random.html) before the call)
  with the same `ncores` gives the same results. In 1.0.10 these results
  changed from run to run on Linux and macOS. They differ from 1.0.10
  for a given seed. The user’s random number generator kind is restored
  after the call.
- Shared internals for the `print`, `summary`, `confint`, and `plot`
  methods of `ctmeddelta`, `ctmedmc`, and `ctmedboot` objects.
- The `print` and `summary` output of
  [`MCBeta()`](https://jeksterslab.github.io/cTMed/reference/MCBeta.md),
  [`MCBetaStd()`](https://jeksterslab.github.io/cTMed/reference/MCBetaStd.md),
  [`BootBeta()`](https://jeksterslab.github.io/cTMed/reference/BootBeta.md),
  and
  [`BootBetaStd()`](https://jeksterslab.github.io/cTMed/reference/BootBetaStd.md)
  objects now names the elements of the matrix of lagged coefficients,
  as for
  [`DeltaBeta()`](https://jeksterslab.github.io/cTMed/reference/DeltaBeta.md).
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) of
  `ctmedboot` centrality objects now uses `type` (`"pc"` or `"bc"`).
- The `ncores` documentation notes that the BLAS library should use one
  thread when `ncores > 1`, to avoid oversubscribing the cores.
- The bootstrap percentile and bias-corrected confidence intervals use
  the quantiles of the internal helpers of nBootstrap 0.1.0, computed in
  C++ with the arithmetic of
  [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html) (type 7).

## cTMed 1.0.10

CRAN release: 2026-07-21

### Patch

- Added standardized centrality measures.
- Allow diagonal `sigma` in
  - [`DeltaBetaStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaBetaStd.md),
  - [`DeltaMedStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaMedStd.md),
  - [`DeltaTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaTotalCentralStd.md),
  - [`DeltaDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaDirectCentralStd.md),
  - [`DeltaIndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/DeltaIndirectCentralStd.md),
  - [`MCBetaStd()`](https://jeksterslab.github.io/cTMed/reference/MCBetaStd.md),
  - [`MCMedStd()`](https://jeksterslab.github.io/cTMed/reference/MCMedStd.md),
  - [`MCTotalCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCTotalCentralStd.md),
  - [`MCDirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCDirectCentralStd.md),
    and
  - [`MCIndirectCentralStd()`](https://jeksterslab.github.io/cTMed/reference/MCIndirectCentralStd.md).

## cTMed 1.0.9

CRAN release: 2026-02-05

### Patch

- Minor edits to methods.

## cTMed 1.0.8

CRAN release: 2025-10-13

### Patch

- Added citation to Pesigan, I. J. A., Russell, M. A., & Chow, S.-M.
  (2025). Inferences and effect sizes for direct, indirect, and total
  effects in continuous-time mediation models. *Psychological Methods*.
  <https://doi.org/10.1037/met0000779>.

## cTMed 1.0.7

CRAN release: 2025-10-02

### Patch

- Armadillo 15.0.x transition at CRAN.

## cTMed 1.0.6

CRAN release: 2025-02-21

### Patch

- Revised the standardization method using the steady-state covariance
  matrix.

## cTMed 1.0.5

CRAN release: 2025-01-23

### Patch

- Added the
  [`MCPhiSigma()`](https://jeksterslab.github.io/cTMed/reference/MCPhiSigma.md)
  function.
- Added the
  [`BootIndirectCentral()`](https://jeksterslab.github.io/cTMed/reference/BootIndirectCentral.md)
  and
  [`BootTotalCentral()`](https://jeksterslab.github.io/cTMed/reference/BootTotalCentral.md)
  functions.

## cTMed 1.0.4

CRAN release: 2025-01-08

### Patch

- Added the
  [`BootMed()`](https://jeksterslab.github.io/cTMed/reference/BootMed.md),
  [`BootMedStd()`](https://jeksterslab.github.io/cTMed/reference/BootMedStd.md),
  [`BootBeta()`](https://jeksterslab.github.io/cTMed/reference/BootBeta.md),
  and
  [`BootBetaStd()`](https://jeksterslab.github.io/cTMed/reference/BootBetaStd.md)
  functions.

## cTMed 1.0.3

CRAN release: 2024-12-16

### Patch

- Fixed CRAN issues.

## cTMed 1.0.2

CRAN release: 2024-11-26

### Patch

- Added standardized total, direct, and indirect effects.

## cTMed 1.0.1

CRAN release: 2024-10-21

### Patch

- Minor edits to documentation.

## cTMed 1.0.0

- Initial CRAN submission.
