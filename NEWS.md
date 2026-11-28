# cTMed 1.0.11

## Patch

- Internal refactor of the Monte Carlo, bootstrap, and posterior
  sampling code: one parallel engine and one pass over the draws for all
  time intervals, in C++. The sampling functions are faster, most of all
  with `ncores > 1`. The exported functions, their arguments, and their
  output are unchanged.
- Results with `ncores = NULL` (serial) are identical to 1.0.10 for a
  given seed.
- With `ncores > 1`, the Monte Carlo draws now use L'Ecuyer-CMRG streams,
  one per worker, so a given seed (`seed`, or `set.seed()` before the
  call) with the same `ncores` gives the same results. In 1.0.10 these
  results changed from run to run on Linux and macOS. They differ from
  1.0.10 for a given seed. The user's random number generator kind is
  restored after the call.
- Shared internals for the `print`, `summary`, `confint`, and `plot`
  methods of `ctmeddelta`, `ctmedmc`, and `ctmedboot` objects.
- The `print` and `summary` output of `MCBeta()`, `MCBetaStd()`,
  `BootBeta()`, and `BootBetaStd()` objects now names the elements of the
  matrix of lagged coefficients, as for `DeltaBeta()`.
- `plot()` of `ctmedboot` centrality objects now uses `type`
  (`"pc"` or `"bc"`).
- The `ncores` documentation notes that the BLAS library should use one
  thread when `ncores > 1`, to avoid oversubscribing the cores.
- The bootstrap percentile and bias-corrected confidence intervals use
  the quantiles of the internal helpers of nBootstrap 0.1.0, computed in
  C++ with the arithmetic of `stats::quantile()` (type 7).

# cTMed 1.0.10

## Patch

- Added standardized centrality measures.
- Allow diagonal `sigma` in
  - `DeltaBetaStd()`,
  - `DeltaMedStd()`,
  - `DeltaTotalCentralStd()`,
  - `DeltaDirectCentralStd()`,
  - `DeltaIndirectCentralStd()`,
  - `MCBetaStd()`,
  - `MCMedStd()`,
  - `MCTotalCentralStd()`,
  - `MCDirectCentralStd()`, and
  - `MCIndirectCentralStd()`.

# cTMed 1.0.9

## Patch

- Minor edits to methods.

# cTMed 1.0.8

## Patch

- Added citation to Pesigan, I. J. A., Russell, M. A., & Chow, S.-M. (2025). Inferences and effect sizes for direct, indirect, and total effects in continuous-time mediation models. *Psychological Methods*. <https://doi.org/10.1037/met0000779>.

# cTMed 1.0.7

## Patch

- Armadillo 15.0.x transition at CRAN.

# cTMed 1.0.6

## Patch

- Revised the standardization method using the steady-state covariance matrix.

# cTMed 1.0.5

## Patch

- Added the `MCPhiSigma()` function.
- Added the `BootIndirectCentral()` and `BootTotalCentral()` functions.

# cTMed 1.0.4

## Patch

- Added the `BootMed()`, `BootMedStd()`, `BootBeta()`, and `BootBetaStd()` functions.

# cTMed 1.0.3

## Patch

- Fixed CRAN issues.

# cTMed 1.0.2

## Patch

- Added standardized total, direct, and indirect effects.

# cTMed 1.0.1

## Patch

- Minor edits to documentation.

# cTMed 1.0.0

- Initial CRAN submission.
