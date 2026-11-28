## Submission

cTMed 1.0.11, a patch release.
The Monte Carlo, bootstrap, and posterior sampling code is refactored internally:
one parallel engine and one pass over the draws for all time intervals, in C++.
The exported functions, their arguments, and their output are unchanged,
and serial results are identical to 1.0.10 for a given seed.
With `ncores > 1`, the Monte Carlo draws now use L'Ecuyer-CMRG streams,
so a given seed gives the same results.
The `print` and `summary` output of the `MCBeta*()` and `BootBeta*()` objects,
and `plot()` of bootstrap centrality objects, are corrected.

## Test environments

- Local: Ubuntu 26.04.1 LTS, R 4.6.2 (2026-10-29), `R CMD check --as-cran`
  with the CRAN incoming checks.
- GitHub Actions (check-full): macOS (release, devel), Windows (release,
  oldrel-1), Windows 11 ARM (release), Ubuntu (devel, release).
- R-hub: the CRAN flavors (rhub workflows).

## R CMD check results

Local: 0 errors | 0 warnings | 2 notes.

- `checking compilation flags used ... NOTE`:
  `-Wdate-time -Werror=format-security -Wformat`.
  These come from the R build of the local platform (Ubuntu's default flags),
  not from the package (its `Makevars` sets only portable flags).
- `checking HTML version of manual ... NOTE`:
  HTML Tidy is not installed on the local platform.

GitHub Actions and R-hub: to be filled in after the runs.

## Reverse dependencies

There are no reverse dependencies on CRAN.
