# Hobotnica 1.1.0

## New features

- Added the Python package in `python/` (`hobotnica`), matching `Hobotnica()` to
  `1e-12`, with batched permutation tests, optional GADES GPU distances, and
  `StreamingHScore` for out-of-core scoring of large cohorts.
- Added `HobotnicaRankMatrix()`, `HobotnicaFromRanks()`, and `HobotnicaPvalue()`
  (Phipson-Smyth empirical p-values for `"greater"`, `"less"`, and `"two.sided"`).
- Added roxygen2 documentation for all exported functions, `inst/CITATION`, a
  `testthat` test suite, an introductory vignette, and `pkgdown` configuration.

## Bug fixes and changes

- `GenerateDistributionByPermutations()` now ranks `distMatrix` once instead of
  re-ranking on every permutation, accepts `stats::dist` objects, drops a broken
  check on an undefined `signature` variable, and always stops parallel clusters
  via `on.exit()`.
- `LengthPlotter()` now subsets `rangedGenes[1:len]` and passes
  `distFunction(t(sub_mat))` to `Hobotnica()` instead of scoring the full
  dataset, fixes `is.null(name)` and the parallel loop index, and replaces
  deprecated `qplot()` with `ggplot2`.
- `MDSPlotter()` now accepts `stats::dist` objects, uses `ggplot2` instead of
  `qplot()`, and optionally shows the H-score in the subtitle.
- `Hobotnica()` now validates inputs and warns if the diagonal is non-zero;
  removed unused broken helpers `Hobot_distr` and `Hobot_pval`.
- Fixed `DESCRIPTION` metadata (`Authors@R`, `Description`, `License: GPL-2`)
  and replaced the old R 3.5/3.6 GitHub Actions workflow with cross-platform
  `R CMD check` and Python/R parity tests.

# Hobotnica 1.0.0

- Initial release accompanying Stupnikov et al., *F1000Research* 2022, 10:1260.
