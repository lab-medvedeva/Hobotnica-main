# Changelog

## Hobotnica 1.1.0

### New features

- Added the Python package in `python/` (`hobotnica`), matching
  [`Hobotnica()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/Hobotnica.md)
  to `1e-12`, with batched permutation tests, optional GADES GPU
  distances, and `StreamingHScore` for out-of-core scoring of large
  cohorts.
- Added
  [`HobotnicaRankMatrix()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md),
  [`HobotnicaFromRanks()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaFromRanks.md),
  and
  [`HobotnicaPvalue()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaPvalue.md)
  (Phipson-Smyth empirical p-values for `"greater"`, `"less"`, and
  `"two.sided"`).
- Added roxygen2 documentation for all exported functions,
  `inst/CITATION`, a `testthat` test suite, an introductory vignette,
  and `pkgdown` configuration.

### Bug fixes and changes

- [`GenerateDistributionByPermutations()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/GenerateDistributionByPermutations.md)
  now ranks `distMatrix` once instead of re-ranking on every
  permutation, accepts
  [`stats::dist`](https://rdrr.io/r/stats/dist.html) objects, drops a
  broken check on an undefined `signature` variable, and always stops
  parallel clusters via
  [`on.exit()`](https://rdrr.io/r/base/on.exit.html).
- [`LengthPlotter()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/LengthPlotter.md)
  now subsets `rangedGenes[1:len]` and passes `distFunction(t(sub_mat))`
  to
  [`Hobotnica()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/Hobotnica.md)
  instead of scoring the full dataset, fixes `is.null(name)` and the
  parallel loop index, and replaces deprecated `qplot()` with `ggplot2`.
- [`MDSPlotter()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/MDSPlotter.md)
  now accepts [`stats::dist`](https://rdrr.io/r/stats/dist.html)
  objects, uses `ggplot2` instead of `qplot()`, and optionally shows the
  H-score in the subtitle.
- [`Hobotnica()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/Hobotnica.md)
  now validates inputs and warns if the diagonal is non-zero; removed
  unused broken helpers `Hobot_distr` and `Hobot_pval`.
- Fixed `DESCRIPTION` metadata (`Authors@R`, `Description`,
  `License: GPL-2`) and replaced the old R 3.5/3.6 GitHub Actions
  workflow with cross-platform `R CMD check` and Python/R parity tests.

## Hobotnica 1.0.0

- Initial release accompanying Stupnikov et al., *F1000Research* 2022,
  10:1260.
