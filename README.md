# Hobotnica <img src="man/figures/logo.png" align="right" height="140" alt="Hobotnica logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/lab-medvedeva/Hobotnica-main/actions/workflows/r-cmd-check.yml/badge.svg)](https://github.com/lab-medvedeva/Hobotnica-main/actions/workflows/r-cmd-check.yml)
[![Python & R-Parity](https://github.com/lab-medvedeva/Hobotnica-main/actions/workflows/python-tests.yml/badge.svg)](https://github.com/lab-medvedeva/Hobotnica-main/actions/workflows/python-tests.yml)
[![F1000Research](https://img.shields.io/badge/F1000Research-10.12688%2Ff1000research.74846.2-0f4c5c.svg)](https://doi.org/10.12688/f1000research.74846.2)
[![pkgdown](https://img.shields.io/badge/docs-pkgdown-2ec4b6.svg)](https://lab-medvedeva.github.io/Hobotnica-main/)
[![License](https://img.shields.io/badge/license-GPL--2.0%20(R)%20%7C%20MIT%20(Python)-blue.svg)](LICENSE)
<!-- badges: end -->

Hobotnica computes the H-score, a rank statistic that answers one question:
given a pairwise distance matrix between samples, how well does an annotation
separate the groups?

Distances are replaced by their ranks, the within-class rank sum is computed,
and that sum is normalised against the best and worst sums attainable for the
given class sizes. No classifier, no train/test split, no distributional
assumption. Because it only uses ranks, the H-score is invariant to any
strictly increasing transform of the distances.

<p align="center">
  <img src="man/figures/hobotnica-overview.png" width="100%" alt="Classical MDS projection, permutation null distribution, and signature length curve computed with Hobotnica" />
</p>

## How it works

Given a symmetric $n \times n$ distance matrix $D$ with zero diagonal and class
labels $y$, off-diagonal entries are converted to ranks (average ranks for ties).
Let $R_{\text{in}}$ be the sum of within-class ranks, and let $R_{\min}$ and
$R_{\max}$ be the minimum and maximum possible sums for those class sizes. Then:

$$H = \max\!\left(0,\; 1 - \frac{R_{\text{in}} - R_{\min}}{R_{\max} - R_{\min}}\right)$$

| H | Meaning |
| :---: | :--- |
| `1` | Every within-class distance is smaller than every between-class distance |
| `~0.5` | The annotation says nothing about the geometry |
| `0` | Every within-class distance is larger than every between-class distance |

## R and Python

The repository contains the R package at the root and a Python port in
[`python/`](python/). CI runs `python/tests/test_against_r.py` on every push to
keep both implementations identical to `1e-12` (including tied distances and
singleton classes).

| Task | R (`Hobotnica`) | Python (`hobotnica`) |
| :--- | :--- | :--- |
| H-score | `Hobotnica()` | `h_score()` |
| Rank once, score many annotations | `HobotnicaRankMatrix()`, `HobotnicaFromRanks()` | `rank_matrix()`, `h_score_from_ranks()` |
| Permutation null and p-value | `GenerateDistributionByPermutations()`, `HobotnicaPvalue()` | `permutation_null()`, `permutation_test()` |
| Random gene signatures | `GenerateRandomSignatures()` | `random_signatures()`, `signature_h_score()` |
| Signature length curve | `LengthPlotter()` | `length_curve()` |
| Diagnostic plots | `MDSPlotter()` (`ggplot2`) | `mds_embedding()`, `plot_mds()`, `plot_permutation_null()` |
| GPU distances ([GADES](https://github.com/lab-medvedeva/GADES-main)) | via `GADES` R package | automatic in `compute_distance()` |
| Batched scoring for `100k+` cells | - | `StreamingHScore` |

## Installation

### R

```r
install.packages("remotes")
remotes::install_github("lab-medvedeva/Hobotnica-main")
```

### Python

```bash
# Core package (numpy + scipy)
pip install "git+https://github.com/lab-medvedeva/Hobotnica-main.git#subdirectory=python"

# With matplotlib plotting helpers
pip install "hobotnica[plot] @ git+https://github.com/lab-medvedeva/Hobotnica-main.git#subdirectory=python"
```

If [GADES](https://github.com/lab-medvedeva/GADES-main) is installed,
`hobotnica.compute_distance()` uses it automatically; otherwise it falls back
to SciPy.

## Usage

### R

```r
library(Hobotnica)

data(iris)
d <- dist(iris[, -5])

obs <- Hobotnica(d, iris$Species)

set.seed(42)
null_scores <- GenerateDistributionByPermutations(d, iris$Species, nPermutations = 500)
p_val <- HobotnicaPvalue(obs, null_scores, alternative = "greater")
cat(sprintf("H = %.4f  p = %.4g\n", obs, p_val))

MDSPlotter(d, iris$Species, name = "Iris MDS")
```

### Python

```python
import numpy as np
import hobotnica

rng = np.random.default_rng(42)
expr = rng.normal(size=(2000, 60))       # genes x samples
labels = ["ctrl"] * 30 + ["case"] * 30
expr[:150, 30:] += 0.45

d = hobotnica.compute_distance(expr, metric="kendall")
res = hobotnica.permutation_test(d, labels, n_permutations=1000, random_state=42)
print(res)

lengths, scores = hobotnica.length_curve(
    expr, ranked_features=np.arange(200), annotation=labels,
    min_length=10, max_length=200, metric="euclidean",
)
```

In Python, `permutation_test` ranks the matrix once and evaluates permutations
in batched matrix products (on `2368` samples and `21` classes, `1000`
permutations take `0.9 s`).

### Large datasets (`StreamingHScore`)

At `130 000` cells an `n x n` float64 distance matrix takes `135 GB`. Because
the H-score only needs the within-class rank sum, `StreamingHScore` accumulates
rank histograms from upper-triangle blocks in `O(bins)` memory (`~32 MB` at
`2000` genes) and matches the in-memory computation to `1e-12` for Kendall
distances:

```python
from hobotnica import StreamingHScore, quantiser_for_kendall, upper_triangle_blocks

acc = StreamingHScore(labels, denominator=quantiser_for_kendall(n_genes))
for a0, a1, b0, b1 in upper_triangle_blocks(n_cells, block=5000):
    block = compute_block(X[:, a0:a1], X[:, b0:b1])  # e.g. gades.pairwise_distance
    acc.add_block(block, a0, a1, b0, b1)
h = acc.h_score()
```

Details, distance conventions, and benchmarks are in
[`python/README.md`](python/README.md).

## Data and related repos

Count matrices, annotations, and scripts for the *F1000Research* paper live on
the [`data`](https://github.com/lab-medvedeva/Hobotnica-main/tree/data) branch.

Related repositories in `lab-medvedeva`:

- [GADES-main](https://github.com/lab-medvedeva/GADES-main) (GPU/CPU pairwise distance matrices, R and Python)
- [Hobotnica-DiffMeth-comparison](https://github.com/lab-medvedeva/Hobotnica-DiffMeth-comparison)
- [Hobotnica-DGE-comparison](https://github.com/lab-medvedeva/Hobotnica-DGE-comparison)
- [Hobotnica-StereoGene](https://github.com/lab-medvedeva/Hobotnica-StereoGene)

## Citation

> Stupnikov A, Sizykh A, Budkina A, Favorov A, Afsari B, Wheelan S, Marchionni L,
> Medvedeva Y. Hobotnica: exploring molecular signature quality.
> *F1000Research* 2022, 10:1260.
> <https://doi.org/10.12688/f1000research.74846.2>

```bibtex
@article{stupnikov2022hobotnica,
  title   = {Hobotnica: exploring molecular signature quality},
  author  = {Stupnikov, Alexey and Sizykh, Alexey and Budkina, Anna and
             Favorov, Alexander and Afsari, Bahman and Wheelan, Sarah and
             Marchionni, Luigi and Medvedeva, Yulia},
  journal = {F1000Research},
  volume  = {10},
  pages   = {1260},
  year    = {2022},
  doi     = {10.12688/f1000research.74846.2}
}
```

In R, call `citation("Hobotnica")`.

## License

The R package at the root is licensed under GPL-2.0 ([`LICENSE`](LICENSE)).
The Python package in `python/` is licensed under MIT ([`python/LICENSE`](python/LICENSE)).
