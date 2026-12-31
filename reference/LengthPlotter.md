# Plot Hobotnica H-score as a function of signature length

Evaluates the Hobotnica H-score for nested prefixes `rangedGenes[1:len]`
across `len = minLength:maxLength` and returns a `ggplot2` curve showing
how separation evolves with signature size.

## Usage

``` r
LengthPlotter(
  dataset,
  annotation,
  rangedGenes,
  distFunction = stats::dist,
  minLength = 10,
  maxLength = 200,
  name = NULL,
  nCores = 1
)
```

## Arguments

- dataset:

  A 2D numeric matrix or data.frame with features (genes) in rows and
  samples in columns.

- annotation:

  Vector, factor, or single-column data.frame/list of class labels
  matching `ncol(dataset)`.

- rangedGenes:

  Character vector of feature names (matching `rownames(dataset)`) or
  integer row indices ordered from most to least informative.

- distFunction:

  Function taking a `samples x features` matrix (i.e. `t(datasetCut)`)
  and returning a pairwise distance matrix or `dist` object. Defaults to
  [`dist`](https://rdrr.io/r/stats/dist.html).

- minLength:

  Minimum signature length (inclusive).

- maxLength:

  Maximum signature length (inclusive).

- name:

  Optional plot title.

- nCores:

  Number of worker cores (`1` for sequential execution, `0` for
  `detectCores() - 1`).

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## Examples

``` r
set.seed(1)
mat <- matrix(rnorm(30 * 20), nrow = 30, ncol = 20)
rownames(mat) <- paste0("gene", seq_len(30))
mat[1:8, 11:20] <- mat[1:8, 11:20] + 2.5
anno <- rep(c("ctrl", "case"), each = 10)
LengthPlotter(mat, anno, rownames(mat), minLength = 3, maxLength = 20)
```
