# Generate random gene signatures of fixed length

Draws `nSignatures` random feature subsets (without replacement per
signature) from `rownames(dataset)`, useful for building a null
distribution of molecular signature quality.

## Usage

``` r
GenerateRandomSignatures(
  dataset,
  signatureLength = 100,
  nSignatures = 0,
  nCores = 1
)
```

## Arguments

- dataset:

  A 2D matrix or data.frame with features (genes) in rows and samples in
  columns. Must have non-empty `rownames(dataset)`.

- signatureLength:

  Positive integer number of features per signature.

- nSignatures:

  Number of random signatures to sample. When `0` (default), uses
  `nrow(dataset) * 10`.

- nCores:

  Number of worker cores (`1` for sequential execution, `0` for
  `detectCores() - 1`).

## Value

A list of character vectors, each of length `signatureLength`.

## Examples

``` r
mat <- matrix(rnorm(200), nrow = 20, ncol = 10)
rownames(mat) <- paste0("gene", seq_len(20))
set.seed(1)
sigs <- GenerateRandomSignatures(mat, signatureLength = 5, nSignatures = 10)
length(sigs)
#> [1] 10
```
