# Generate a null distribution of H-scores by label permutation

Permutes `annotation` `nPermutations` times while preserving class sizes
and evaluates the Hobotnica H-score for each permutation. The distance
matrix is ranked once up front via
[`HobotnicaRankMatrix`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md)
for fast repeated evaluation.

## Usage

``` r
GenerateDistributionByPermutations(
  distMatrix,
  annotation,
  nPermutations = 0,
  nCores = 1
)
```

## Arguments

- distMatrix:

  A square numeric distance matrix, data.frame, or
  [`dist`](https://rdrr.io/r/stats/dist.html) object.

- annotation:

  Vector, factor, or single-column data.frame/list of sample class
  labels.

- nPermutations:

  Number of label permutations. When `0` (default), uses
  `nrow(distMatrix) * 5`.

- nCores:

  Number of worker cores (`1` for sequential execution, `0` for
  `detectCores() - 1`).

## Value

A list of length `nPermutations` containing numeric H-scores.

## Examples

``` r
data(iris)
distMatrix <- dist(iris[, -5])
set.seed(42)
scores <- GenerateDistributionByPermutations(distMatrix, iris$Species, nPermutations = 50)
summary(unlist(scores))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  0.4928  0.4958  0.4984  0.4998  0.5023  0.5134 
```
