# Compute the Hobotnica H-score from a pre-computed rank matrix

Evaluates the Hobotnica H-score directly on a rank matrix produced by
[`HobotnicaRankMatrix`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md).
This avoids re-ranking the distance matrix when scoring multiple
annotations or permutation replicates.

## Usage

``` r
HobotnicaFromRanks(rankMatrix, annotation)
```

## Arguments

- rankMatrix:

  A square numeric rank matrix produced by
  [`HobotnicaRankMatrix`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md).

- annotation:

  A vector, factor, or single-column data.frame/list of sample class
  labels with length matching `nrow(rankMatrix)`.

## Value

A single numeric value in `[0, 1]` giving the H-score.

## Examples

``` r
d <- dist(iris[, -5])
rmat <- HobotnicaRankMatrix(d)
HobotnicaFromRanks(rmat, iris$Species)
#> [1] 0.9396908
```
