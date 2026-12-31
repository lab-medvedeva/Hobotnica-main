# Compute the triangle-wise rank matrix of pairwise distances

Replaces off-diagonal pairwise distances by their ranks independently in
the lower and upper triangles using average ranks for ties, while
keeping the diagonal at zero. Pre-computing the rank matrix allows
evaluating many label permutations without repeatedly re-ranking the
distance matrix.

## Usage

``` r
HobotnicaRankMatrix(distMatrix)
```

## Arguments

- distMatrix:

  A square numeric distance matrix, data.frame, or
  [`dist`](https://rdrr.io/r/stats/dist.html) object.

## Value

A numeric matrix of the same dimensions as `distMatrix` holding ranks in
`1..n*(n-1)/2` on each triangle and `0` on the diagonal.

## Examples

``` r
d <- dist(iris[, -5])
rmat <- HobotnicaRankMatrix(d)
HobotnicaFromRanks(rmat, iris$Species)
#> [1] 0.9396908
```
