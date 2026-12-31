# Compute the Hobotnica H-score

Calculates the Hobotnica rank-based H-score quantifying how well
`annotation` separates samples in the pairwise distance geometry
described by `distMatrix`. Values close to `1` indicate strong
separation (in-class distances are smaller than between-class
distances), values near `0.5` correspond to random labels, and values
near `0` indicate inverted separation.

## Usage

``` r
Hobotnica(distMatrix, annotation)
```

## Arguments

- distMatrix:

  A square numeric distance matrix, data.frame, or
  [`dist`](https://rdrr.io/r/stats/dist.html) object.

- annotation:

  A vector, factor, or single-column data.frame/list of sample class
  labels.

## Value

A single numeric value in `[0, 1]` giving the Hobotnica H-score.

## References

Stupnikov A, Sizykh A, Budkina A, et al. Hobotnica: exploring molecular
signature quality. *F1000Research*. 2022;10:1260.
[doi:10.12688/f1000research.74846.2](https://doi.org/10.12688/f1000research.74846.2)

## Examples

``` r
data(iris)
distMatrix <- dist(iris[, -5])
annotation <- iris[, 5]
Hobotnica(distMatrix, annotation)
#> [1] 0.9396908
```
