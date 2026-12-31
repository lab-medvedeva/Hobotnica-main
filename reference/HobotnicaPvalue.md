# Compute an empirical permutation p-value for a Hobotnica H-score

Calculates a Phipson-Smyth empirical p-value comparing an observed
H-score against a null distribution (for example from
[`GenerateDistributionByPermutations`](https://lab-medvedeva.github.io/Hobotnica-main/reference/GenerateDistributionByPermutations.md)).

## Usage

``` r
HobotnicaPvalue(
  observed,
  nullDistribution,
  alternative = c("greater", "less", "two.sided")
)
```

## Arguments

- observed:

  Single numeric observed H-score.

- nullDistribution:

  Numeric vector or list of H-scores generated under the null
  hypothesis.

- alternative:

  Character string specifying the alternative hypothesis: `"greater"`
  (default, tests whether observed separation exceeds chance), `"less"`
  (anti-clustering), or `"two.sided"`.

## Value

A single numeric p-value in `(0, 1]`.

## Examples

``` r
d <- dist(iris[, -5])
obs <- Hobotnica(d, iris$Species)
set.seed(42)
null_scores <- GenerateDistributionByPermutations(d, iris$Species, nPermutations = 100)
HobotnicaPvalue(obs, null_scores)
#> [1] 0.00990099
```
