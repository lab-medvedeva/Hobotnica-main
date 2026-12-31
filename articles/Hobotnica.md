# Introduction to Hobotnica

## Overview

Hobotnica measures how well a sample annotation separates groups in a
pairwise distance matrix. Off-diagonal distances are replaced by their
ranks, the within-class rank sum is computed, and that sum is normalised
against the best and worst sums attainable for the given class sizes:

- $`H = 1`$: every within-class distance is smaller than every
  between-class distance.
- $`H \approx 0.5`$: labels carry no geometric structure in the distance
  matrix.
- $`H = 0`$: within-class distances are larger than between-class
  distances.

No classifier, train/test split, or distributional assumption is
involved, and strictly increasing transforms of the distances leave
$`H`$ unchanged.

## Scoring a distance matrix

``` r

library(Hobotnica)

data(iris)
dist_mat <- dist(iris[, -5])
h_obs <- Hobotnica(dist_mat, iris$Species)
h_obs
#> [1] 0.9396908
```

## Permutation null and p-value

[`GenerateDistributionByPermutations()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/GenerateDistributionByPermutations.md)
shuffles labels while preserving class sizes, ranking the distance
matrix once via
[`HobotnicaRankMatrix()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md)
and calling
[`HobotnicaFromRanks()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaFromRanks.md)
on each replicate.
[`HobotnicaPvalue()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaPvalue.md)
computes the empirical Phipson-Smyth p-value.

``` r

set.seed(42)
null_scores <- GenerateDistributionByPermutations(
  dist_mat,
  iris$Species,
  nPermutations = 200,
  nCores = 1
)
p_val <- HobotnicaPvalue(h_obs, null_scores, alternative = "greater")
cat(sprintf("Observed H = %.4f | Null mean = %.4f | p = %.4g\n",
            h_obs, mean(unlist(null_scores)), p_val))
#> Observed H = 0.9397 | Null mean = 0.4995 | p = 0.004975
```

## Classical MDS plot

``` r

MDSPlotter(dist_mat, iris$Species, name = "Iris MDS")
```

![](Hobotnica_files/figure-html/mds-1.png)

## Signature length curve

Given features ranked by differential expression or another score,
[`LengthPlotter()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/LengthPlotter.md)
evaluates nested prefixes `rangedGenes[1:len]` so you can see where
separation peaks and when extra noise features pull the H-score down.

``` r

set.seed(7)
n_genes <- 60
n_samples <- 30
expr <- matrix(rnorm(n_genes * n_samples), nrow = n_genes, ncol = n_samples)
rownames(expr) <- paste0("Gene_", seq_len(n_genes))
expr[1:12, 16:30] <- expr[1:12, 16:30] + 2.2
groups <- rep(c("Control", "Case"), each = 15)

LengthPlotter(
  dataset = expr,
  annotation = groups,
  rangedGenes = rownames(expr),
  minLength = 2,
  maxLength = 50,
  name = "Signature length curve"
)
```

![](Hobotnica_files/figure-html/length-curve-1.png)

## Comparing against random signatures

``` r

set.seed(7)
rand_sigs <- GenerateRandomSignatures(expr, signatureLength = 12, nSignatures = 30)
rand_scores <- vapply(rand_sigs, function(s) {
  Hobotnica(dist(t(expr[s, , drop = FALSE])), groups)
}, numeric(1))

obs_sig <- Hobotnica(dist(t(expr[1:12, , drop = FALSE])), groups)
HobotnicaPvalue(obs_sig, rand_scores)
#> [1] 0.03225806
```
