# Package index

## Core H-score

Compute rank matrices, H-scores, and empirical permutation p-values.

- [`Hobotnica()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/Hobotnica.md)
  : Compute the Hobotnica H-score
- [`HobotnicaRankMatrix()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaRankMatrix.md)
  : Compute the triangle-wise rank matrix of pairwise distances
- [`HobotnicaFromRanks()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaFromRanks.md)
  : Compute the Hobotnica H-score from a pre-computed rank matrix
- [`HobotnicaPvalue()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/HobotnicaPvalue.md)
  : Compute an empirical permutation p-value for a Hobotnica H-score

## Null Models & Signature Exploration

Build permutation and random-signature null distributions.

- [`GenerateDistributionByPermutations()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/GenerateDistributionByPermutations.md)
  : Generate a null distribution of H-scores by label permutation
- [`GenerateRandomSignatures()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/GenerateRandomSignatures.md)
  : Generate random gene signatures of fixed length

## Visualisation

Diagnostic ggplot2 plots for separation geometry and signature length.

- [`MDSPlotter()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/MDSPlotter.md)
  : Plot a 2D classical MDS projection coloured by sample annotation
- [`LengthPlotter()`](https://lab-medvedeva.github.io/Hobotnica-main/reference/LengthPlotter.md)
  : Plot Hobotnica H-score as a function of signature length
