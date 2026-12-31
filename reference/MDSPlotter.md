# Plot a 2D classical MDS projection coloured by sample annotation

Embeds samples into two dimensions using
[`cmdscale`](https://rdrr.io/r/stats/cmdscale.html) on `distMatrix` and
displays the groups via `ggplot2`, optionally annotating the plot
subtitle with the Hobotnica H-score.

## Usage

``` r
MDSPlotter(distMatrix, annotation, name = NULL, showScore = TRUE)
```

## Arguments

- distMatrix:

  A square numeric distance matrix, data.frame, or
  [`dist`](https://rdrr.io/r/stats/dist.html) object.

- annotation:

  Vector, factor, or single-column data.frame/list of sample class
  labels.

- name:

  Optional plot title. Defaults to `"MDS Plot"`.

- showScore:

  Logical; if `TRUE` (default), displays the H-score in the plot
  subtitle.

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## Examples

``` r
data(iris)
d <- dist(iris[, -5])
MDSPlotter(d, iris$Species, name = "Iris MDS")
```
