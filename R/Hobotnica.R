# Validate and coerce a distance matrix to a numeric matrix
.as_dist_matrix <- function(distMatrix) {
  if (inherits(distMatrix, "dist")) {
    m <- as.matrix(distMatrix)
  } else if (is.data.frame(distMatrix)) {
    m <- as.matrix(distMatrix)
  } else if (is.matrix(distMatrix)) {
    m <- distMatrix
  } else {
    stop("`distMatrix` must be a square numeric matrix, data.frame, or `dist` object.",
         call. = FALSE)
  }

  if (!is.numeric(m)) {
    stop("`distMatrix` must contain numeric values.", call. = FALSE)
  }
  if (length(dim(m)) != 2L || nrow(m) != ncol(m)) {
    stop("`distMatrix` must be a square 2D matrix.", call. = FALSE)
  }
  if (nrow(m) < 2L) {
    stop("`distMatrix` must have at least 2 samples.", call. = FALSE)
  }
  if (anyNA(m)) {
    stop("`distMatrix` must not contain NA or NaN values.", call. = FALSE)
  }
  m
}

# Validate and coerce sample annotations
.as_annotation <- function(annotation, n) {
  if (is.list(annotation)) {
    annotation <- unlist(annotation, use.names = FALSE)
  }
  if (is.factor(annotation)) {
    annotation <- as.character(annotation)
  } else {
    annotation <- as.vector(annotation)
  }

  if (length(annotation) != n) {
    stop(
      sprintf("`annotation` length (%d) must match `distMatrix` dimension (%d).",
              length(annotation), n),
      call. = FALSE
    )
  }
  if (anyNA(annotation)) {
    stop("`annotation` must not contain NA values.", call. = FALSE)
  }
  annotation
}

#' Compute the triangle-wise rank matrix of pairwise distances
#'
#' Replaces off-diagonal pairwise distances by their ranks independently in the
#' lower and upper triangles using average ranks for ties, while keeping the
#' diagonal at zero. Pre-computing the rank matrix allows evaluating many
#' label permutations without repeatedly re-ranking the distance matrix.
#'
#' @param distMatrix A square numeric distance matrix, data.frame, or
#'   \code{\link[stats]{dist}} object.
#' @return A numeric matrix of the same dimensions as \code{distMatrix} holding
#'   ranks in \code{1..n*(n-1)/2} on each triangle and \code{0} on the diagonal.
#' @export
#' @examples
#' d <- dist(iris[, -5])
#' rmat <- HobotnicaRankMatrix(d)
#' HobotnicaFromRanks(rmat, iris$Species)
HobotnicaRankMatrix <- function(distMatrix) {
  m <- .as_dist_matrix(distMatrix)
  if (any(abs(diag(m)) > 1e-12)) {
    warning("Non-zero diagonal detected in `distMatrix`; setting diagonal to 0 before ranking.",
            call. = FALSE)
  }
  rank.m <- m
  diag(rank.m) <- 0
  lt <- lower.tri(rank.m)
  ut <- upper.tri(rank.m)
  rank.m[lt] <- rank(rank.m[lt], ties.method = "average")
  rank.m[ut] <- rank(rank.m[ut], ties.method = "average")
  rank.m
}

#' Compute the Hobotnica H-score from a pre-computed rank matrix
#'
#' Evaluates the Hobotnica H-score directly on a rank matrix produced by
#' \code{\link{HobotnicaRankMatrix}}. This avoids re-ranking the distance matrix
#' when scoring multiple annotations or permutation replicates.
#'
#' @param rankMatrix A square numeric rank matrix produced by
#'   \code{\link{HobotnicaRankMatrix}}.
#' @param annotation A vector, factor, or single-column data.frame/list of
#'   sample class labels with length matching \code{nrow(rankMatrix)}.
#' @return A single numeric value in \code{[0, 1]} giving the H-score.
#' @export
#' @examples
#' d <- dist(iris[, -5])
#' rmat <- HobotnicaRankMatrix(d)
#' HobotnicaFromRanks(rmat, iris$Species)
HobotnicaFromRanks <- function(rankMatrix, annotation) {
  rank.m <- .as_dist_matrix(rankMatrix)
  n <- nrow(rank.m)
  anno <- .as_annotation(annotation, n)

  classes <- unique(anno)
  if (length(classes) < 2L) {
    stop("`annotation` must contain at least two distinct classes.", call. = FALSE)
  }

  inclass_sum <- 0
  ns <- integer(length(classes))
  for (i in seq_along(classes)) {
    idx <- which(anno == classes[i])
    ns[i] <- length(idx)
    if (ns[i] >= 2L) {
      inclass_sum <- inclass_sum + sum(rank.m[idx, idx])
    }
  }

  biggest_possible_rank <- n * (n - 1) / 2
  inclass_pairs <- sum(ns * (ns - 1)) / 2
  if (inclass_pairs <= 0 || inclass_pairs >= biggest_possible_rank) {
    stop("`annotation` must contain at least one class with >= 2 samples and at least two distinct classes.",
         call. = FALSE)
  }

  maximal_value <- inclass_pairs * (2 * biggest_possible_rank - inclass_pairs + 1)
  minimal_value <- inclass_pairs * (1 + inclass_pairs)
  normalization_factor <- maximal_value - minimal_value

  max(0, 1 - (inclass_sum - minimal_value) / normalization_factor)
}

#' Compute the Hobotnica H-score
#'
#' Calculates the Hobotnica rank-based H-score quantifying how well
#' \code{annotation} separates samples in the pairwise distance geometry
#' described by \code{distMatrix}. Values close to \code{1} indicate strong
#' separation (in-class distances are smaller than between-class distances),
#' values near \code{0.5} correspond to random labels, and values near \code{0}
#' indicate inverted separation.
#'
#' @param distMatrix A square numeric distance matrix, data.frame, or
#'   \code{\link[stats]{dist}} object.
#' @param annotation A vector, factor, or single-column data.frame/list of
#'   sample class labels.
#' @return A single numeric value in \code{[0, 1]} giving the Hobotnica H-score.
#' @references
#' Stupnikov A, Sizykh A, Budkina A, et al. Hobotnica: exploring molecular
#' signature quality. \emph{F1000Research}. 2022;10:1260.
#' \doi{10.12688/f1000research.74846.2}
#' @export
#' @examples
#' data(iris)
#' distMatrix <- dist(iris[, -5])
#' annotation <- iris[, 5]
#' Hobotnica(distMatrix, annotation)
Hobotnica <- function(distMatrix, annotation) {
  rank.m <- HobotnicaRankMatrix(distMatrix)
  HobotnicaFromRanks(rank.m, annotation)
}

#' Compute an empirical permutation p-value for a Hobotnica H-score
#'
#' Calculates a Phipson-Smyth empirical p-value comparing an observed H-score
#' against a null distribution (for example from
#' \code{\link{GenerateDistributionByPermutations}}).
#'
#' @param observed Single numeric observed H-score.
#' @param nullDistribution Numeric vector or list of H-scores generated under
#'   the null hypothesis.
#' @param alternative Character string specifying the alternative hypothesis:
#'   \code{"greater"} (default, tests whether observed separation exceeds chance),
#'   \code{"less"} (anti-clustering), or \code{"two.sided"}.
#' @return A single numeric p-value in \code{(0, 1]}.
#' @export
#' @examples
#' d <- dist(iris[, -5])
#' obs <- Hobotnica(d, iris$Species)
#' set.seed(42)
#' null_scores <- GenerateDistributionByPermutations(d, iris$Species, nPermutations = 100)
#' HobotnicaPvalue(obs, null_scores)
HobotnicaPvalue <- function(observed,
                            nullDistribution,
                            alternative = c("greater", "less", "two.sided")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(observed) || length(observed) != 1L || is.na(observed)) {
    stop("`observed` must be a single non-NA numeric value.", call. = FALSE)
  }
  null_vec <- as.numeric(unlist(nullDistribution, use.names = FALSE))
  if (length(null_vec) == 0L || anyNA(null_vec)) {
    stop("`nullDistribution` must be a non-empty numeric vector/list without NA.",
         call. = FALSE)
  }

  n <- length(null_vec)
  if (alternative == "greater") {
    return((sum(null_vec >= observed) + 1) / (n + 1))
  }
  if (alternative == "less") {
    return((sum(null_vec <= observed) + 1) / (n + 1))
  }
  null_mean <- mean(null_vec)
  (sum(abs(null_vec - null_mean) >= abs(observed - null_mean)) + 1) / (n + 1)
}
