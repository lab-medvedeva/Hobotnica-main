# Resolve requested worker count safely
.resolve_cores <- function(nCores) {
  if (!is.numeric(nCores) || length(nCores) != 1L || is.na(nCores) || nCores < 0) {
    stop("`nCores` must be a non-negative integer.", call. = FALSE)
  }
  nCores <- as.integer(nCores)
  if (nCores == 0L) {
    detected <- parallel::detectCores(logical = FALSE)
    if (is.na(detected) || detected < 2L) {
      return(1L)
    }
    return(detected - 1L)
  }
  nCores
}

#' Generate random gene signatures of fixed length
#'
#' Draws \code{nSignatures} random feature subsets (without replacement per
#' signature) from \code{rownames(dataset)}, useful for building a null
#' distribution of molecular signature quality.
#'
#' @param dataset A 2D matrix or data.frame with features (genes) in rows and
#'   samples in columns. Must have non-empty \code{rownames(dataset)}.
#' @param signatureLength Positive integer number of features per signature.
#' @param nSignatures Number of random signatures to sample. When \code{0}
#'   (default), uses \code{nrow(dataset) * 10}.
#' @param nCores Number of worker cores (\code{1} for sequential execution,
#'   \code{0} for \code{detectCores() - 1}).
#' @return A list of character vectors, each of length \code{signatureLength}.
#' @importFrom foreach foreach %dopar%
#' @export
#' @examples
#' mat <- matrix(rnorm(200), nrow = 20, ncol = 10)
#' rownames(mat) <- paste0("gene", seq_len(20))
#' set.seed(1)
#' sigs <- GenerateRandomSignatures(mat, signatureLength = 5, nSignatures = 10)
#' length(sigs)
GenerateRandomSignatures <- function(dataset,
                                     signatureLength = 100,
                                     nSignatures = 0,
                                     nCores = 1) {
  if (length(dim(dataset)) != 2L) {
    stop("`dataset` must be a 2D matrix or data.frame.", call. = FALSE)
  }
  features <- rownames(dataset)
  if (is.null(features) || length(features) == 0L) {
    stop("`dataset` must have non-empty rownames representing features.", call. = FALSE)
  }
  n_features <- nrow(dataset)
  if (!is.numeric(signatureLength) || length(signatureLength) != 1L ||
      is.na(signatureLength) || signatureLength <= 0) {
    stop("`signatureLength` must be a positive integer.", call. = FALSE)
  }
  signatureLength <- as.integer(signatureLength)
  if (signatureLength > n_features) {
    stop("`signatureLength` must be less than or equal to nrow(dataset).", call. = FALSE)
  }
  if (!is.numeric(nSignatures) || length(nSignatures) != 1L ||
      is.na(nSignatures) || nSignatures < 0) {
    stop("`nSignatures` must be a non-negative integer.", call. = FALSE)
  }
  nSignatures <- as.integer(nSignatures)
  if (nSignatures == 0L) {
    nSignatures <- n_features * 10L
  }

  workers <- .resolve_cores(nCores)
  if (workers == 1L) {
    return(lapply(seq_len(nSignatures), function(i) {
      sample(features, signatureLength, replace = FALSE)
    }))
  }

  cl <- parallel::makeCluster(workers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  doParallel::registerDoParallel(cl)
  i <- NULL
  foreach(i = seq_len(nSignatures)) %dopar% {
    sample(features, signatureLength, replace = FALSE)
  }
}

#' Generate a null distribution of H-scores by label permutation
#'
#' Permutes \code{annotation} \code{nPermutations} times while preserving class
#' sizes and evaluates the Hobotnica H-score for each permutation. The distance
#' matrix is ranked once up front via \code{\link{HobotnicaRankMatrix}} for
#' fast repeated evaluation.
#'
#' @param distMatrix A square numeric distance matrix, data.frame, or
#'   \code{\link[stats]{dist}} object.
#' @param annotation Vector, factor, or single-column data.frame/list of sample
#'   class labels.
#' @param nPermutations Number of label permutations. When \code{0} (default),
#'   uses \code{nrow(distMatrix) * 5}.
#' @param nCores Number of worker cores (\code{1} for sequential execution,
#'   \code{0} for \code{detectCores() - 1}).
#' @return A list of length \code{nPermutations} containing numeric H-scores.
#' @export
#' @examples
#' data(iris)
#' distMatrix <- dist(iris[, -5])
#' set.seed(42)
#' scores <- GenerateDistributionByPermutations(distMatrix, iris$Species, nPermutations = 50)
#' summary(unlist(scores))
GenerateDistributionByPermutations <- function(distMatrix,
                                               annotation,
                                               nPermutations = 0,
                                               nCores = 1) {
  rank.m <- HobotnicaRankMatrix(distMatrix)
  n <- nrow(rank.m)
  anno <- .as_annotation(annotation, n)
  # Validate annotation once up front
  HobotnicaFromRanks(rank.m, anno)

  if (!is.numeric(nPermutations) || length(nPermutations) != 1L ||
      is.na(nPermutations) || nPermutations < 0) {
    stop("`nPermutations` must be a non-negative integer.", call. = FALSE)
  }
  nPermutations <- as.integer(nPermutations)
  if (nPermutations == 0L) {
    nPermutations <- n * 5L
  }

  workers <- .resolve_cores(nCores)
  if (workers == 1L) {
    scores <- vector("list", nPermutations)
    for (k in seq_len(nPermutations)) {
      permuted <- sample(anno, n, replace = FALSE)
      scores[[k]] <- HobotnicaFromRanks(rank.m, permuted)
    }
    return(scores)
  }

  cl <- parallel::makeCluster(workers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  doParallel::registerDoParallel(cl)
  k <- NULL
  foreach(k = seq_len(nPermutations), .packages = "Hobotnica") %dopar% {
    permuted <- sample(anno, n, replace = FALSE)
    HobotnicaFromRanks(rank.m, permuted)
  }
}

#' Plot Hobotnica H-score as a function of signature length
#'
#' Evaluates the Hobotnica H-score for nested prefixes
#' \code{rangedGenes[1:len]} across \code{len = minLength:maxLength} and
#' returns a \code{ggplot2} curve showing how separation evolves with signature
#' size.
#'
#' @param dataset A 2D numeric matrix or data.frame with features (genes) in
#'   rows and samples in columns.
#' @param annotation Vector, factor, or single-column data.frame/list of class
#'   labels matching \code{ncol(dataset)}.
#' @param rangedGenes Character vector of feature names (matching
#'   \code{rownames(dataset)}) or integer row indices ordered from most to
#'   least informative.
#' @param distFunction Function taking a \code{samples x features} matrix (i.e.
#'   \code{t(datasetCut)}) and returning a pairwise distance matrix or
#'   \code{dist} object. Defaults to \code{\link[stats]{dist}}.
#' @param minLength Minimum signature length (inclusive).
#' @param maxLength Maximum signature length (inclusive).
#' @param name Optional plot title.
#' @param nCores Number of worker cores (\code{1} for sequential execution,
#'   \code{0} for \code{detectCores() - 1}).
#' @return A \code{\link[ggplot2]{ggplot}} object.
#' @importFrom rlang .data
#' @export
#' @examples
#' set.seed(1)
#' mat <- matrix(rnorm(30 * 20), nrow = 30, ncol = 20)
#' rownames(mat) <- paste0("gene", seq_len(30))
#' mat[1:8, 11:20] <- mat[1:8, 11:20] + 2.5
#' anno <- rep(c("ctrl", "case"), each = 10)
#' LengthPlotter(mat, anno, rownames(mat), minLength = 3, maxLength = 20)
LengthPlotter <- function(dataset,
                          annotation,
                          rangedGenes,
                          distFunction = stats::dist,
                          minLength = 10,
                          maxLength = 200,
                          name = NULL,
                          nCores = 1) {
  if (length(dim(dataset)) != 2L) {
    stop("`dataset` must be a 2D matrix or data.frame.", call. = FALSE)
  }
  anno <- .as_annotation(annotation, ncol(dataset))

  if (!is.numeric(minLength) || !is.numeric(maxLength) ||
      minLength < 1 || minLength >= maxLength) {
    stop("`minLength` must be >= 1 and strictly less than `maxLength`.", call. = FALSE)
  }
  minLength <- as.integer(minLength)
  maxLength <- as.integer(maxLength)

  if (length(rangedGenes) < maxLength) {
    stop("`rangedGenes` must have length >= `maxLength`.", call. = FALSE)
  }
  if (is.character(rangedGenes)) {
    if (is.null(rownames(dataset))) {
      stop("`dataset` must have rownames when `rangedGenes` is a character vector.", call. = FALSE)
    }
    missing_genes <- setdiff(rangedGenes[seq_len(maxLength)], rownames(dataset))
    if (length(missing_genes) > 0L) {
      stop("Some genes in `rangedGenes` are not present in `rownames(dataset)`.", call. = FALSE)
    }
  }

  if (is.null(name)) {
    name <- sprintf("Hobotnica H-score by Signature Length (%d:%d)", minLength, maxLength)
  }

  lengths <- seq.int(minLength, maxLength)
  workers <- .resolve_cores(nCores)

  eval_len <- function(len) {
    sub_mat <- dataset[rangedGenes[seq_len(len)], , drop = FALSE]
    dmat <- distFunction(t(sub_mat))
    Hobotnica(dmat, anno)
  }

  if (workers == 1L) {
    score_vals <- vapply(lengths, eval_len, numeric(1))
  } else {
    cl <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    doParallel::registerDoParallel(cl)
    len <- NULL
    score_list <- foreach(len = lengths, .packages = "Hobotnica") %dopar% {
      sub_mat <- dataset[rangedGenes[seq_len(len)], , drop = FALSE]
      dmat <- distFunction(t(sub_mat))
      Hobotnica(dmat, anno)
    }
    score_vals <- as.numeric(unlist(score_list, use.names = FALSE))
  }

  df <- data.frame(length = lengths, score = score_vals)
  ggplot2::ggplot(df, ggplot2::aes(x = .data$length, y = .data$score)) +
    ggplot2::geom_line(linewidth = 0.8, color = "#1f4e79") +
    ggplot2::geom_point(size = 1.8, color = "#1f4e79") +
    ggplot2::labs(
      title = name,
      x = "Signature length",
      y = "H-score"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
}

#' Plot a 2D classical MDS projection coloured by sample annotation
#'
#' Embeds samples into two dimensions using \code{\link[stats]{cmdscale}} on
#' \code{distMatrix} and displays the groups via \code{ggplot2}, optionally
#' annotating the plot subtitle with the Hobotnica H-score.
#'
#' @param distMatrix A square numeric distance matrix, data.frame, or
#'   \code{\link[stats]{dist}} object.
#' @param annotation Vector, factor, or single-column data.frame/list of sample
#'   class labels.
#' @param name Optional plot title. Defaults to \code{"MDS Plot"}.
#' @param showScore Logical; if \code{TRUE} (default), displays the H-score in
#'   the plot subtitle.
#' @return A \code{\link[ggplot2]{ggplot}} object.
#' @export
#' @examples
#' data(iris)
#' d <- dist(iris[, -5])
#' MDSPlotter(d, iris$Species, name = "Iris MDS")
MDSPlotter <- function(distMatrix, annotation, name = NULL, showScore = TRUE) {
  m <- .as_dist_matrix(distMatrix)
  anno <- .as_annotation(annotation, nrow(m))
  if (is.null(name)) {
    name <- "MDS Plot"
  }

  fit <- stats::cmdscale(stats::as.dist(m), k = 2L, list. = TRUE)
  df <- data.frame(
    coord1 = fit$points[, 1],
    coord2 = fit$points[, 2],
    group = factor(anno)
  )

  subtitle <- NULL
  if (isTRUE(showScore)) {
    h_val <- Hobotnica(m, anno)
    subtitle <- sprintf("H-score = %.4f", h_val)
  }

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$coord1, y = .data$coord2, color = .data$group)
  ) +
    ggplot2::geom_point(size = 2.4, alpha = 0.85) +
    ggplot2::labs(
      title = name,
      subtitle = subtitle,
      x = "Coordinate 1",
      y = "Coordinate 2",
      color = "Group"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5)
    )
}
