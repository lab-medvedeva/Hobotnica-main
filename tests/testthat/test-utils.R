test_that("GenerateDistributionByPermutations works on dist and matrix and centers near 0.5", {
  set.seed(42)
  d <- stats::dist(iris[, -5])
  obs <- Hobotnica(d, iris$Species)
  expect_gt(obs, 0.85)

  null_list <- GenerateDistributionByPermutations(d, iris$Species, nPermutations = 60, nCores = 1)
  expect_type(null_list, "list")
  expect_length(null_list, 60)
  null_vec <- unlist(null_list)
  expect_gt(mean(null_vec), 0.45)
  expect_lt(mean(null_vec), 0.55)
  expect_lt(HobotnicaPvalue(obs, null_list), 0.05)

  # Matrix input gives same distribution shape
  null_mat <- GenerateDistributionByPermutations(as.matrix(d), iris$Species, nPermutations = 20)
  expect_length(null_mat, 20)
})

test_that("GenerateRandomSignatures draws valid unique feature subsets", {
  mat <- matrix(rnorm(30 * 10), nrow = 30, ncol = 10)
  rownames(mat) <- paste0("gene", seq_len(30))
  set.seed(1)
  sigs <- GenerateRandomSignatures(mat, signatureLength = 8, nSignatures = 15, nCores = 1)
  expect_type(sigs, "list")
  expect_length(sigs, 15)
  expect_true(all(vapply(sigs, length, integer(1)) == 8L))
  expect_true(all(vapply(sigs, function(s) length(unique(s)) == 8L, logical(1))))
  expect_true(all(vapply(sigs, function(s) all(s %in% rownames(mat)), logical(1))))

  expect_error(GenerateRandomSignatures(mat, signatureLength = 0, nSignatures = 5))
  expect_error(GenerateRandomSignatures(mat, signatureLength = 50, nSignatures = 5))
})

test_that("LengthPlotter scores nested signature prefixes and returns ggplot", {
  set.seed(11)
  n_genes <- 60
  n_samples <- 24
  mat <- matrix(rnorm(n_genes * n_samples), nrow = n_genes, ncol = n_samples)
  rownames(mat) <- paste0("gene", seq_len(n_genes))
  # First 6 genes separate two classes; remaining 54 are pure noise
  mat[1:6, 13:24] <- mat[1:6, 13:24] + 1.8
  anno <- rep(c("ctrl", "case"), each = 12)

  p <- LengthPlotter(mat, anno, rownames(mat), minLength = 2, maxLength = 55, nCores = 1)
  expect_s3_class(p, "ggplot")
  scores <- p$data$score
  # Curve is NOT flat (regression check for the legacy dataset vs distMatrix bug)
  expect_gt(max(scores) - min(scores), 0.10)
  expect_gt(scores[p$data$length == 6], scores[p$data$length == 55])
})

test_that("MDSPlotter handles dist and matrix inputs and returns ggplot", {
  d <- stats::dist(iris[, -5])
  p1 <- MDSPlotter(d, iris$Species, name = "Iris MDS")
  p2 <- MDSPlotter(as.matrix(d), iris$Species, showScore = FALSE)
  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_match(p1$labels$subtitle, "H-score =")
  expect_null(p2$labels$subtitle)
})
