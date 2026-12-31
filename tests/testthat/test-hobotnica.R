test_that("Hobotnica returns 1 on perfectly separated groups and 0 on inverted", {
  # 2 clusters of 5 samples each: intra-cluster dist = 1, inter-cluster dist = 10
  n <- 10
  anno <- rep(c("A", "B"), each = 5)
  d_sep <- matrix(10, nrow = n, ncol = n)
  d_sep[1:5, 1:5] <- 1
  d_sep[6:10, 6:10] <- 1
  diag(d_sep) <- 0

  expect_equal(Hobotnica(d_sep, anno), 1.0, tolerance = 1e-12)
  expect_equal(Hobotnica(stats::as.dist(d_sep), anno), 1.0, tolerance = 1e-12)

  # Inverted: intra-cluster dist = 10, inter-cluster dist = 1
  d_inv <- matrix(1, nrow = n, ncol = n)
  d_inv[1:5, 1:5] <- 10
  d_inv[6:10, 6:10] <- 10
  diag(d_inv) <- 0

  expect_equal(Hobotnica(d_inv, anno), 0.0, tolerance = 1e-12)
})

test_that("Hobotnica is invariant to strictly monotone transforms and label encoding", {
  set.seed(123)
  x <- matrix(rnorm(40 * 8), nrow = 40, ncol = 8)
  d <- as.matrix(stats::dist(x))
  anno_chr <- rep(c("ctrl", "treat", "other"), length.out = 40)
  anno_fac <- factor(anno_chr)
  anno_int <- as.integer(anno_fac)

  h_base <- Hobotnica(d, anno_chr)
  expect_equal(Hobotnica(d, anno_fac), h_base, tolerance = 1e-15)
  expect_equal(Hobotnica(d, anno_int), h_base, tolerance = 1e-15)
  expect_equal(Hobotnica(d, list(anno_chr)), h_base, tolerance = 1e-15)
  expect_equal(Hobotnica(d^2 + 3 * d, anno_chr), h_base, tolerance = 1e-15)
  expect_equal(Hobotnica(log1p(d), anno_chr), h_base, tolerance = 1e-15)
})

test_that("Hobotnica handles ties, singleton classes, and precomputed rank matrix", {
  set.seed(7)
  n <- 30
  a <- matrix(sample(1:5, n * n, replace = TRUE), nrow = n, ncol = n)
  d <- (a + t(a)) / 2
  diag(d) <- 0
  anno <- c("singleton", rep("g1", 14), rep("g2", 15))

  rmat <- HobotnicaRankMatrix(d)
  expect_equal(HobotnicaFromRanks(rmat, anno), Hobotnica(d, anno), tolerance = 1e-15)
  expect_equal(diag(rmat), rep(0, n))
})

test_that("Hobotnica warns on non-zero diagonal and validates bad inputs", {
  d <- as.matrix(stats::dist(iris[1:20, -5]))
  anno <- rep(c("a", "b"), each = 10)
  d_nz <- d
  diag(d_nz) <- 5
  expect_warning(h_nz <- Hobotnica(d_nz, anno), "Non-zero diagonal")
  expect_equal(h_nz, Hobotnica(d, anno), tolerance = 1e-15)

  expect_error(Hobotnica(matrix(1:6, 2, 3), c("a", "b")), "square")
  expect_error(Hobotnica(d, anno[-1]), "length")
  expect_error(Hobotnica(d, rep("same", 20)), "two distinct classes")
  expect_error(Hobotnica(d, as.character(seq_len(20))), ">= 2 samples")
})

test_that("HobotnicaPvalue computes right-tail, left-tail, and two-sided p-values", {
  null_vals <- seq(0.45, 0.55, length.out = 99)
  expect_equal(HobotnicaPvalue(0.95, null_vals, "greater"), 1 / 100, tolerance = 1e-12)
  expect_equal(HobotnicaPvalue(0.05, null_vals, "less"), 1 / 100, tolerance = 1e-12)
  expect_equal(HobotnicaPvalue(0.95, null_vals, "two.sided"), 1 / 100, tolerance = 1e-12)
  expect_gt(HobotnicaPvalue(0.50, null_vals, "greater"), 0.4)
})
