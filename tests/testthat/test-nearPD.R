test_that("lotriNearPD with keepDiag=TRUE preserves diagonal", {
  m <- matrix(c(2, 1.9, 1.9, 2), nrow = 2)
  r <- lotriNearPD(m, keepDiag = TRUE)
  expect_equal(diag(r), diag(m))
})

test_that("lotriNearPD with non-symmetric input triggers ensureSymmetry", {
  m <- matrix(c(2, 1.5, 0.5, 2), nrow = 2)
  expect_false(isSymmetric(m))
  r <- lotriNearPD(m) # ensureSymmetry=TRUE by default
  expect_equal(dim(r), c(2L, 2L))
  expect_true(isSymmetric(r))
})

test_that("lotriNearPD with trace=TRUE runs without error", {
  m <- matrix(c(1, 0.9, 0.9, 1), nrow = 2)
  # trace uses REprintf (stderr), not R's message/cat system
  expect_no_error(lotriNearPD(m, trace = TRUE))
})

test_that("lotriNearPD on 0x0 matrix returns 0x0 matrix", {
  m0 <- matrix(numeric(0), nrow = 0, ncol = 0)
  r <- lotriNearPD(m0)
  expect_equal(dim(r), c(0L, 0L))
})

test_that("lotriNearPD(only.values=TRUE) works on already positive-definite input", {
  ## Before the fix the only_values path only assigned the eigenvalues inside
  ## the d(n-1) < Eps clamping branch; an already-PD input skipped it and fell
  ## through to `ret = X` -- an n x n matrix assigned into the length-n result
  ## alias -- aborting with "unknown c++ error".
  pd <- matrix(c(4, 1, 1, 3), 2, 2)
  expect_equal(
    sort(lotriNearPD(pd, only.values = TRUE), decreasing = TRUE),
    sort(eigen(pd, only.values = TRUE)$values, decreasing = TRUE)
  )
  pd3 <- matrix(c(10, 3, 2, 3, 8, 1, 2, 1, 6), 3, 3)
  expect_equal(
    sort(lotriNearPD(pd3, only.values = TRUE), decreasing = TRUE),
    sort(eigen(pd3, only.values = TRUE)$values, decreasing = TRUE)
  )
  ## the non-PD path (clamps small eigenvalues) is unchanged
  npd <- matrix(c(1, 2, 2, 1), 2, 2)
  expect_no_error(lotriNearPD(npd, only.values = TRUE))
})

test_that("test nearPD with same functions as Matrix", {
  # https://github.com/cran/Matrix/blob/65c37738919156f6bbb682a1d8198d715a82a19f/tests/dpo-test.R#L69-L136
  # Testing nearPD() --- this is partly in  ../man/nearPD.Rd :
  if (requireNamespace("Matrix", quietly = TRUE)) {
    # fmt: skip
    pr <- matrix(c(1,     0.477, 0.644, 0.478, 0.651, 0.826,
                   0.477, 1,     0.516, 0.233, 0.682, 0.75,
                   0.644, 0.516, 1,     0.599, 0.581, 0.742,
                   0.478, 0.233, 0.599, 1,     0.741, 0.8,
                   0.651, 0.682, 0.581, 0.741, 1,     0.798,
                   0.826, 0.75,  0.742, 0.8,   0.798, 1),
                 nrow = 6, ncol = 6)

    pr <- 0.5 * (pr + t(pr))

    .npd <- function(x, conv.tol = 1e-7, ...) {
      .ret <- as.matrix(Matrix::nearPD(x, conv.tol = conv.tol, ...)$mat)
      dimnames(.ret) <- NULL
      .ret
    }
    expect_equal(lotriNearPD(pr, conv.tol = 1e-7), .npd(pr))
    expect_equal(lotriNearPD(pr, conv.tol = 1e-7, doDykstra = FALSE), .npd(pr, doDykstra = FALSE))

    dimnames(pr) <- list(letters[1:6], letters[1:6])

    pr2 <- lotriNearPD(pr, conv.tol = 1e-7)

    expect_true(identical(dimnames(pr2), dimnames(pr)))

    expect_false(identical(pr2, pr))
  }
})

test_that("lotriNearPD rescales a posdefified matrix symmetrically", {
  # rank-1 input whose small diagonal is near posd.tol * max eigenvalue, so
  # the posdefify step rescales rows and columns by quite different factors
  x <- matrix(c(1, 1e-4, 1e-4, 1e-8), 2, 2)
  r <- lotriNearPD(x)
  expect_true(isSymmetric(r))
  expect_equal(r[1, 2], 1e-4 / sqrt(2), tolerance = 1e-6)
  if (requireNamespace("Matrix", quietly = TRUE)) {
    expect_equal(r, as.matrix(Matrix::nearPD(x)$mat), ignore_attr = TRUE)
  }
})

test_that("lotriNearPD's posdefify rescale is exactly symmetric", {
  # floating point rounding differs between X[j, i] * D[j] * D[i] and
  # X[i, j] * D[i] * D[j]; with subnormal entries the difference is gross
  x <- 2^-1074 * matrix(c(9, 12, 12, 16), 2, 2)
  r <- lotriNearPD(x, posd.tol = 0.36)
  expect_identical(r, t(r))
  set.seed(42)
  for (k in 1:50) {
    n <- sample(3:8, 1)
    a <- matrix(rnorm(2 * n), 2, n)
    x <- crossprod(a)
    diag(x) <- diag(x) * runif(n, 0.5, 1)
    r <- lotriNearPD(x)
    expect_identical(r, t(r))
  }
})

test_that("lotriNearPD(only.values=TRUE) accepts input with dimnames", {
  ## The C wrapper used to copy the input's dimnames onto the result even
  ## when it was the length-n eigenvalue vector, which errors with
  ## "'dimnames' applied to non-array".
  m <- matrix(c(4, 1, 1, 3), 2, 2, dimnames = list(c("a", "b"), c("a", "b")))
  v <- lotriNearPD(m, only.values = TRUE)
  expect_null(dim(v))
  expect_equal(sort(v, decreasing = TRUE), eigen(m, only.values = TRUE)$values)
  ## the matrix result still carries the dimnames
  expect_equal(dimnames(lotriNearPD(m)), dimnames(m))
})

test_that("lotriNearPD returns positive-definite input unchanged", {
  m <- matrix(c(10, 3, 2, 3, 8, 1, 2, 1, 6), 3, 3)
  expect_equal(lotriNearPD(m), m)
  expect_equal(lotriNearPD(m, keepDiag = TRUE), m)
  expect_equal(lotriNearPD(m, do2eigen = FALSE), m)
  ## PD, but with an eigenvalue below the eig.tol projection threshold: the
  ## fast path must defer to the full algorithm
  e <- eigen(m)
  tiny <- e$vectors %*% diag(c(1, 0.5, 1e-9)) %*% t(e$vectors)
  tiny <- 0.5 * (tiny + t(tiny))
  r <- lotriNearPD(tiny)
  expect_gt(min(eigen(r, only.values = TRUE)$values), 1e-9)
  if (requireNamespace("Matrix", quietly = TRUE)) {
    expect_equal(r, as.matrix(Matrix::nearPD(tiny, conv.tol = 1e-7)$mat), tolerance = 1e-6, ignore_attr = TRUE)
  }
})

test_that("lotriNearPD fast path defers when posd.tol would clamp an eigenvalue", {
  ## with posd.tol above eig.tol, an eigenvalue between the two survives the
  ## projection but is still raised by the posdefify step, so the matrix is
  ## not its own answer
  m <- matrix(c(10, 3, 2, 3, 8, 1, 2, 1, 6), 3, 3)
  e <- eigen(m)
  small <- e$vectors %*% diag(c(1, 0.5, 1e-5)) %*% t(e$vectors)
  small <- 0.5 * (small + t(small))
  r <- lotriNearPD(small, eig.tol = 1e-6, posd.tol = 1e-3)
  expect_false(isTRUE(all.equal(r, small)))
})

test_that("lotriNearPD errors when the algorithm does not converge", {
  npd <- matrix(c(1, 0.9, 0.3, 0.9, 1, 0.9, 0.3, 0.9, 1), 3, 3)
  expect_error(lotriNearPD(npd, maxit = 1L, conv.tol = 1e-15), "nearest PD calculation failed")
})
