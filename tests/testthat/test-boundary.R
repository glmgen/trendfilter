set.seed(20261221)
n <- 50L
x <- sort(runif(n, 0, 2 * pi))
y <- sin(x) + 0.3 * rnorm(n)
w <- rpois(n, 3) + 0.5

# max |C theta| for the boundary constraints at each lambda
boundary_violation <- function(fit, side) {
  k <- fit$k
  m <- fit$boundary[[side]]
  if (m == k) return(0)
  D <- as.matrix(dspline::d_mat(m + 1L, fit$x))
  rows <- if (side == "left") seq_len(k - m) else (nrow(D) - k + m + 1L):nrow(D)
  # scale by the size of theta so the tolerance is relative
  max(abs(D[rows, , drop = FALSE] %*% fit$theta)) / max(abs(fit$theta))
}

test_that("boundary arguments are validated and resolved", {
  expect_error(trendfilter(y, x, k = 2L, boundary = "natural"), "odd")
  expect_error(trendfilter(y, x, k = 2L, boundary = 3L), "between 0")
  expect_error(trendfilter(y, x, k = 2L, boundary_left = -1L), "between 0")
  expect_error(trendfilter(y, x, k = 2L, boundary_right = 0.5), "between 0")
  expect_error(trendfilter(y, x, k = 3L, boundary = "free"), "natural")

  f <- trendfilter(y, x, k = 3L, boundary = "natural", nlambda = 5L)
  expect_identical(f$boundary, c(left = 1L, right = 1L))
  f <- trendfilter(y, x, k = 1L, boundary = "natural", nlambda = 5L)
  expect_identical(f$boundary, c(left = 0L, right = 0L))
  f <- trendfilter(y, x, k = 3L, boundary = 1L, boundary_right = 3L,
                   nlambda = 5L)
  expect_identical(f$boundary, c(left = 1L, right = 3L))
})

test_that("no constraint (m = k) is the default and is unchanged", {
  f0 <- trendfilter(y, x, w, nlambda = 10L)
  f1 <- trendfilter(y, x, w, nlambda = 10L, boundary = 2L)
  expect_identical(f0$boundary, c(left = 2L, right = 2L))
  expect_identical(f0$theta, f1$theta)
  expect_identical(f0$lambda, f1$lambda)
})

test_that("constraints hold exactly for every solver", {
  configs <- list(
    list(k = 3L, l = 1L, r = 1L),
    list(k = 3L, l = 0L, r = 3L),
    list(k = 2L, l = 0L, r = 1L),
    list(k = 1L, l = 0L, r = 0L),
    list(k = 4L, l = 4L, r = 2L)
  )
  for (cf in configs) {
    for (solver in c("kalman_filter", "sparse_qr", "sparse_cholesky")) {
      f <- trendfilter(
        y, x, w, k = cf$k, boundary_left = cf$l, boundary_right = cf$r,
        nlambda = 8L, lambda_min_ratio = 1e-3,
        control = trendfilter_control_list(linear_solver = solver)
      )
      expect_lt(boundary_violation(f, "left"), 1e-8)
      expect_lt(boundary_violation(f, "right"), 1e-8)
    }
  }
})

test_that("solvers agree with constraints", {
  fits <- lapply(c("kalman_filter", "sparse_qr", "sparse_cholesky"), function(s) {
    trendfilter(
      y, x, w, k = 3L, boundary = "natural", nlambda = 8L,
      lambda_min_ratio = 1e-3,
      control = trendfilter_control_list(linear_solver = s, tolerance = 1e-7)
    )
  })
  expect_equal(fits[[1]]$theta, fits[[2]]$theta, tolerance = 1e-3)
  expect_equal(fits[[1]]$theta, fits[[3]]$theta, tolerance = 1e-3)
})

test_that("the largest lambda gives the constrained polynomial fit", {
  f <- trendfilter(y, x, w, k = 3L, boundary_left = 0L, nlambda = 5L,
                   control = trendfilter_control_list(tolerance = 1e-7))
  # with a constant left piece, the only polynomial that fits is a constant
  expect_equal(f$theta[, 1], rep(weighted.mean(y, w), n), tolerance = 1e-4)

  f <- trendfilter(y, x, w, k = 3L, boundary = "natural", nlambda = 5L,
                   control = trendfilter_control_list(tolerance = 1e-7))
  lin <- fitted(lm(y ~ x, weights = w))
  expect_equal(f$theta[, 1], unname(lin), tolerance = 1e-4)
  # and it is the smallest lambda that does
  expect_gt(max(abs(f$theta[, 2] - lin)), 1e-6)
})

test_that("constraints reduce the degrees of freedom", {
  f0 <- trendfilter(y, x, w, k = 3L, nlambda = 8L)
  f1 <- trendfilter(y, x, w, k = 3L, boundary = "natural", nlambda = 8L)
  expect_true(all(f1$dof >= 2L))
  expect_equal(f1$dof[1], 2L)
  expect_lt(f1$dof[8], f0$dof[8] + 1L)
})

test_that("predictions beyond the data obey the constraints", {
  f <- trendfilter(y, x, w, k = 3L, boundary = "natural", nlambda = 8L)
  xl <- seq(-5, min(x) - 0.1, length.out = 7)
  xr <- seq(max(x) + 0.1, 15, length.out = 7)
  pl <- predict(f, xl)
  pr <- predict(f, xr)
  expect_identical(dim(pl), c(7L, 8L))
  # linear on both sides
  expect_lt(max(abs(apply(pl, 2, function(v) resid(lm(v ~ xl))))), 1e-8)
  expect_lt(max(abs(apply(pr, 2, function(v) resid(lm(v ~ xr))))), 1e-8)
  # continuous with the fit at the boundary, and inside unchanged
  expect_equal(predict(f, min(x) - 1e-9), f$theta[1, ], tolerance = 1e-6)
  expect_equal(predict(f, max(x) + 1e-9), f$theta[n, ], tolerance = 1e-6)
  expect_equal(predict(f, x), f$theta)

  # constant on the left only, unconstrained (quadratic) on the right
  f <- trendfilter(y, x, w, k = 2L, boundary_left = 0L, nlambda = 5L)
  pl <- predict(f, c(-10, -1, min(x)))
  expect_lt(max(abs(sweep(pl, 2, pl[3, ]))), 1e-8)
  xr <- max(x) + 1:5
  pr <- predict(f, xr)
  expect_lt(max(abs(apply(pr, 2, function(v) resid(lm(v ~ poly(xr, 2)))))), 1e-8)
  # without constraints, extrapolation continues the degree k polynomial
  f <- trendfilter(y, x, w, k = 2L, nlambda = 5L)
  expect_equal(
    predict(f, -1:-3),
    apply(f$theta, 2, function(th) dspline::dspline_interp(th, 2L, x, -1:-3)),
    tolerance = 1e-8
  )
})

test_that("cv_trendfilter passes boundary constraints along", {
  cv <- cv_trendfilter(y, x, k = 3L, boundary = "natural", nlambda = 8L)
  expect_identical(cv$full_fit$boundary, c(left = 1L, right = 1L))
  cv <- cv_trendfilter(y, x, k = 2L, boundary_right = 0L, nlambda = 8L)
  expect_identical(cv$full_fit$boundary, c(left = 2L, right = 0L))
})

test_that("constrained fits use sparse Cholesky in place of the Kalman filter", {
  fk <- trendfilter(y, x, w, k = 3L, boundary = "natural", nlambda = 6L)
  fc <- trendfilter(
    y, x, w, k = 3L, boundary = "natural", nlambda = 6L,
    control = trendfilter_control_list(linear_solver = "sparse_cholesky")
  )
  expect_identical(fk$theta, fc$theta)
  # unconstrained fits still use the Kalman filter
  fk <- trendfilter(y, x, w, k = 3L, nlambda = 6L)
  fc <- trendfilter(
    y, x, w, k = 3L, nlambda = 6L,
    control = trendfilter_control_list(linear_solver = "sparse_cholesky")
  )
  expect_false(identical(fk$theta, fc$theta))
})

test_that("constraining both ends needs non-overlapping boundary pieces", {
  expect_error(trendfilter(y[1:7], x[1:7], k = 3L, boundary = 1L), "at least")
  f <- trendfilter(y[1:8], x[1:8], k = 3L, boundary = 1L, nlambda = 4L)
  expect_lt(boundary_violation(f, "left"), 1e-8)
  expect_lt(boundary_violation(f, "right"), 1e-8)
  # one side only is fine with fewer
  expect_no_error(
    trendfilter(y[1:6], x[1:6], k = 3L, boundary_left = 1L, nlambda = 4L)
  )
})
