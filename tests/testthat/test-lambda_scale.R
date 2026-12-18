# `trendfilter()` standardizes x and y before calling C++, but `lambda` and
# `objective` refer to the problem on the original scale:
#   1/2 sum_i w_i (y_i - theta_i)^2 + lambda ||D^(k+1) theta||_1, sum(w) = 1.

set.seed(101)
n_ls <- 60L
x_ls <- 3 + cumsum(runif(n_ls, .3, 1.1))
y_ls <- 100 + 20 * sin(x_ls / 6) + rnorm(n_ls, sd = 4)
w_ls <- runif(n_ls, .5, 2)
tight <- function(solver = "kalman_filter") {
  trendfilter_control_list(
    tolerance = 1e-10,
    max_iter = 1e5,
    linear_solver = solver
  )
}

primal <- function(theta, lambda, y, x, w, k) {
  Dth <- dspline::d_mat_mult(theta, k + 1, x, tf_weighting = TRUE)
  .5 * sum(w / sum(w) * (y - theta)^2) + lambda * sum(abs(Dth))
}

# Checks the optimality conditions without using any of our C++ code: there
# must be a dual variable u with D'u = w * (y - theta), |u| <= lambda, and
# u'D theta = lambda ||D theta||_1. At any other lambda (or on any other
# scale) they fail.
expect_optimal <- function(theta, lambda, y, x, w, k, tol = 1e-4) {
  D <- as.matrix(dspline::d_mat(k + 1, x, tf_weighting = TRUE))
  r <- w / sum(w) * (y - theta)
  u <- qr.solve(t(D), r)
  Dth <- drop(D %*% theta)
  expect_lt(max(abs(crossprod(D, u) - r)), 1e-6 * max(abs(r)))
  expect_lte(max(abs(u)), lambda * (1 + tol))
  expect_equal(sum(u * Dth), lambda * sum(abs(Dth)), tolerance = tol)
}

test_that("fits are optimal for the problem on the original scale", {
  for (k in 0:3) {
    solvers <- if (k < 2) "kalman_filter" else c("kalman_filter", "sparse_qr")
    for (s in solvers) {
      fit <- trendfilter(
        y_ls, x_ls, w_ls, k,
        nlambda = 5L, lambda_min_ratio = 1e-3, control = tight(s)
      )
      # lambda[1] is lambda_max, where D theta = 0
      for (j in 2:5) {
        expect_optimal(fit$theta[, j], fit$lambda[j], y_ls, x_ls, w_ls, k)
      }
      obj <- vapply(1:5, function(j) {
        primal(fit$theta[, j], fit$lambda[j], y_ls, x_ls, w_ls, k)
      }, double(1))
      expect_equal(fit$objective, obj, tolerance = 1e-6)
    }
  }
})

test_that("a supplied lambda is used as is, on the original scale", {
  for (k in 0:3) {
    lmax <- get_lambda_max(x_ls, y_ls, w_ls / sum(w_ls), k)
    # deliberately not log-spaced: these used to be replaced by a log-spaced
    # sequence with the same endpoints
    lam <- lmax * c(.01, .5, .4)
    fit <- trendfilter(y_ls, x_ls, w_ls, k, lambda = lam, control = tight())
    expect_identical(fit$lambda, sort(lam, decreasing = TRUE))
    for (j in 1:3) {
      expect_optimal(fit$theta[, j], fit$lambda[j], y_ls, x_ls, w_ls, k)
    }
  }
  fit <- trendfilter(y_ls, x_ls, k = 1L, lambda = c(1, 0), control = tight())
  expect_identical(fit$lambda, c(1, 0))
  expect_equal(fit$theta[, 2], y_ls)
})

test_that("lambda_max and lambda_min are on the original scale", {
  for (k in 0:3) {
    lmax <- get_lambda_max(x_ls, y_ls, w_ls / sum(w_ls), k)
    short <- trendfilter_control_list(max_iter = 2L)
    fit <- trendfilter(y_ls, x_ls, w_ls, k, nlambda = 4L, control = short)
    expect_equal(fit$lambda, lmax * 10^(-5 * (0:3) / 3), tolerance = 1e-6)
    fit <- trendfilter(
      y_ls, x_ls, w_ls, k,
      nlambda = 3L, lambda_max = 4, lambda_min = .04, control = short
    )
    expect_equal(fit$lambda, c(4, .4, .04))

    # the smallest lambda giving a polynomial fit
    fit <- trendfilter(
      y_ls, x_ls, w_ls, k,
      lambda = lmax * c(1.001, .98), control = tight()
    )
    poly_fit <- project_polynomials(x_ls, y_ls, w_ls, k)
    expect_equal(fit$theta[, 1], poly_fit, tolerance = 1e-6)
    expect_gt(max(abs(fit$theta[, 2] - poly_fit)), 1e-3)
  }
})

test_that("C++ gives the same fit on the original and standardized data", {
  w <- w_ls / sum(w_ls)
  ys <- sd(y_ls)
  xs <- diff(range(x_ls)) / n_ls
  cpp <- function(x, y, lambda, k) {
    admm_lambda_seq(
      x, y, w, k, lambda, length(lambda), max(lambda), min(lambda), 1e-5,
      1e5, 1, 1e-10, if (k == 1) 0L else 2L, sqrt(.Machine$double.eps)
    )
  }
  for (k in 0:3) {
    lam <- get_lambda_max(x_ls, y_ls, w, k) * c(.5, .1)
    raw <- cpp(x_ls, y_ls, lam, k)
    std <- cpp(
      (x_ls - x_ls[1]) / xs, (y_ls - mean(y_ls)) / ys, lam / (ys * xs^k), k
    )
    fit <- trendfilter(y_ls, x_ls, w_ls, k, lambda = lam, control = tight())
    expect_equal(raw$theta, std$theta * ys + mean(y_ls), tolerance = 1e-5)
    expect_equal(raw$theta, fit$theta, tolerance = 1e-5)
    expect_equal(raw$tf_objective, fit$objective, tolerance = 1e-5)
    if (k > 0) {
      Dk <- apply(fit$theta, 2, dspline::d_mat_mult, k = k, xd = x_ls)
      expect_equal(fit$alpha, Dk, tolerance = 1e-5)
    }
  }
})

test_that("lambda scales with x and y, and predict() follows", {
  a <- 1e-3
  b <- 50
  for (k in 0:3) {
    f1 <- trendfilter(y_ls, x_ls, w_ls, k, nlambda = 5L)
    f2 <- trendfilter(a * y_ls - 7, b * x_ls + 2, w_ls, k, nlambda = 5L)
    expect_equal(f2$lambda, f1$lambda * a * b^k)
    expect_equal(f2$theta, f1$theta * a - 7)
    expect_equal(f2$objective, f1$objective * a^2)

    # between grid points in both x and lambda
    newx <- c(10.1, 20.2, 30.3)
    lam <- (f1$lambda[-1] + f1$lambda[-5]) / 2
    p1 <- predict(f1, newx, lam)
    expect_equal(predict(f2, b * newx + 2, lam * a * b^k), p1 * a - 7)
    expect_equal(predict(f1, lambda = f1$lambda[3]), f1$theta[, 3])
    expect_equal(predict(f1, newx[2], lam), p1[2, ])
  }
})

test_that("predict() is linear in lambda between nearby original values", {
  lam <- get_lambda_max(x_ls, y_ls, w_ls / sum(w_ls), 2) * c(.101, .1)
  fit <- trendfilter(y_ls, x_ls, w_ls, 2, lambda = lam, control = tight())
  mid <- mean(lam)
  direct <- trendfilter(y_ls, x_ls, w_ls, 2, lambda = mid, control = tight())
  expect_equal(predict(fit, lambda = mid), direct$theta, tolerance = 1e-5)
})

test_that("cv_trendfilter() uses lambda on the original scale", {
  a <- 1e-6
  b <- 50
  k <- 1L
  cv1 <- cv_trendfilter(y_ls, x_ls, w_ls, k, nlambda = 8L)
  cv2 <- cv_trendfilter(a * y_ls, b * x_ls, w_ls, k, nlambda = 8L)
  expect_identical(cv1$lambda, cv1$full_fit$lambda)
  for (nm in c("lambda", "lambda_min", "lambda_1se")) {
    expect_equal(cv2[[nm]], cv1[[nm]] * a * b^k)
  }
  expect_equal(cv2$cv_scores, cv1$cv_scores * a^2)
  expect_equal(predict(cv2, b * 20), predict(cv1, 20) * a)

  # tiny lambda values are still matched to the right rows
  s1 <- summary(cv1)$table
  s2 <- summary(cv2)$table
  expect_equal(nrow(s2), 4L)
  expect_equal(s2$index, s1$index)

  # every fold solves the original-scale problem at the same lambda
  lam <- cv1$lambda[c(6, 4, 3)]
  ctl <- tight()
  cv <- cv_trendfilter(
    y_ls, x_ls, w_ls, k, nfolds = 3L, lambda = lam, control = ctl
  )
  expect_identical(cv$lambda, sort(lam, decreasing = TRUE))
  fold <- c(0, rep_len(1:3, n_ls - 2), 0)
  scores <- sapply(1:3, function(f) {
    tr <- fold != f
    fit <- trendfilter(
      y_ls[tr], x_ls[tr], w_ls[tr], k, lambda = lam, control = ctl
    )
    for (j in 1:3) {
      expect_optimal(
        fit$theta[, j], cv$lambda[j], y_ls[tr], x_ls[tr], w_ls[tr], k
      )
    }
    colMeans((y_ls[!tr] - predict(fit, x_ls[!tr]))^2)
  })
  expect_equal(cv$cv_scores, rowMeans(scores))
})
