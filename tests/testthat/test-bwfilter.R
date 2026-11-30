bw_dense <- function(y, x, w, k, lam) {
  n <- length(y)
  wsc <- w / sum(w)
  xsc <- (x - min(x)) / diff(range(x)) * n
  D <- as.matrix(dspline::d_mat(k + 1, xsc, tf_weighting = TRUE))
  W <- diag(wsc)
  A <- W + 2 * lam * crossprod(D)
  list(theta = drop(solve(A, W %*% y)), dof = sum(diag(solve(A, W))))
}

set.seed(12345)
n <- 50L
x_even <- 1:n
x_uneven <- sort(runif(n, 0, 10))
y <- sin(x_even / 5) + rnorm(n, sd = .3)
w <- rpois(n, 4) + 1
lam <- c(5, .5, .05)

test_that("bwfilter matches the closed-form solution for all solvers", {
  for (k in 0:3) {
    for (x in list(x_even, x_uneven)) {
      for (s in c("kalman_filter", "sparse_qr", "sparse_cholesky")) {
        fit <- bwfilter(
          y, x, w,
          k = k, lambda = lam, standardize = FALSE, compute_dof = TRUE,
          control = bwfilter_control_list(linear_solver = s)
        )
        for (i in seq_along(lam)) {
          r <- bw_dense(y, x, w, k, lam[i])
          expect_equal(fit$theta[, i], r$theta, tolerance = 1e-5)
          expect_equal(fit$dof[i], r$dof, tolerance = 1e-5)
        }
      }
    }
  }
})

test_that("standardization does not change the fit", {
  f1 <- bwfilter(y, lambda = lam, standardize = TRUE)
  f2 <- bwfilter(y, lambda = lam, standardize = FALSE)
  expect_equal(f1$theta, f2$theta, tolerance = 1e-8)
})

test_that("default path starts at the polynomial fit, then bw_lambda_max()", {
  no_stop <- bwfilter_control_list(devmax = 1, fdev = 0)
  for (k in 0:3) {
    fit <- bwfilter(y, x_uneven, w, k = k, compute_dof = TRUE, control = no_stop)
    expect_length(fit$lambda, 50L)
    expect_identical(fit$lambda[1], Inf)
    # lambda = Inf is the weighted least squares polynomial fit
    pfit <- if (k == 0) {
      rep(weighted.mean(y, w), n)
    } else {
      fitted(lm(y ~ poly(x_uneven, k), weights = w))
    }
    expect_equal(fit$theta[, 1], unname(pfit))
    expect_equal(fit$dof[1], k + 1)
    expect_equal(fit$objective[1], 0.5 * sum(w / sum(w) * (fit$theta[, 1] - y)^2) / var(y))
    lmax <- bw_lambda_max(n, k)
    expect_equal(fit$lambda[2], lmax)
    expect_equal(fit$lambda[50], 0.008 / (n * 4^(k + 1)))
    expect_false(is.unsorted(fit$dof))
    # about one more degree of freedom than the polynomial fit
    expect_gt(fit$dof[2], k + 1.5)
    expect_lt(fit$dof[2], k + 2.5)
    expect_gt(fit$dof[50], 0.85 * n)
  }
})

test_that("bw_lambda_max() is the smaller of the formula and the solver cap", {
  expect_equal(bw_lambda_max(50, 3), (0.15 + 0.4 / 16) * 50^7 / (2.5 * pi)^8)
  expect_equal(bw_lambda_max(50, 0), 0.55 * 50 / pi^2)
  expect_equal(bw_lambda_max(5000, 3), 1e16 / (2 * 5000 * 4^4))
  expect_equal(bw_lambda_max(5000, 3, "sparse_qr"), 1e12 / (2 * 5000 * 4^4))
  # the default lambda_max depends on the solver once the cap binds
  # (n = 5000, k = 1: the cap binds for Cholesky but not the Kalman filter)
  n_big <- 5000L
  y_big <- sin(1:n_big / 500) + rnorm(n_big, sd = .3)
  chol <- bwfilter_control_list(linear_solver = "sparse_cholesky")
  lam_kf <- bwfilter(y_big, nlambda = 2L)$lambda[2]
  lam_chol <- bwfilter(y_big, nlambda = 2L, control = chol)$lambda[2]
  expect_equal(lam_kf, 0.25 * n_big^3 / (1.5 * pi)^4)
  expect_equal(lam_chol, 1e12 / (2 * n_big * 4^2))
  expect_equal(lam_chol, bw_lambda_max(n_big, 1, "sparse_cholesky"))
})

test_that("prediction handles lambda = Inf and interpolates in log(lambda)", {
  fit <- bwfilter(y, k = 2)
  p <- predict(fit, lambda = c(Inf, fit$lambda[2], fit$lambda[5]))
  expect_equal(p, fit$theta[, c(1, 2, 5)])
  # between Inf and lambda[2], weight lambda[2] / lambda on the second fit
  p <- predict(fit, lambda = 4 * fit$lambda[2])
  expect_equal(p, 0.75 * fit$theta[, 1] + 0.25 * fit$theta[, 2])
  mid <- sqrt(fit$lambda[30] * fit$lambda[31])
  expect_equal(
    predict(fit, lambda = mid),
    (fit$theta[, 30] + fit$theta[, 31]) / 2
  )
  expect_no_warning(predict(fit))
})

test_that("lambda = 0 interpolates and nlambda = 1 works", {
  fit <- bwfilter(y, lambda = 0, compute_dof = TRUE)
  expect_equal(fit$theta, y)
  expect_equal(fit$dof, n)
  expect_null(bwfilter(y, lambda = 0)$dof)
  fit <- bwfilter(
    y,
    k = 1, lambda_min_ratio = 1e-4,
    control = bwfilter_control_list(devmax = 1, fdev = 0)
  )
  expect_equal(fit$lambda[50] / fit$lambda[2], 1e-4)
  expect_identical(bwfilter(y, nlambda = 1L)$lambda, Inf)
  # default k = 1
  expect_identical(bwfilter(y, nlambda = 2L)$lambda, c(Inf, bw_lambda_max(n, 1)))
  expect_error(bwfilter(y, nlambda = 0L))
  # Inf may also be supplied by the user
  fit <- bwfilter(y, lambda = c(1, Inf))
  expect_equal(fit$lambda, c(Inf, 1))
})

test_that("unsorted x is handled and zero weights are allowed", {
  ord <- sample(n)
  f1 <- bwfilter(y, x_uneven, w, lambda = lam)
  f2 <- bwfilter(y[ord], x_uneven[ord], w[ord], lambda = lam)
  expect_equal(f1$theta, f2$theta)

  w0 <- w
  w0[c(1, 3, 20, n)] <- 0
  # zero weights in the diffuse phase of the Kalman filter (first k + 1
  # observations) matter for uneven x, where each step's transition differs
  for (k in 0:3) {
    for (x in list(x_even, x_uneven)) {
      for (s in c("kalman_filter", "sparse_qr", "sparse_cholesky")) {
        fit <- bwfilter(
          y, x, w0,
          k = k, lambda = lam, standardize = FALSE, compute_dof = TRUE,
          control = bwfilter_control_list(linear_solver = s)
        )
        for (i in seq_along(lam)) {
          r <- bw_dense(y, x, w0, k, lam[i])
          expect_equal(fit$theta[, i], r$theta, tolerance = 1e-6)
          expect_equal(fit$dof[i], r$dof, tolerance = 1e-6)
        }
      }
    }
  }
  # default lambda sequence is valid with zero weights
  fit0 <- bwfilter(y, weights = w0)
  expect_identical(fit0$lambda[1], Inf)
  expect_true(all(is.finite(fit0$lambda[-1]) & fit0$lambda[-1] > 0))
  expect_false(anyNA(fit0$theta))
  # only the lambda sequence matters here, so skip most ADMM iterations
  short <- trendfilter_control_list(admm_control = admm_control_list(max_iter = 10L))
  lam0 <- trendfilter(y, weights = w0, nlambda = 2L, control = short)$lambda
  expect_true(all(is.finite(lam0) & lam0 > 0))
})

test_that("exactly k + 1 positive weights gives the interpolating polynomial", {
  wk <- rep(0, n)
  wk[c(30, 31, n)] <- 1 # leading zeros, a gap, no trailing zeros
  xs <- x_uneven
  yk <- 1 + xs / 10 - (xs / 30)^2
  for (s in c("kalman_filter", "sparse_qr", "sparse_cholesky")) {
    fit <- bwfilter(
      yk, xs, wk, k = 2, compute_dof = TRUE,
      control = bwfilter_control_list(linear_solver = s)
    )
    # extrapolating from 3 points is badly conditioned: QR and Cholesky
    # lose some accuracy, the Kalman filter does not
    tol <- if (s == "kalman_filter") 1e-8 else 1e-2
    expect_equal(fit$theta, matrix(yk, n, length(fit$lambda)), tolerance = tol)
    expect_equal(fit$dof, rep(3, length(fit$lambda)), tolerance = 1e-6)
  }
})

test_that("bwfilter objects work with trendfilter methods", {
  fit <- bwfilter(y, lambda = lam)
  expect_s3_class(fit, c("bwfilter", "trendfilter"))
  expect_equal(dim(predict(fit, newx = c(2.5, 10.1))), c(2L, 3L))
  expect_s3_class(plot(fit), "ggplot")
})

test_that("bwfilter argument checks", {
  expect_error(bwfilter(y, k = n - 1L))
  expect_error(bwfilter(y, x = c(1, 1:(n - 1))))
  expect_error(bwfilter(y, weights = c(rep(0, n - 1), 1), k = 1), "positive weight")
  expect_error(bwfilter(y, weights = rep(0, n)), "positive weight")
  expect_error(bwfilter(y, control = trendfilter_control_list()))
  expect_error(bwfilter_control_list(linear_solver = "foo"))
})

test_that("Kalman filter handles zero weights in the diffuse initialization", {
  w0 <- rep(1, n)
  w0[1:2] <- 0
  # the NaNs appeared in the first linear solve, so a few iterations suffice
  short <- trendfilter_control_list(admm_control = admm_control_list(max_iter = 10L))
  fit <- trendfilter(y, weights = w0, k = 2, lambda = c(1, .1), control = short)
  expect_false(anyNA(fit$theta))
})

test_that("Kalman filter solves the ADMM system exactly with zero weights", {
  # (W + rho D'D) theta = W y + rho D'c, with c != 0 as inside ADMM
  set.seed(1)
  m <- 40
  xs <- list(1:m, sort(runif(m, 0, 40)))
  for (k in 1:3) {
    for (x in xs) {
      D <- as.matrix(dspline::d_mat(k, x, tf_weighting = FALSE))
      for (z in list(integer(0), 1, 1:2, 20, c(m - 1, m))) {
        yy <- sin(x) + rnorm(m, sd = .2)
        ww <- runif(m, .5, 2)
        ww[z] <- 0
        cc <- rnorm(m - k)
        ref <- solve(diag(ww) + 3 * crossprod(D), ww * yy + 3 * crossprod(D, cc))
        kf <- linear_single_solve_test(2L, yy, ww, x, 3, cc)
        expect_equal(kf, drop(ref), tolerance = 1e-8)
      }
    }
  }
})

test_that("Kalman filter is exact for polynomials with a large first gap", {
  # A large first gap makes the last coefficient of D's first row tiny. The
  # diffuse initialization used to apply that row k times, lose the diffuse
  # variance below tolerance, and never finish. Polynomials of degree k - 1
  # are in the null space of D, so with c = 0 the solution is y for any rho,
  # even where QR and Cholesky lose all accuracy.
  m <- 50
  x <- c(0, seq(8, 50, length.out = m - 1))
  for (k in 3:5) {
    yy <- drop(poly(x, k - 1) %*% seq_len(k - 1)) + 1
    for (rho in c(1e-4, 1, 1e4, 1e8)) {
      kf <- linear_single_solve_test(2L, yy, rep(1 / m, m), x, rho, double(m - k))
      expect_equal(kf, yy, tolerance = 1e-8)
    }
    # and agrees with a well-conditioned dense solve otherwise
    D <- as.matrix(dspline::d_mat(k, x, tf_weighting = FALSE))
    yy <- sin(x / 5)
    cc <- rnorm(m - k)
    ref <- solve(diag(m) / m + 1e-4 * crossprod(D), yy / m + 1e-4 * crossprod(D, cc))
    kf <- linear_single_solve_test(2L, yy, rep(1 / m, m), x, 1e-4, cc)
    expect_equal(kf, drop(ref), tolerance = 1e-8)
  }
})

test_that("Kalman filter is exact with many leading zero weights", {
  # The exact diffuse initialization used to run through all leading zeros,
  # and its covariances grew polynomially, losing precision (errors of order
  # 1 after ~30 zeros with k = 4). Now they are skipped and back-filled.
  m <- 60
  for (x in list(1:m, sort(runif(m, 0, m)))) {
    for (k in 3:4) {
      for (start in c(1, 21, 41)) {
        ww <- rep(0, m)
        ww[start + 0:(k - 1)] <- 1 / k
        yy <- 1 + x / 10 - (x / 30)^2
        kf <- linear_single_solve_test(2L, yy, ww, x, 1, double(m - k))
        expect_equal(kf, yy, tolerance = 1e-8)
      }
    }
  }
})

test_that("ADMM with the Kalman filter matches sparse QR (repeated solves)", {
  w0 <- w
  w0[c(1, 3, 20, n)] <- 0
  ctl <- function(s) {
    trendfilter_control_list(
      admm_control = admm_control_list(linear_solver = s, tolerance = 1e-10)
    )
  }
  for (ww in list(w, w0)) {
    f_kf <- trendfilter(y, weights = ww, k = 2, nlambda = 10, control = ctl("kalman_filter"))
    f_qr <- trendfilter(y, weights = ww, k = 2, nlambda = 10, control = ctl("sparse_qr"))
    expect_equal(f_kf$theta, f_qr$theta, tolerance = 1e-8)
    expect_true(all(f_kf$iters < 1e4))
  }
})

test_that("default path stops early as in glmnet, user lambda does not", {
  fit <- bwfilter(y, k = 3)
  nfit <- length(fit$lambda)
  expect_lt(nfit, 50L)
  expect_gte(nfit, 5L)
  expect_equal(ncol(fit$theta), nfit)
  expect_length(fit$objective, nfit)
  expect_length(fit$dev_ratio, nfit)
  expect_false(is.unsorted(fit$dev_ratio))
  # stopped by one of the two rules, and not before
  dr <- fit$dev_ratio
  expect_true(dr[nfit] > 0.999 || dr[nfit] - dr[nfit - 1] < 1e-5 * dr[nfit])
  expect_true(all(dr[-nfit] <= 0.999))
  # dev_ratio is the weighted fraction of deviance explained
  expect_equal(
    fit$dev_ratio[3],
    1 - sum((y - fit$theta[, 3])^2) / sum((y - mean(y))^2)
  )
  # a stricter devmax stops sooner; mnlam is respected
  fit2 <- bwfilter(y, k = 3, control = bwfilter_control_list(devmax = 0.9))
  expect_lt(length(fit2$lambda), nfit)
  fit3 <- bwfilter(
    y,
    k = 3, control = bwfilter_control_list(devmax = 0, mnlam = 7)
  )
  expect_length(fit3$lambda, 7L)
  # no early stopping for a user-supplied lambda
  fit4 <- bwfilter(y, k = 3, lambda = bwfilter(
    y,
    k = 3, control = bwfilter_control_list(devmax = 1, fdev = 0)
  )$lambda)
  expect_length(fit4$lambda, 50L)
  expect_no_warning(bwfilter(y, k = 3))
})
