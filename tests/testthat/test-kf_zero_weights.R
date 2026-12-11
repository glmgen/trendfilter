set.seed(12345)
n_zw <- 50L
y_zw <- sin(1:n_zw / 5) + rnorm(n_zw, sd = .3)
w_zw <- rpois(n_zw, 4) + 1
w0_zw <- w_zw
w0_zw[c(1, 3, 20, n_zw)] <- 0
# only the lambda sequence or the first solves matter in some checks below
short_admm <- trendfilter_control_list(
  admm_control = admm_control_list(max_iter = 10L)
)

test_that("default lambda sequence is valid with zero weights", {
  lam0 <- trendfilter(y_zw, weights = w0_zw, nlambda = 2L, control = short_admm)$lambda
  expect_true(all(is.finite(lam0) & lam0 > 0))
})

test_that("Kalman filter handles zero weights in the diffuse initialization", {
  w0 <- rep(1, n_zw)
  w0[1:2] <- 0
  # the NaNs appeared in the first linear solve, so a few iterations suffice
  fit <- trendfilter(y_zw, weights = w0, k = 2, lambda = c(1, .1), control = short_admm)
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

test_that("ADMM with the Kalman filter matches sparse QR (repeated solves)", {
  ctl <- function(s) {
    trendfilter_control_list(
      admm_control = admm_control_list(linear_solver = s, tolerance = 1e-10)
    )
  }
  for (ww in list(w_zw, w0_zw)) {
    f_kf <- trendfilter(y_zw, weights = ww, k = 2, nlambda = 10, control = ctl("kalman_filter"))
    f_qr <- trendfilter(y_zw, weights = ww, k = 2, nlambda = 10, control = ctl("sparse_qr"))
    expect_equal(f_kf$theta, f_qr$theta, tolerance = 1e-8)
    expect_true(all(f_kf$iters < 1e4))
  }
})
