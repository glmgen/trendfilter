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
