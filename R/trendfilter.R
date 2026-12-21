#' Estimate the trendfilter
#'
#' @description
#' Given observations \eqn{y} at locations \eqn{x} the trendfilter
#' estimates the regression function \eqn{\theta(x) = E[Y\ |\ X = x]} by
#' by minimizing the smoothness-penalized negative log-likelihood
#' of the form:
#'
#' \deqn{\hat{\theta} = \arg\min_{\theta} \frac{1}{2} \sum_{i=1}^n w_i (y_i -
#'   \theta_i)^2 + \lambda\Vert \mathbb{D}_n^{(k+1)}\theta\Vert_1, }
#'
#' where the weights \eqn{w_i} are rescaled to sum to 1 (so \eqn{w_i = 1/n} by
#' default), \eqn{\lambda} controls the balance between the fit to the data and the
#' amount of smoothness, and \eqn{\mathbb{D}_n^{(k+1)}} is the \eqn{(k+1)}-th order
#' discrete derivative matrix (a function of \eqn{x}).
#
# For numerical stability, `x` and `y` are standardized internally, but
# `lambda` (whether supplied or returned) always refers to the problem above,
# on the scale of the original `x` and `y`. So, multiplying `y` by \eqn{a > 0}
# multiplies the default `lambda` sequence by \eqn{a}, while multiplying `x`
# by \eqn{a > 0} multiplies it by \eqn{a^k}.
#'
#' @param y vector of observations of length `n`
#' @param x vector of positions at which the `y` have been observed, defaults
#'   to `1:n`. These should be in increasing order, but will be sorted if
#'   necessary.
#' @param weights vector of nonnegative weights for the observations, defaults
#'   to `rep(1, n)`. At least `k + 1` must be positive. Observations with zero
#'   weight do not affect the fit, but the estimate is still returned there.
#'   Note that internally, these are rescaled to sum to 1.
#' @param k Integer. Degree of the piecewise polynomial curve to be
#'   estimated. For example, `k = 0` corresponds to a piecewise constant
#'   curve.
# @param family [REMOVED] Character or function. Specifies the loss function
#   to use. Valid options are:
#   * `"gaussian"` - least squares loss (the default),
#   * `"binomial"` - logistic loss (classification),
#   * `"poisson"`  - Poisson loss for count data
#
#   For any other type, a valid [stats::family()] object may be passed. Note
#   that these will generally be much slower to estimate than the built-in
#   options passed as strings. So for example, `family = "gaussian"` and
#   `family = gaussian()` will produce the same results, but the first
#   will be much faster.character.
#' @param nlambda Integer. Number of lambda values to use in the sequence.
#' @param lambda Vector. A user supplied sequence of tuning parameters which
#'   determines the balance between data fidelity and smoothness of the
#'   estimated curve; larger `lambda` results in a smoother estimate. The
#'   default, `NULL` results in an automatic computation based on `nlambda`,
#'   the largest value of `lambda` that would result in a maximally smooth
#'   estimate, and `lambda_min_ratio`. Supplying a value of `lambda` overrides
#'   this behaviour. It is likely better to supply a
#'   decreasing sequence of `lambda` values than a single (small) value. If
#'   supplied, the user-defined `lambda` sequence is automatically sorted in
#'   decreasing order. All values of `lambda` are on the scale of the original
#'   `x` and `y`, see the Description.
#' @param lambda_max Optional value for the largest `lambda` to use.
#' @param lambda_min Optional value for the smallest `lambda` to use (> 0).
#' @param lambda_min_ratio If neither `lambda` nor `lambda_min` is specified,
#'   `lambda_min = lambda_max * lambda_min_ratio`.
#'   A very small value will lead to the solution `theta = y` (for the Gaussian
#'   loss). This argument has no effect if there is a user-defined `lambda`
#'   sequence.
#' @param boundary,boundary_left,boundary_right Boundary constraints. Near
#'   each end of the data, the estimate is a single polynomial of degree `k`
#'   through the first (or last) `k + 1` observations (there are no knots
#'   there). Setting a value `m` with `0 <= m < k` constrains this piece to
#'   have degree `m` (so `m = 0` makes it constant and `m = 1` linear), while
#'   `m = k`, the default, imposes no constraint. Predictions beyond the range
#'   of `x` (see [predict.trendfilter()]) continue this polynomial, so they obey
#'   the same constraint. Alternatively, `"natural"` mimics natural splines:
#'   a natural spline of odd degree `k = 2m - 1` is a polynomial of degree
#'   `m - 1` beyond its boundary knots, so `"natural"` requires an odd `k` and
#'   is the same as `(k - 1) / 2`: constant for `k = 1`, linear for `k = 3`.
#'   `boundary` sets both ends, while `boundary_left` (smallest `x`) and
#'   `boundary_right` (largest `x`) override it at one end. Constraints are
#'   imposed exactly, by eliminating variables. The Kalman filter solver does
#'   not support them, so constrained fits use `"sparse_cholesky"` instead
#'   (or the tridiagonal solver for `k = 1`); `"sparse_qr"` is used if
#'   requested in `control`. Constraining both ends requires
#'   `n >= 2 * (k + 1)`.
#' @param control A list of control parameters for the estimation algorithm.
#'   See the constructor [trendfilter_control_list()].
#'
#' @return An object with S3 class `trendfilter`. Among the list components:
#' * `y` the input data.
#' * `x` the vector of positions at which the data have been observed.
#' * `weights` the vector of observation weights
#' * `theta` the estimated curve evaluated at `x`. This is a matrix with
#'     each column corresponding to one value of `lambda`.
#' * `alpha` the estimated `k`th discrete derivatives of `theta`, with each
#'     column corresponding to one value of `lambda` (`NULL` if `k = 0`).
#' * `lambda` the values of `lambda`, on the scale of the original `x` and `y`.
#' * `k` degree of the estimated piecewise polynomial curve.
#' * `boundary` the degrees of the boundary polynomial pieces, a named integer
#'     vector with elements `left` and `right` (each equal to `k` when
#'     unconstrained).
#' * `dof` the estimated degrees of freedom of the solution
#' * `iters` the required number of iterations for each value of `lambda`.
#' * `objective` the value of the objective function for each value of `lambda`,
#'     on the scale of the original `x` and `y`.
#' @export
#'
#' @seealso [tvdenoising::tvdenoising()]
#'
#' @references
#' Tibshirani (2014). "Adaptive piecewise polynomial estimation via trend
#'   filtering," _Annals of Statistics_, **42**(1):285–323.
#'   [Link](https://www.stat.berkeley.edu/~ryantibs/papers/dspline.pdf)
#'
#' Tibshirani (2022), "Divided differences, falling factorials, and
#'   discrete splines: Another look at trend filtering and related problems,"
#'  _Foundations and Trends® in Machine Learning_, **15**(6):694-846.
#'  [Link](https://www.stat.berkeley.edu/~ryantibs/papers/trendfilter.pdf)
#'
#' @examples
#' x <- 1:100 / 101 * 2 * pi
#' y <- sin(x) + .2 * rnorm(100)
#' out <- trendfilter(y, x)
#'
#' plot(out)
#'
#' # linear beyond the range of the data
#' nat <- trendfilter(y, x, k = 3L, boundary = "natural")
#' # constant on the left only
#' left <- trendfilter(y, x, k = 3L, boundary_left = 0L)
#' predict(nat, newx = c(-1, 0, 7, 8), lambda = nat$lambda[25])
trendfilter <- function(
  y,
  x = seq_along(y),
  weights = rep(1, n),
  k = 2L,
  lambda = NULL,
  nlambda = 50L,
  lambda_max = NULL,
  lambda_min = NULL,
  lambda_min_ratio = 1e-5,
  boundary = k,
  boundary_left = boundary,
  boundary_right = boundary,
  control = trendfilter_control_list()
) {
  n <- length(y)
  assert_numeric(y, finite = TRUE)
  assert_numeric(x, finite = TRUE, len = n)
  assert_numeric(weights, lower = 0, finite = TRUE, len = n)
  assert_integerish(k, lower = 0L, upper = n - 1L, len = 1L)
  assert_integerish(nlambda, lower = 1L, len = 1L)
  if (sum(weights > 0) < k + 1L) {
    cli_abort(c(
      "At least {.val {k + 1}} observations must have positive weight.",
      i = "With fewer, the solution is not unique."
    ))
  }
  assert_numeric(
    lambda_max,
    len = 1L,
    lower = lambda_min %||% 0,
    finite = TRUE,
    null.ok = TRUE
  )
  assert_numeric(
    lambda_min,
    len = 1L,
    lower = 0,
    upper = lambda_max %||% Inf,
    finite = TRUE,
    null.ok = TRUE
  )
  assert_numeric(lambda_min_ratio, lower = 0, upper = 1, len = 1L)
  assert_numeric(lambda, finite = TRUE, lower = 0, null.ok = TRUE)
  assert_class(control, "trendfilter_control")
  k <- as.integer(k)
  bdry <- c(
    left = resolve_boundary(boundary_left, k),
    right = resolve_boundary(boundary_right, k)
  )
  constrained <- any(bdry < k)
  if (all(bdry < k) && n < 2L * (k + 1L)) {
    cli_abort(c(
      "Constraining both boundaries requires at least {.val {2 * (k + 1)}} observations.",
      i = "The boundary pieces each span {.val {k + 1}} observations and may not overlap."
    ))
  }

  if (is.unsorted(x)) {
    ord <- order(x)
    y <- y[ord]
    x <- x[ord]
    weights <- weights[ord]
  }

  wsc <- weights / sum(weights)
  xrng <- diff(range(x))
  xsc <- (x - min(x)) / xrng * n
  ym <- mean(y)
  ys <- stats::sd(y)
  if (ys < sqrt(.Machine$double.eps)) {
    ys <- 1
  }
  y <- (y - ym) / ys

  # The penalty is homogeneous: of degree 1 in theta and -k in x. Dividing the
  # original objective by ys^2 gives the standardized one solved in C++, with
  #   lambda = lambda_scale * (lambda for the standardized problem).
  xs <- xrng / n
  lambda_scale <- ys * xs^k

  user_lambda <- NULL
  if (!is.null(lambda)) {
    user_lambda <- sort(lambda, decreasing = TRUE)
    lambda_max <- max(lambda)
    lambda_min <- min(lambda)
  }
  # -1 signals C++ to choose these
  lambda_min <- if (is.null(lambda_min)) -1.0 else lambda_min / lambda_scale
  lambda_max <- if (is.null(lambda_max)) -1.0 else lambda_max / lambda_scale
  lambda <- if (is.null(user_lambda)) {
    double(nlambda)
  } else {
    user_lambda / lambda_scale
  }
  nlambda <- length(lambda)

  linear_solver <- control$linear_solver
  # The Kalman filter does not support boundary constraints
  if (constrained && linear_solver == "kalman_filter") {
    linear_solver <- "sparse_cholesky"
  }
  linear_solver_int <- match(
    linear_solver,
    c("sparse_qr", "kalman_filter", "sparse_cholesky")
  )
  out <- admm_lambda_seq(
    x = xsc,
    y = y,
    weights = wsc,
    k = k,
    lambda = lambda,
    nlambda = nlambda,
    lambda_max = lambda_max,
    lambda_min = lambda_min,
    lambda_min_ratio = lambda_min_ratio,
    max_iter = control$max_iter,
    rho_scale = control$rho_scale,
    tol = control$tolerance,
    linear_solver = if (k == 1L) 0L else linear_solver_int,
    space_tolerance_ratio = control$space_tolerance_ratio,
    left_degree = bdry[["left"]],
    right_degree = bdry[["right"]]
  )

  dof <- out$dof
  n_constraints <- sum(k - bdry)
  if (n_constraints > 0L && !is.null(dof)) {
    # each constraint removes a degree of freedom, but the fit can always be a
    # polynomial of the lower boundary degree
    dof <- pmax(min(bdry) + 1L, dof - n_constraints)
  }

  alpha <- NULL
  if (!is.null(out$alpha)) {
    alpha <- drop(out$alpha) * ys / xs^k
  }

  structure(
    enlist(
      y = y * ys + ym,
      x,
      weights,
      k,
      boundary = bdry,
      theta = drop(out$theta) * ys + ym,
      alpha = alpha,
      # return supplied values exactly, without rounding from rescaling
      lambda = user_lambda %||% (out$lambda * lambda_scale),
      iters = out$iters,
      objective = out$tf_objective * ys^2,
      dof = dof,
      call = match.call()
    ),
    class = "trendfilter"
  )
}
