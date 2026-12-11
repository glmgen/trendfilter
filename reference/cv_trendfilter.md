# Leave-vth-out cross validation for trendfilter

Leave-vth-out cross validation for trendfilter

## Usage

``` r
cv_trendfilter(
  y,
  x = seq_along(y),
  weights = rep(1, n),
  k = 3L,
  error_measure = c("deviance", "mse", "mae"),
  nfolds = 5L,
  lambda = NULL,
  ...
)
```

## Arguments

- y:

  vector of observations of length `n`

- x:

  vector of positions at which the `y` have been observed, defaults to
  `1:n`. These should be in increasing order, but will be sorted if
  necessary.

- weights:

  vector of nonnegative weights for the observations, defaults to
  `rep(1, n)`. At least `k + 1` must be positive. Observations with zero
  weight do not affect the fit, but the estimate is still returned
  there. Note that internally, these are rescaled to sum to 1.

- k:

  Integer. Degree of the piecewise polynomial curve to be estimated. For
  example, `k = 0` corresponds to a piecewise constant curve.

- error_measure:

  Metric used to calculate cross validation scores. May be `mse`, `mae`,
  or `deviance`.

- nfolds:

  Integer. The number of folds to use. For leave-vth-out cross
  validation, every vth `y` value and its corresponding position (and
  weight) are placed into the same fold. The first and last observations
  are not assigned to any folds. This value must be at least 2. As an
  example, with 15 data points and `nfolds = 4`, the points are assigned
  to folds in the following way: \$\$ 0 \\ 1 \\ 2 \\ 3 \\ 4 \\ 1 \\ 2 \\
  3 \\ 4 \\ 1 \\ 2 \\ 3 \\ 4 \\ 1 \\ 0 \$\$ where 0 indicates no
  assignment. Therefore, the folds are not random and running
  `cv_trendfilter()` twice will give the same result.

- lambda:

  Vector. A user supplied sequence of tuning parameters which determines
  the balance between data fidelity and smoothness of the estimated
  curve; larger `lambda` results in a smoother estimate. The default,
  `NULL` results in an automatic computation based on `nlambda`, the
  largest value of `lambda` that would result in a maximally smooth
  estimate, and `lambda_min_ratio`. Supplying a value of `lambda`
  overrides this behaviour. It is likely better to supply a decreasing
  sequence of `lambda` values than a single (small) value. If supplied,
  the user-defined `lambda` sequence is automatically sorted in
  decreasing order.

- ...:

  additional parameters passed along to
  [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md).

## Value

An object with S3 class `"cv_trendfilter"`. Among the list components:

- `full_fit` An object with S3 class `"trendfilter"`, estimated with all
  `y` and `lambda`

- `cv_scores` leave-vth-out cross validation scores

- `cv_se` leave-vth-out cross validation standard error

- `lambda_min` lambda which achieved the optimal cross validation score

- `lambda_1se` lambda that gives the optimal cross validation score
  within one standard error.

- `lambda` the value of `lambda` used in the algorithm.

## Examples

``` r
x <- 1:100 / 101 * 2 * pi
y <- sin(x) + .2 * rnorm(100)
cv <- cv_trendfilter(y, x)
```
