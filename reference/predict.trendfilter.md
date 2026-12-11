# Predict with trendfilter at new (interior) design points

Predict with trendfilter at new (interior) design points

## Usage

``` r
# S3 method for class 'trendfilter'
predict(object, newx = NULL, lambda = NULL, deriv = 0L, ...)
```

## Arguments

- object:

  the result of
  [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)

- newx:

  numeric vector of new design points at which to evaluate the. The
  default, `NULL` returns the estimates at the original `x` values.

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

- deriv:

  integer; the order of the derivative to be evaluated. Default is 0.

- ...:

  not used

## Value

a vector or matrix with rows corresponding to `newx` and columns
corresponding to `lambda`

## Examples

``` r
x <- 1:100 / 101 * 2 * pi
y <- sin(x) + .2 * rnorm(100)
out <- trendfilter(y, x, nlambda = 20L)
predict(out, newx = 1:6, lambda = out$lambda[10])
#> [1]  0.8653612  0.8691028  0.1127831 -0.7382566 -0.9688522 -0.4069498
predict(out, newx = 1:6)
#>             [,1]        [,2]        [,3]        [,4]        [,5]        [,6]
#> [1,]  0.88094979  0.86288580  0.85056628  0.84264590  0.83757772  0.83582200
#> [2,]  0.78856388  0.81883940  0.83215132  0.83893848  0.84253384  0.84523221
#> [3,]  0.06863524  0.08171075  0.08599079  0.08779933  0.08862836  0.08985227
#> [4,] -0.72017679 -0.73779577 -0.75066805 -0.75870134 -0.76396799 -0.76561697
#> [5,] -1.01921290 -0.99366162 -0.97979763 -0.97239486 -0.96850148 -0.96638947
#> [6,] -0.26981376 -0.30901437 -0.32533406 -0.33300663 -0.33624480 -0.33959780
#>             [,7]       [,8]       [,9]      [,10]      [,11]      [,12]
#> [1,]  0.83890776  0.8499587  0.8558922  0.8653612  0.8669920  0.8622511
#> [2,]  0.84964360  0.8595754  0.8586502  0.8691028  0.9080663  0.9350548
#> [3,]  0.09381089  0.1037180  0.1033364  0.1127831  0.1514489  0.1773362
#> [4,] -0.76161869 -0.7490154 -0.7457986 -0.7382566 -0.7270629 -0.7222080
#> [5,] -0.96571807 -0.9687896 -0.9692062 -0.9688522 -0.9657739 -0.9636673
#> [6,] -0.35016353 -0.3831756 -0.3993203 -0.4069498 -0.4100815 -0.4114393
#>           [,13]      [,14]      [,15]      [,16]      [,17]       [,18]
#> [1,]  0.8668171  0.8826060  0.8987207  0.9109410  0.9481695  0.99351875
#> [2,]  0.9509774  0.9645323  0.9728212  0.9742765  0.9740925  0.88837895
#> [3,]  0.1803770  0.1824063  0.1545952  0.1248311  0.1053705  0.09450035
#> [4,] -0.7626810 -0.8043915 -0.8135128 -0.8179319 -0.8327328 -0.83025100
#> [5,] -0.9554580 -0.9492687 -0.9637356 -0.9970040 -1.0432654 -1.06973975
#> [6,] -0.4125171 -0.4129593 -0.4127796 -0.4099628 -0.3995768 -0.39019364
#>            [,19]       [,20]
#> [1,]  1.01490151  1.02583404
#> [2,]  0.83217779  0.80929274
#> [3,]  0.06526353  0.03837522
#> [4,] -0.87272722 -0.92970043
#> [5,] -1.11736493 -1.15293013
#> [6,] -0.37414135 -0.37726711
```
