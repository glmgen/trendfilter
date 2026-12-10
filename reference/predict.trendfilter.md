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
#> [1]  0.8653639  0.8689662  0.1124818 -0.7383640 -0.9660587 -0.4112104
predict(out, newx = 1:6)
#>             [,1]        [,2]        [,3]        [,4]        [,5]        [,6]
#> [1,]  0.88094979  0.86288578  0.85561186  0.84724911  0.84250183  0.83926685
#> [2,]  0.78856388  0.81883986  0.83812326  0.84156837  0.84527013  0.84684673
#> [3,]  0.06863524  0.08172063  0.09208124  0.09121457  0.09179959  0.09161602
#> [4,] -0.72017679 -0.73787268 -0.74408263 -0.75293484 -0.75781884 -0.76107386
#> [5,] -1.01921290 -0.99723044 -0.98227325 -0.97551371 -0.97194281 -0.96973115
#> [6,] -0.26981376 -0.33638145 -0.35440698 -0.36654888 -0.37177826 -0.37269064
#>             [,7]       [,8]       [,9]      [,10]      [,11]      [,12]
#> [1,]  0.83803411  0.8500844  0.8561366  0.8653639  0.8670033  0.8622549
#> [2,]  0.84850279  0.8600204  0.8591349  0.8689662  0.9080625  0.9350461
#> [3,]  0.09203111  0.1039654  0.1037001  0.1124818  0.1514503  0.1773326
#> [4,] -0.76164989 -0.7490176 -0.7459470 -0.7383640 -0.7270864 -0.7222125
#> [5,] -0.96807357 -0.9680933 -0.9693879 -0.9660587 -0.9634138 -0.9621383
#> [6,] -0.37237894 -0.3906726 -0.4070583 -0.4112104 -0.4100252 -0.4100989
#>           [,13]      [,14]      [,15]      [,16]      [,17]       [,18]
#> [1,]  0.8668176  0.8826060  0.8986763  0.9109211  0.9481695  0.99351875
#> [2,]  0.9509787  0.9645322  0.9728543  0.9742188  0.9740927  0.88837895
#> [3,]  0.1803808  0.1824070  0.1544037  0.1247630  0.1053662  0.09449834
#> [4,] -0.7627429 -0.8044482 -0.8134257 -0.8176447 -0.8327238 -0.83025213
#> [5,] -0.9546637 -0.9487771 -0.9648459 -0.9972079 -1.0432612 -1.06973966
#> [6,] -0.4100798 -0.4099825 -0.4086844 -0.4093842 -0.3993671 -0.39019360
#>            [,19]       [,20]
#> [1,]  1.01490151  1.02583404
#> [2,]  0.83217779  0.80929274
#> [3,]  0.06526353  0.03837522
#> [4,] -0.87272721 -0.92970043
#> [5,] -1.11736493 -1.15293013
#> [6,] -0.37414144 -0.37726711
```
