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
  decreasing order. All values of `lambda` are on the scale of the
  original `x` and `y`, see the Description.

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
#> [1]  0.8141115  0.8395392  0.1003239 -0.7885425 -0.9787679 -0.3052176
predict(out, newx = 1:6)
#>              [,1]        [,2]        [,3]       [,4]       [,5]       [,6]
#> [1,]  0.638214590  0.71081799  0.75102676  0.7772365  0.7936912  0.8041712
#> [2,]  0.310190524  0.55329142  0.68330489  0.7505447  0.7886897  0.8105430
#> [3,] -0.007614887  0.04911999  0.08455442  0.1042960  0.1109281  0.1133100
#> [4,] -0.315201641 -0.54157066 -0.66585802 -0.7301166 -0.7603677 -0.7741367
#> [5,] -0.612569740 -0.77172840 -0.86051377 -0.9123626 -0.9424573 -0.9588632
#> [6,] -0.899719182 -0.62955510 -0.48039737 -0.3980934 -0.3548423 -0.3327848
#>            [,7]       [,8]       [,9]      [,10]       [,11]      [,12]
#> [1,]  0.8077997  0.8112529  0.8136993  0.8141115  0.81512698  0.8322947
#> [2,]  0.8199393  0.8268184  0.8359788  0.8395392  0.84139846  0.8509093
#> [3,]  0.1158527  0.1151960  0.1050471  0.1003239  0.09931165  0.1044972
#> [4,] -0.7878612 -0.7906521 -0.7911239 -0.7885425 -0.78581381 -0.7654884
#> [5,] -0.9690447 -0.9736786 -0.9756973 -0.9787679 -0.98035033 -0.9766103
#> [6,] -0.3170652 -0.3111642 -0.3090365 -0.3052176 -0.30405301 -0.3338643
#>           [,13]      [,14]      [,15]      [,16]      [,17]      [,18]
#> [1,]  0.8338311  0.8526353  0.8676424  0.8786650  0.8870681  0.9298418
#> [2,]  0.8502328  0.8842464  0.9218702  0.9529890  0.9712101  0.9788158
#> [3,]  0.1009107  0.1259283  0.1563222  0.1794078  0.1633837  0.1104331
#> [4,] -0.7559807 -0.7429747 -0.7274402 -0.7662836 -0.8047568 -0.8251236
#> [5,] -0.9728678 -0.9725322 -0.9727919 -0.9620612 -0.9574160 -0.9896319
#> [6,] -0.3599090 -0.3721420 -0.3829236 -0.3925349 -0.3976749 -0.4023120
#>            [,19]       [,20]
#> [1,]  0.97022496  0.99987649
#> [2,]  0.97659560  0.86610878
#> [3,]  0.07806533  0.04312451
#> [4,] -0.82938832 -0.85170788
#> [5,] -1.04441202 -1.07703709
#> [6,] -0.40582884 -0.40150718
```
