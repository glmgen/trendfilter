# Trendfilter control list

These arguments are used to handle the internals of
[`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)
and the ADMM optimizer.

## Usage

``` r
trendfilter_control_list(
  max_iter = 10000,
  rho_scale = 1,
  tolerance = 1e-04,
  linear_solver = c("kalman_filter", "sparse_qr", "sparse_cholesky"),
  space_tolerance_ratio = sqrt(.Machine$double.eps),
  ...
)
```

## Arguments

- max_iter:

  Integer. Maximum number of iterations per `lambda` value.

- rho_scale:

  Double. The ratio of `lambda` divided by the augmented Lagrangian
  penalty parameter \\\rho\\.

- tolerance:

  Double. The convergence tolerance for the ADMM algorithm.

- linear_solver:

  Integer. Solver for the linear system in ADMM when k \> 1:
  `kalman_filter` for Kalman filter, `sparse_qr` for sparse QR
  decomposition, or `sparse_cholesky` for Cholesky.

- space_tolerance_ratio:

  Double. A tolerance ratio of to detect if `x` is equally spaced.

- ...:

  not used

## Value

an object of class `trendfilter_control`

## Examples

``` r
trendfilter_control_list()
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> max_iter: 10000
#> rho_scale: 1
#> tolerance: 1e-04
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
trendfilter_control_list(max_iter = 10L)
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> max_iter: 10
#> rho_scale: 1
#> tolerance: 1e-04
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
trendfilter_control_list(tolerance = 1e-8)
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> max_iter: 10000
#> rho_scale: 1
#> tolerance: 1e-08
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
```
