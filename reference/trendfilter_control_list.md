# Trendfilter control list

These arguments are used to handle the internals of
[`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)

## Usage

``` r
trendfilter_control_list(
  obj_tol = 1e-06,
  x_cond = 1e+11,
  admm_control = admm_control_list(),
  ...
)
```

## Arguments

- obj_tol:

  Double. The convergence tolerance for the objective function.

- x_cond:

  Double. The conditioning of the `x` values

- admm_control:

  An object of class `admm_control` used to control as created by
  [`admm_control_list()`](https://glmgen.github.io/trendfilter/reference/admm_control_list.md)

- ...:

  not used

## Value

An object of class `trendfilter_control`

## Examples

``` r
trendfilter_control_list()
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> obj_tol: 1e-06
#> x_cond: 1e+11
#> 
#> ── with an ADMM configuration ──
#> 
#> max_iter: 10000
#> rho_scale: 1
#> tolerance: 1e-04
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
trendfilter_control_list(obj_tol = 1e-12)
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> obj_tol: 1e-12
#> x_cond: 1e+11
#> 
#> ── with an ADMM configuration ──
#> 
#> max_iter: 10000
#> rho_scale: 1
#> tolerance: 1e-04
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
trendfilter_control_list(admm_control = admm_control_list(tolerance = 1e-5))
#> 
#> ── A `trendfilter()` configuration ──
#> 
#> obj_tol: 1e-06
#> x_cond: 1e+11
#> 
#> ── with an ADMM configuration ──
#> 
#> max_iter: 10000
#> rho_scale: 1
#> tolerance: 1e-05
#> linear_solver: kalman_filter
#> space_tolerance_ratio: 1.49011611938477e-08
```
