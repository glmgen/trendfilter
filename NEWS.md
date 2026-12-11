# trendfilter (development version)

* Initial CRAN submission.
* add option to ues `sparse_cholesky` as a solver.
* Add pkgdown site
* Fix the default `lambda` sequence when some `weights` are zero: it
  silently became all zeros (`get_lambda_max()` returned `NaN`).
* Fix `NaN` results from the Kalman filter solver when one of the first
  `k + 1` weights is zero: zero weights are now treated as missing
  observations.
* Fix the Kalman filter solver when a zero weight falls among the first
  `k + 1` observations (wrong transitions afterwards for unevenly spaced `x`
  or inside ADMM), and reset its smoother state between ADMM iterations,
  which made `trendfilter()` disagree with the other solvers and converge
  slowly.

# trendfilter 0.0.2

- Add an option to standardize `y` (default `TRUE`). This improves computation
  significantly
- Move to x.x.x.9xxx version numbering.
- Add News
- `lambda` must be an argument to `cv_trendfilter()`. Otherwise, passing it
  optionally fails to forward it correctly through `...` in the CV fits.
