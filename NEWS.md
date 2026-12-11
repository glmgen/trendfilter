# trendfilter (development version)

* Initial CRAN submission.
* add option to ues `sparse_cholesky` as a solver.
* Add pkgdown site
* Fix the default `lambda` sequence when some `weights` are zero: it
  silently became all zeros (`get_lambda_max()` returned `NaN`).

# trendfilter 0.0.2

- Add an option to standardize `y` (default `TRUE`). This improves computation
  significantly
- Move to x.x.x.9xxx version numbering.
- Add News
- `lambda` must be an argument to `cv_trendfilter()`. Otherwise, passing it
  optionally fails to forward it correctly through `...` in the CV fits.
