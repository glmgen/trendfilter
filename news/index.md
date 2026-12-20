# Changelog

## trendfilter (development version)

- Initial CRAN submission.
- add option to ues `sparse_cholesky` as a solver.
- Add pkgdown site
- Fix the default `lambda` sequence when some `weights` are zero: it
  silently became all zeros (`get_lambda_max()` returned `NaN`).
- Fix `NaN` results from the Kalman filter solver when one of the first
  `k + 1` weights is zero: zero weights are now treated as missing
  observations.
- Fix the Kalman filter solver when a zero weight falls among the first
  `k + 1` observations (wrong transitions afterwards for unevenly spaced
  `x` or inside ADMM), and reset its smoother state between ADMM
  iterations, which made
  [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)
  disagree with the other solvers and converge slowly.
- Fix the Kalman filter’s diffuse initialization for unevenly spaced
  `x`. It applied the first row of the difference matrix `k` times; when
  that row’s last coefficient is small (for example, a large first gap
  in `x`), the diffuse variance fell below tolerance and the
  initialization never finished, giving wrong solutions. It now uses an
  orthogonal shift, which is equivalent because those steps carry no
  information. The Kalman filter is now the most accurate solver for
  ill-conditioned problems.
- The Kalman filter solver now skips leading observations with zero
  weight and fills them in afterwards (exactly, from the rows of the
  difference matrix that involve them). Running the diffuse
  initialization through a long leading run of zero weights lost
  precision, with errors of order 1 after about 30 zeros for `k = 3`.
- [`predict()`](https://rdrr.io/r/stats/predict.html) interpolates
  between `lambda` values on their raw scale instead of normalizing them
  first, which lost precision when the `lambda` sequence spans more than
  about 16 orders of magnitude.
- [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)
  now requires at least `k + 1` observations with positive weight (the
  minimum for a unique solution). Previously, all-zero weights silently
  returned `NaN`s after running ADMM to its iteration limit.
- `lambda` in
  [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md),
  [`cv_trendfilter()`](https://glmgen.github.io/trendfilter/reference/cv_trendfilter.md),
  and their [`predict()`](https://rdrr.io/r/stats/predict.html) methods
  is now on the scale of the original `x` and `y` rather than the
  internally standardized versions. This applies to both supplied and
  returned values (including `lambda_max` and `lambda_min`), and to the
  returned `objective` and `alpha`. Values of `lambda` from previous
  versions should be multiplied by `sd(y) * (diff(range(x)) / n)^k`.
- A user-supplied `lambda` sequence is now used as is. Previously, it
  was silently replaced by a log-spaced sequence with the same
  endpoints.
- [`summary()`](https://rdrr.io/r/base/summary.html) for
  [`cv_trendfilter()`](https://glmgen.github.io/trendfilter/reference/cv_trendfilter.md)
  finds the selected `lambda` values correctly when they are very small.
- [`predict()`](https://rdrr.io/r/stats/predict.html) no longer errors
  when `newx` has length 1.

## trendfilter 0.0.2

- Add an option to standardize `y` (default `TRUE`). This improves
  computation significantly
- Move to x.x.x.9xxx version numbering.
- Add News
- `lambda` must be an argument to
  [`cv_trendfilter()`](https://glmgen.github.io/trendfilter/reference/cv_trendfilter.md).
  Otherwise, passing it optionally fails to forward it correctly through
  `...` in the CV fits.
