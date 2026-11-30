# trendfilter (development version)

* Add `bwfilter()` (and `bwfilter_control_list()`), which replaces the
  \ell_1 penalty in `trendfilter()` with a squared \ell_2 penalty. Each
  `lambda` requires a single banded linear solve, and the exact effective
  degrees of freedom can be returned (`compute_dof = TRUE`). The default
  `lambda` path starts at `Inf` (the polynomial fit, computed directly),
  continues from `bw_lambda_max()`, and stops early once the fits nearly
  interpolate, as in `glmnet`.
* Fix `NaN` results in `trendfilter()` (Kalman filter solver) and in the
  default `lambda` sequence when some `weights` are zero.
* Fix the Kalman filter solver when a zero weight falls among the first
  `k + 1` observations (wrong transitions afterwards for unevenly spaced `x`
  or inside ADMM), and reset its smoother state between ADMM iterations,
  which made `trendfilter()` disagree with the other solvers and converge
  slowly.
* Fix the Kalman filter's diffuse initialization for unevenly spaced `x`.
  It applied the first row of the difference matrix `k` times; when that
  row's last coefficient is small (for example, a large first gap in `x`),
  the diffuse variance fell below tolerance and the initialization never
  finished, giving wrong solutions. It now uses an orthogonal shift, which
  is equivalent because those steps carry no information. The Kalman
  filter is now the most accurate solver for ill-conditioned problems.
* `trendfilter()` and `bwfilter()` now require at least `k + 1` observations
  with positive weight (the minimum for a unique solution). Previously
  `trendfilter()` with all-zero weights silently returned `NaN`s after
  running ADMM to its iteration limit, and `bwfilter()` required `k + 2`.
* The Kalman filter solver now skips leading observations with zero weight
  and fills them in afterwards (exactly, from the rows of the difference
  matrix that involve them). Running the diffuse initialization through a
  long leading run of zero weights lost precision, with errors of order 1
  after about 30 zeros for `k = 3`.
* Add a vignette comparing the accuracy of the linear solvers.
* Initial CRAN submission.
* add option to ues `sparse_cholesky` as a solver.

# trendfilter 0.0.2

- Add an option to standardize `y` (default `TRUE`). This improves computation
  significantly
- Move to x.x.x.9xxx version numbering.
- Add News
- `lambda` must be an argument to `cv_trendfilter()`. Otherwise, passing it 
  optionally fails to forward it correctly through `...` in the CV fits.
