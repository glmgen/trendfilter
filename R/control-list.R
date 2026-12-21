#' Trendfilter control list
#'
#' These arguments are used to handle the internals of [trendfilter()]
#' and the ADMM optimizer.
#'
#' @param max_iter Integer. Maximum number of iterations per `lambda` value.
#' @param rho_scale Double. The ratio of `lambda` divided by the augmented
#'   Lagrangian penalty parameter \eqn{\rho}.
#' @param tolerance Double. The convergence tolerance for the ADMM algorithm.
#' @param linear_solver Integer. Solver for the linear system in ADMM when
#'   k > 1: `kalman_filter` for Kalman filter, `sparse_qr` for sparse QR
#'   decomposition, or `sparse_cholesky` for Cholesky. With boundary
#'   constraints (see [trendfilter()]), `kalman_filter` is replaced by
#'   `sparse_cholesky`.
#' @param space_tolerance_ratio Double. A tolerance ratio of to detect if
#'   `x` is equally spaced.
#' @param ... not used
#'
#' @return an object of class `trendfilter_control`
#' @export
#'
#' @examples
#' trendfilter_control_list()
#' trendfilter_control_list(max_iter = 10L)
#' trendfilter_control_list(tolerance = 1e-8)
trendfilter_control_list <- function(
  max_iter = 1e4,
  rho_scale = 1.0,
  tolerance = 1e-4,
  linear_solver = c("kalman_filter", "sparse_qr", "sparse_cholesky"),
  space_tolerance_ratio = sqrt(.Machine$double.eps),
  ...
) {
  rlang::check_dots_empty()
  assert_integerish(max_iter, lower = 1L, len = 1L)
  assert_numeric(
    rho_scale,
    lower = .Machine$double.eps,
    finite = TRUE,
    len = 1L
  )
  assert_numeric(
    tolerance,
    lower = .Machine$double.eps,
    finite = TRUE,
    len = 1L
  )
  linear_solver <- rlang::arg_match(linear_solver)
  assert_numeric(space_tolerance_ratio, lower = 0, finite = TRUE, len = 1L)
  structure(
    enlist(
      max_iter,
      rho_scale,
      tolerance,
      linear_solver,
      space_tolerance_ratio
    ),
    class = "trendfilter_control"
  )
}

#' @export
#' @method print trendfilter_control
print.trendfilter_control <- function(x, ...) {
  rlang::check_dots_empty()
  cli::cli_h2("A `trendfilter()` configuration")
  d <- cli::cli_div(theme = list(span.dt = list(color = "cornflowerblue")))
  cli::cli_dl(x)
  cli::cli_end(d)
}
