# Resolve a boundary constraint to the degree of the boundary polynomial piece.
# `value` is an integer in 0, ..., k or "natural" (k odd, degree (k - 1) / 2).
resolve_boundary <- function(value, k, arg = rlang::caller_arg(value),
                             call = rlang::caller_env()) {
  if (is.character(value)) {
    if (length(value) != 1L || value != "natural") {
      cli_abort(
        "{.arg {arg}} must be an integer between 0 and {.arg k} or {.val natural}.",
        call = call
      )
    }
    if (k %% 2L == 0L) {
      cli_abort(c(
        "{.code {arg} = \"natural\"} requires an odd {.arg k}, not {.val {k}}.",
        i = "Natural constraints are defined for degree {.code k = 2m - 1}."
      ), call = call)
    }
    return(as.integer((k - 1L) %/% 2L))
  }
  if (!checkmate::test_integerish(value, lower = 0L, upper = k, len = 1L,
                                  any.missing = FALSE)) {
    cli_abort(
      "{.arg {arg}} must be an integer between 0 and {.arg k} = {.val {k}} or {.val natural}.",
      call = call
    )
  }
  as.integer(value)
}

# Continue the boundary polynomial piece of `theta` (rows = x, cols = lambda)
# beyond the range of `x`. The first (last) k + 1 values of theta lie on a
# polynomial of degree `degree`; fit it by least squares (exact up to
# rounding) and evaluate at `newx`.
extrapolate_boundary <- function(theta, x, k, newx, degree, side) {
  n <- length(x)
  idx <- if (side == "left") seq_len(k + 1L) else (n - k):n
  x0 <- x[idx]
  ctr <- if (side == "left") x0[1] else x0[k + 1L]
  h <- diff(range(x0))
  if (h == 0) h <- 1
  basis <- function(z) outer((z - ctr) / h, 0:degree, `^`)
  coefs <- qr.coef(qr(basis(x0)), theta[idx, , drop = FALSE])
  basis(newx) %*% coefs
}
