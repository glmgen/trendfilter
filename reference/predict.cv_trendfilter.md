# Predict with trendfilter at new (interior) design points

Predict with trendfilter at new (interior) design points

## Usage

``` r
# S3 method for class 'cv_trendfilter'
predict(object, newx = NULL, which_lambda = c("lambda_min", "lambda_1se"), ...)
```

## Arguments

- object:

  result of
  [`cv_trendfilter()`](https://glmgen.github.io/trendfilter/reference/cv_trendfilter.md)
  of class `cv_trendfilter`

- newx:

  numeric vector of new design points at which to evaluate the. The
  default, `NULL` returns the estimates at the original `x` values.

- which_lambda:

  select which solutions to show. If provided a vector of `lambda`
  values, the corresponding \\\theta\\ estimates will be plotted. If a
  string, it must be either one of `lambda_min`, or `lambda_1se`.

  - `lambda_min`: plot the estimates corresponding to the lambda that
    minimizes the cross validation score.

  - `lambda_1se`: plot estimates corresponding to the largest lambda
    whose corresponding CV score is within 1 standard error of the
    minimal cross validation score.

  - If NULL, all estimated \\\theta\\'s are plotted (at `newx`).

- ...:

  additional arguments passed to
  [`predict.trendfilter()`](https://glmgen.github.io/trendfilter/reference/predict.trendfilter.md)

## Value

A vector or matrix of predictions.

## Examples

``` r
x <- 1:100 / 101 * 2 * pi
y <- sin(x) + .2 * rnorm(100)
cv <- cv_trendfilter(y, x, nlambda = 20L)
p <- predict(cv)
p <- predict(cv, which_lambda = cv$lambda[1])
p <- predict(cv, which_lambda = "lambda_1se")
p <- predict(cv, which_lambda = NULL)
plot(y)
matlines(p, lty = 2)
```
