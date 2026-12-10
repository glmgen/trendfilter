# Plot Cross-Validated trendfilter

Plot Cross-Validated trendfilter

## Usage

``` r
# S3 method for class 'cv_trendfilter'
plot(x, which_lambda = c("cv_scores", "lambda_min", "lambda_1se"), ...)
```

## Arguments

- x:

  the result of
  [`cv_trendfilter()`](https://glmgen.github.io/trendfilter/reference/cv_trendfilter.md)
  of class `cv_trendfilter`

- which_lambda:

  select which solutions to show. If not provided, the cross validation
  score will be plotted. If provided a vector of `lambda` values, the
  corresponding \\\theta\\ estimates will be plotted. If provided a
  string, it must be either one of `cv_scores`, `lambda_min`, or
  `lambda_1se`.

  - `cv_scores`: plot the cross validation score curve. Vertical lines
    indicate `lambda_min` and `lambda_1se` (from left to right).

  - `lambda_min`: plot the estimates corresponding to the lambda that
    minimizes the cross validation score.

  - `lambda_1se`: plot estimates corresponding to the largest lambda
    whose corresponding CV score is within 1 standard error of the
    minimal cross validation score.

  - If `NULL`, all estimated \\\theta\\'s are plotted.

- ...:

  Not used.

## Value

plot of cv scores

## Examples

``` r
x <- 1:100 / 101 * 2 * pi
y <- sin(x) + .2 * rnorm(100)
cv <- cv_trendfilter(y, x, nlambda = 20L)
plot(cv)

plot(cv, which_lambda = cv$lambda[1])

plot(cv, which_lambda = "lambda_min")

plot(cv, which_lambda = "lambda_1se")

plot(cv, NULL)
```
