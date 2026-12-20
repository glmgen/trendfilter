# Plot estimated values from a `trendfilter` object

Produces a figure showing some or all estimated values for different
values of the penalty. The result is a
[`ggplot2::ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).
Additional user modifications can be added as desired.

## Usage

``` r
# S3 method for class 'trendfilter'
plot(x, lambda = NULL, ...)
```

## Arguments

- x:

  output of the function
  [`trendfilter()`](https://glmgen.github.io/trendfilter/reference/trendfilter.md)
  of class `trendfilter`

- lambda:

  select which estimates to plot. If not provided, all estimates are
  plotted.

- ...:

  Not used.

## Examples

``` r
x <- 1:100 / 101 * 2 * pi
y <- sin(x) + .2 * rnorm(100)
out <- trendfilter(y, x, lambda = c(.05, .005, .0005))
plot(out)
```
