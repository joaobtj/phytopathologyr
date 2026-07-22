# Area Under the Disease Progress Curve (AUDPC)

Calculates the area under the disease progress curve using the
trapezoidal method.

## Usage

``` r
audpc(x, y, standardize = FALSE)
```

## Arguments

- x:

  A numeric vector representing evaluation times (e.g., days after
  inoculation).

- y:

  A numeric vector representing plant disease amount (e.g., severity or
  incidence) at each time point. Must be the same length as `x`.

- standardize:

  A logical value indicating whether the area should be standardized by
  the total epidemic duration. Defaults to `FALSE`.

## Value

A numeric value representing the AUDPC. If `standardize = TRUE`, returns
the standardized AUDPC (sAUDPC). Returns `NA_real_` if data points are
fewer than 2.

## Examples

``` r
days <- c(10, 20, 25, 45, 55, 60)
severity <- c(0.22, 0.23, 0.28, 0.36, 0.39, 0.42)
audpc(x = days, y = severity)
#> [1] 15.7
audpc(x = days, y = severity, standardize = TRUE)
#> [1] 0.314
```
