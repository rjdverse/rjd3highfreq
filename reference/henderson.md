# Apply Henderson linear filter

Apply Henderson linear filter

## Usage

``` r
henderson(series, length, musgrave = TRUE, ic = 4.5)
```

## Arguments

- series:

  Input time series.

- length:

  Length of the symmetric Henderson filter. Must be odd.

- musgrave:

  Boolean indicating if Musgrave asymmetric filters should be used.
  Default is `TRUE`. If `FALSE`, no asymmetric filters will be used.

- ic:

  I/C ratio between the volatility of the tentative irregular and
  trend-cycle estimates (needed for calculating the Musgrave asymmetric
  filters).

## Value

A numeric array corresponding to the estimated trend.

## Examples

``` r
if (FALSE) { # check_java_version(silent = TRUE)
q <- x11plus(rjd3toolkit::ABS$X0.2.09.10.M, 12)

henderson(q$decomposition$sa, 13)
}
```
