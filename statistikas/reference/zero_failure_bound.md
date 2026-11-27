# Zero-failure results: bounds, reliability and sample size

When no failures are seen in `n` units, the exact one-sided upper
confidence bound for the failure rate is `1 - (1 - conf)^(1/n)` (the
"rule of three", `3/n`, approximates it at 95 %). The same result read
as reliability is the success-run theorem: `n` units without failure
demonstrate reliability `(1 - conf)^(1/n)` at confidence `conf`, and
demonstrating reliability `R` takes `ceiling(log(1 - conf) / log(R))`
units.

## Usage

``` r
zero_failure_bound(n, conf = 0.95)

success_run_reliability(n, conf = 0.95)

success_run_n(reliability, conf = 0.95)
```

## Arguments

- n:

  Number of units tested without failure (may be fractional, e.g. an
  effective sample size).

- conf:

  Confidence level.

- reliability:

  Reliability to demonstrate, e.g. 0.99.

## Value

A numeric vector.

## Details

Pass an effective sample size (`n / deff`) to allow for clustering.

## Examples

``` r
zero_failure_bound(600)            # 0.50 %
#> [1] 0.004980443
success_run_reliability(600)       # 99.50 %
#> [1] 0.9950196
success_run_n(c(0.99, 0.997))      # 299, 998
#> [1] 299 998
```
