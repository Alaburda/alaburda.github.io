# Exact binomial confidence intervals

Clopper–Pearson intervals for a proportion. With `deff > 1` the interval
is widened for clustered data (units tested in the same box, patients
treated by the same clinician) by applying the exact formula to the
effective sample size `n / deff` and `x / deff` (Korn & Graubard, 1998).

## Usage

``` r
binom_ci(x, n, conf = 0.95, deff = 1)
```

## Arguments

- x:

  Number of events.

- n:

  Number of units.

- conf:

  Confidence level.

- deff:

  Design effect (see
  [`design_effect()`](https://alaburda.github.io/statistikas/reference/icc_binary.md));
  1 for independent units.

## Value

A data frame with `x`, `n`, `estimate`, `lower` and `upper`.

## References

Clopper CJ, Pearson ES (1934). Biometrika 26:404–413. Korn EL, Graubard
BI (1998). Survey Methodology 24:193–201.

## Examples

``` r
binom_ci(25, 600)
#>    x   n   estimate      lower      upper
#> 1 25 600 0.04166667 0.02714295 0.06089598
binom_ci(25, 600, deff = 3.1)   # units clustered in boxes
#>    x   n   estimate     lower      upper
#> 1 25 600 0.04166667 0.0182315 0.08024597
```
