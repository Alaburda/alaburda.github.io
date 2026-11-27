# Defect rates with confidence intervals, zero counts included

Validation reports state a failure rate with an exact 95% confidence
interval, and when nothing failed, the interval from 0 to the one-sided
95% upper bound (the bound that
[`zero_failure_bound()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md)
gives) rather than the two-sided Clopper–Pearson interval, which would
only use 2.5% in the upper tail. `rate_ci()` applies that rule row by
row, so a table or a chart with some zero and some non-zero counts uses
one convention throughout. `fmt_rate_ci()` writes the result:
`"0.98%–6.23%"`, or `"0–0.30%"` for zero failures.

## Usage

``` r
rate_ci(x, n, conf = 0.95, deff = 1)

fmt_rate_ci(x, n, digits = 1, conf = 0.95, deff = 1, lang = get_lang())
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

- digits:

  Decimals of the percentages.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

`rate_ci()`: a data frame with `x`, `n`, `estimate`, `lower`, `upper`
and `one_sided` (`TRUE` where `x` is 0). `fmt_rate_ci()`: a character
vector.

## Details

With `deff > 1` both kinds of interval use the effective sample size
`n / deff` (a hierarchical analysis; see
[`design_effect()`](https://alaburda.github.io/statistikas/reference/icc_binary.md)).

## See also

[`one_in()`](https://alaburda.github.io/statistikas/reference/one_in.md)
to read an upper bound as "1 in X".

## Examples

``` r
rate_ci(c(0, 3, 12), c(300, 300, 300))
#>    x   n estimate       lower       upper one_sided
#> 1  0 300     0.00 0.000000000 0.009936082      TRUE
#> 2  3 300     0.01 0.002067007 0.028944511     FALSE
#> 3 12 300     0.04 0.020836576 0.068828988     FALSE
fmt_rate_ci(c(0, 3, 12), 300, digits = 2, lang = "en")
#> [1] "0–0.99%"     "0.21%–2.89%" "2.08%–6.88%"
fmt_rate_ci(0, 300, digits = 2, lang = "lt")
#> [1] "0–0,99 %"

# Hierarchical: 25 units per box, ICC 0.05
fmt_rate_ci(15, 900, digits = 2, deff = design_effect(0.05, 25), lang = "en")
#> [1] "0.66%–3.43%"
```
