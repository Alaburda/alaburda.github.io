# Format percentages and intervals

`fmt_pct()` turns proportions into percentages: `4.7%` in English,
`4,7 %` in Lithuanian (with a non-breaking space, as Lithuanian style
asks). `fmt_ci()` writes an interval with an en dash: `1.9%–9.3%` /
`1,9–9,3 %`. When a limit is negative the dash would read as a minus, so
the interval is written with "to" / "iki" instead.

## Usage

``` r
fmt_pct(p, digits = 1, lang = get_lang(), na = NA_character_)

fmt_ci(
  lower,
  upper,
  digits = 1,
  percent = TRUE,
  lang = get_lang(),
  na = NA_character_
)
```

## Arguments

- p:

  Proportions (0.047 for 4.7 %).

- digits:

  Number of decimals.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- na:

  Text for missing values.

- lower, upper:

  Interval limits; proportions when `percent = TRUE`.

- percent:

  Are the limits proportions to show as percentages?

## Value

A character vector.

## Examples

``` r
fmt_pct(c(0.0467, 0.003), lang = "lt")
#> [1] "4,7 %" "0,3 %"
fmt_ci(0.0192, 0.0932, lang = "en")
#> [1] "1.9%–9.3%"
fmt_ci(-0.4, 1.25, digits = 2, percent = FALSE, lang = "lt")
#> [1] "-0,40 iki 1,25"
```
