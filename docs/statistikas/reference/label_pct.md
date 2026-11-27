# Axis labels in the report language

Label functions for ggplot2 scales that format with
[`fmt_pct()`](https://alaburda.github.io/statistikas/reference/fmt_pct.md)
and
[`fmt_num()`](https://alaburda.github.io/statistikas/reference/fmt_num.md),
so axes use the decimal comma and `%` spacing of Lithuanian reports and
the decimal point of English ones, like the text and tables.

## Usage

``` r
label_pct(digits = NULL, each = FALSE, lang = NULL)

label_num(digits = NULL, each = FALSE, lang = NULL)
```

## Arguments

- digits:

  Decimals, or `NULL` for as many as the breaks need (up to 4).

- each:

  With `digits = NULL`, choose the decimals for each break separately
  rather than one number of decimals for the whole axis?

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

A function for the `labels` argument of a scale.

## Details

With `digits = NULL` the labels get just enough decimals to show every
break exactly: breaks of 0.25% steps print as `0.25%` rather than
`0.3%`, and whole-number breaks print without decimals. `each = TRUE`
decides this per break, which suits log scales (`0`, `0.001`, `0.01`,
`0.1`, `1`).

## Examples

``` r
library(ggplot2)
#> Warning: package 'ggplot2' was built under R version 4.4.3
d <- data.frame(box = c("A", "B", "C"), rate = c(0.0061, 0.0884, 0.0457))
ggplot(d, aes(box, rate)) +
  geom_col(fill = statistikas_pal(n = 1), colour = "black", width = 0.6) +
  scale_y_continuous(labels = label_pct(lang = "lt")) +
  theme_statistikas(grid = "y")


label_pct()(c(0, 0.0025, 0.005, 0.0075))
#> [1] "0,00 %" "0,25 %" "0,50 %" "0,75 %"
label_num(each = TRUE)(c(0, 0.001, 0.01, 0.1, 1))
#> [1] "0"     "0,001" "0,01"  "0,1"   "1"    
```
