# Format p values

Reports exact p values to three decimals and anything smaller than that
as `< 0,001` (`< .001` in English). English output follows APA style and
drops the leading zero; Lithuanian output keeps it, as Lithuanian
journals do.

## Usage

``` r
fmt_p(
  p,
  digits = 3,
  lang = get_lang(),
  prefix = FALSE,
  leading_zero = lang == "lt",
  na = NA_character_
)
```

## Arguments

- p:

  A numeric vector of p values between 0 and 1.

- digits:

  Number of decimals. The smallest value reported exactly is
  `10^-digits`.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- prefix:

  Add `p = ` / `p < ` in front, for use inside a sentence.

- leading_zero:

  Keep the zero before the decimal mark? Defaults to `TRUE` for
  Lithuanian and `FALSE` for English (APA).

- na:

  Text for missing values.

## Value

A character vector the same length as `p`.

## Examples

``` r
fmt_p(c(0.5, 0.0312, 0.0004, NA))
#> [1] "0,500"   "0,031"   "< 0,001" NA       
fmt_p(0.0312, lang = "en", prefix = TRUE)
#> [1] "p = .031"
```
