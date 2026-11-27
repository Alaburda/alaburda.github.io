# Format numbers for a report

Rounds to a fixed number of decimals and keeps trailing zeros, so
columns line up (`2.50`, not `2.5`). Lithuanian output uses a decimal
comma.

## Usage

``` r
fmt_num(
  x,
  digits = 2,
  lang = get_lang(),
  big_mark = NULL,
  leading_zero = TRUE,
  na = NA_character_
)
```

## Arguments

- x:

  A numeric vector.

- digits:

  Number of decimals.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- big_mark:

  Thousands separator. Defaults to a non-breaking space for Lithuanian
  and a comma for English; use `""` for none.

- leading_zero:

  Keep the zero before the decimal mark? Set to `FALSE` for statistics
  that cannot exceed 1, as APA style asks (`.45`).

- na:

  Text for missing values.

## Value

A character vector the same length as `x`.

## Examples

``` r
fmt_num(c(3.14159, 1234.5, NA))
#> [1] "3,14"     "1 234,50" NA        
fmt_num(0.4512, lang = "en", leading_zero = FALSE)
#> [1] ".45"
```
