# Translate values found in the data

Looks up each value as `prefix` + the value made into a syntactic name
(see [`make.names()`](https://rdrr.io/r/base/make.names.html)); values
without a label are returned unchanged. Useful for categories written in
the source data, e.g. defect types in a laboratory report:
`defect_Crushed: {en: "Crushed", lt: "Sutraiškyta"}`.

## Usage

``` r
tr_values(x, prefix, lang = get_lang())
```

## Arguments

- x:

  A character vector.

- prefix:

  Key prefix.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

A character vector the same length as `x`.

## Examples

``` r
tr_values(c("Overall", "Something else"), prefix = "", lang = "lt")
#> [1] "Overall"        "Something else"
```
