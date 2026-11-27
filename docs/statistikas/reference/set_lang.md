# Report language

Formatting functions take a `lang` argument that defaults to the
`statistikas.lang` option, so a whole report can switch language with
one call. Lithuanian (`"lt"`) uses a decimal comma and a space between
thousands; English (`"en"`) uses a decimal point and a comma.

## Usage

``` r
set_lang(lang = c("lt", "en"))

get_lang()
```

## Arguments

- lang:

  `"lt"` or `"en"`.

## Value

`set_lang()` returns the previous language invisibly; `get_lang()`
returns the current one.

## Examples

``` r
old <- set_lang("en")
fmt_num(1234.5)
#> [1] "1,234.50"
set_lang(old)
```
