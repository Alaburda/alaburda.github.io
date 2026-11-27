# gtsummary theme for reports

Sets gtsummary to format p values with
[`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md)
and numbers with the decimal and thousands marks of the report language.
Call it once at the top of a report;
[`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md)
then translates the remaining English labels for Lithuanian output.

## Usage

``` r
theme_gtsummary_statistikas(lang = get_lang(), set = TRUE)
```

## Arguments

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- set:

  Apply the theme now? If `FALSE`, the theme list is only returned.

## Value

The theme list, invisibly.

## Examples

``` r
if (requireNamespace("gtsummary", quietly = TRUE)) {
  theme_gtsummary_statistikas("lt")
  gtsummary::reset_gtsummary_theme()
}
```
