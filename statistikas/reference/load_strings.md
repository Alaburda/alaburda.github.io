# Labels in the report language

Bilingual reports keep their table headings, axis titles and other short
labels in a YAML file, one entry per label with an `en` and an `lt`
text:

## Usage

``` r
load_strings(path)

tr(key, ..., lang = get_lang())

has_label(key)
```

## Arguments

- path:

  Path to a YAML file of labels. Its entries override built-in labels
  with the same key.

- key:

  Label key(s). `tr()` is vectorised: `tr(paste0("cond_", c("A", "B")))`
  returns one label per key.

- ...:

  Values substituted into the label with
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html). When you pass
  values, write a literal percent sign in that label as `%%`.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

`tr()`: a character vector, one label per key. `has_label()`: `TRUE` for
keys that have a label. `load_strings()`: the number of labels
available, invisibly.

## Details

    rate:   {en: "Rate", lt: "Dažnis"}
    n_of_N: {en: "%s of %s units", lt: "%s iš %s vienetų"}

`load_strings()` reads such a file (labels shared by all reports, such
as "Document ID" or "95 % CI", are built in), and `tr()` returns a label
in the current report language, so the same table code serves both
language versions of a report.

## Examples

``` r
tr("ci95", lang = "lt")
#> [1] "95 % PI"
tr(c("total", "rate"), lang = "en")
#> [1] "Total" "Rate" 
has_label(c("total", "no_such_label"))
#> [1]  TRUE FALSE

f <- tempfile(fileext = ".yml")
writeLines('units_of: {en: "%s units", lt: "%s vienetai"}', f)
load_strings(f)
tr("units_of", 600, lang = "en")
#> [1] "600 units"
```
