# Check that two language versions of a report match

Bilingual reports have one `.qmd` file per language with the same
structure. `check_parity()` compares the two files and reports the first
difference in each of: heading levels, code chunk labels, styled blocks
(`custom-style`, e.g. reviewer notes, and callouts), and the order of
table and figure keys used with
[`tab_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md),
[`fig_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)
and
[`fig_caption()`](https://alaburda.github.io/statistikas/reference/fig_caption.md).
[`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
runs it automatically for `*_en.qmd` / `*_lt.qmd` pairs.

## Usage

``` r
check_parity(en, lt, quiet = FALSE)
```

## Arguments

- en, lt:

  Paths to the English and Lithuanian `.qmd` files.

- quiet:

  Suppress the messages?

## Value

A character vector of differences (empty when the files match),
invisibly.
