# Two-column information table

For document control blocks, signature blocks and similar label–value
lists: no header row, labels in bold on the left, a rule above and
below, Times New Roman, full text width. Labels can be
[`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
keys.

## Usage

``` r
info_table(
  labels,
  values,
  translate = TRUE,
  lang = get_lang(),
  width = 1,
  font_family = "Times New Roman",
  font_size = 11
)
```

## Arguments

- labels:

  Row labels.

- values:

  Values, the same length as `labels`.

- translate:

  Look the labels up with
  [`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md)?
  Labels without a translation are kept as given.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- width:

  Table width as a proportion of the text width.

- font_family, font_size:

  Font for the whole table. Reports in Word use Times New Roman, so that
  is the default.

## Value

A flextable.

## Examples

``` r
info_table(c("doc_id", "version", "prepared_by"),
           c("SER-2026-01-EN", "0.1", "P. Alaburda"), lang = "en")


.cl-624cc7e2{table-layout:auto;width:100%;}.cl-62405dae{font-family:'Times New Roman';font-size:11pt;font-weight:bold;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-62405db8{font-family:'Times New Roman';font-size:11pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-62458158{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:3pt;padding-top:3pt;padding-left:5pt;padding-right:5pt;line-height: 1;background-color:transparent;}.cl-6245af02{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6245af16{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6245af20{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6245af21{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6245af2a{background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6245af34{background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}


Document ID
```

SER-2026-01-EN

Version

0.1

Prepared by

P. Alaburda
