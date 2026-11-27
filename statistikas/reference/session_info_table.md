# Software versions as a table

A computational record for a report appendix: R, the platform and the
versions of the packages that produced the results, laid out like
[`info_table()`](https://alaburda.github.io/statistikas/reference/info_table.md).
Quality agreements for regulated work usually ask for the software name
and version; this gives it without pasting
[`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html).

## Usage

``` r
session_info_table(
  packages = NULL,
  lang = get_lang(),
  width = 1,
  font_family = "Times New Roman",
  font_size = 11
)
```

## Arguments

- packages:

  Packages to list. Defaults to the attached packages other than base R.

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
session_info_table(c("statistikas", "flextable"), lang = "en")


.cl-65e27c76{table-layout:auto;width:100%;}.cl-65d52152{font-family:'Times New Roman';font-size:11pt;font-weight:bold;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-65d52166{font-family:'Times New Roman';font-size:11pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-65d94886{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:3pt;padding-top:3pt;padding-left:5pt;padding-right:5pt;line-height: 1;background-color:transparent;}.cl-65d96b40{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-65d96b54{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-65d96b55{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-65d96b5e{background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(191, 191, 191, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-65d96b68{background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-65d96b72{background-color:transparent;vertical-align: top;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(191, 191, 191, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}


R
```

R version 4.4.1 (2024-06-14 ucrt)

Platform

x86_64-w64-mingw32

Operating system

Windows 11 x64 (build 26200)

statistikas

0.5.0

flextable

0.9.10
