# Publication-style (APA) tables for Word

Converts a gtsummary table or a data frame to a flextable laid out the
way journals and APA style expect: rules only above and below the header
and at the foot of the table, no shading, no vertical lines. The table
number and title go above the table, notes below. For Lithuanian output
the standard gtsummary labels and footnotes are translated.

## Usage

``` r
as_apa_flextable(
  x,
  number = NULL,
  title = NULL,
  note = NULL,
  lang = get_lang(),
  font_family = "Times New Roman",
  font_size = 11,
  width = NULL,
  note_label = FALSE,
  key = NULL,
  col_names = NULL,
  group_rows = attr(x, "group_rows")
)
```

## Arguments

- x:

  A gtsummary table (`tbl_summary()`, `tbl_regression()`, ...) or a data
  frame.

- number:

  Table number, shown above the title ("Table 1", or the Lithuanian
  equivalent). `NULL` for none.

- title:

  Table title, shown in italics. `NULL` for none.

- note:

  A note under the table, in italics.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

- font_family, font_size:

  Font for the whole table. Reports in Word use Times New Roman, so that
  is the default.

- width:

  Table width as a proportion of the text width, e.g. `1` for a table
  with long text that should wrap within the page. `NULL` (default)
  sizes the table to its content.

- note_label:

  `TRUE` to start the note with an upright `Note.` / `Pastaba.` as in
  APA style; `FALSE` (default, the statistikas.lt style) for the note
  alone in italics.

- key:

  A table key given to
  [`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md).
  The number then defaults to `tab_no(key)` and the title to the label
  `tt_<key>` from `strings.yml` (when there is one), so a report's table
  code reads `as_apa_flextable(df, key = "overview")`.

- col_names:

  Column headings for a data frame, replacing its names (one per
  column).

- group_rows:

  Rows (of a data frame) that head a group: they span the whole table in
  bold, and the rows under them are indented. Defaults to the rows
  marked by
  [`stack_groups()`](https://alaburda.github.io/statistikas/reference/stack_groups.md).

## Value

A flextable.

## Examples

``` r
as_apa_flextable(head(mtcars[, 1:4]), number = 1, title = "Automobiliai")


.cl-5ded3114{table-layout:auto;}.cl-5ddcb406{font-family:'Times New Roman';font-size:11pt;font-weight:bold;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-5ddcb41a{font-family:'Times New Roman';font-size:11pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-5ddcb424{font-family:'Times New Roman';font-size:11pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-5ddcb425{font-family:'Times New Roman';font-size:4pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-5de2ffb4{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:2pt;padding-top:2pt;padding-left:5pt;padding-right:5pt;line-height: 1;background-color:transparent;}.cl-5de2ffc8{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:2pt;padding-top:2pt;padding-left:5pt;padding-right:5pt;line-height: 1;background-color:transparent;}.cl-5de2ffc9{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:0;padding-top:0;padding-left:0;padding-right:0;line-height: 1;background-color:transparent;}.cl-5de326d8{background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(102, 102, 102, 1.00);border-top: 0 solid rgba(102, 102, 102, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de326e2{background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(102, 102, 102, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de326ec{background-color:transparent;vertical-align: middle;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de326ed{background-color:transparent;vertical-align: middle;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 1pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de326f6{background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de326f7{background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de32700{background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de32701{background-color:transparent;vertical-align: middle;border-bottom: 1pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5de32702{background-color:transparent;vertical-align: middle;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}


1 lentelė
```

Automobiliai

mpg

cyl

disp

hp

21.0

6

160

110

21.0

6

160

110

22.8

4

108

93

21.4

6

258

110

18.7

8

360

175

18.1

6

225

105

\# Grouped rows, e.g. one block per component d \<-
[stack_groups](https://alaburda.github.io/statistikas/reference/stack_groups.md)([list](https://rdrr.io/r/base/list.html)(
"Primary packaging" =
[data.frame](https://rdrr.io/r/base/data.frame.html)(box =
[c](https://rdrr.io/r/base/c.html)("All", "A", "B"), x =
[c](https://rdrr.io/r/base/c.html)("0/600", "0/300", "0/300")),
"Secondary packaging" =
[data.frame](https://rdrr.io/r/base/data.frame.html)(box =
[c](https://rdrr.io/r/base/c.html)("All", "A", "B"), x =
[c](https://rdrr.io/r/base/c.html)("9/600", "2/300", "7/300")) ))
as_apa_flextable(d, number = 2, title = "Defects", col_names =
[c](https://rdrr.io/r/base/c.html)("Box", "Defects"), lang = "en")

| Table 2             |         |
|---------------------|---------|
| Defects             |         |
| Box                 | Defects |
| Primary packaging   |         |
| All                 | 0/600   |
| A                   | 0/300   |
| B                   | 0/300   |
| Secondary packaging |         |
| All                 | 9/600   |
| A                   | 2/300   |
| B                   | 7/300   |
|                     |         |

if ([requireNamespace](https://rdrr.io/r/base/ns-load.html)("gtsummary",
quietly = TRUE)) { tbl \<-
gtsummary::[tbl_summary](https://www.danieldsjoberg.com/gtsummary/reference/tbl_summary.html)(mtcars\[,
[c](https://rdrr.io/r/base/c.html)("mpg", "am")\], by = am)
as_apa_flextable(tbl, number = 2, title = "Charakteristikos", lang =
"lt") }

[TABLE]
