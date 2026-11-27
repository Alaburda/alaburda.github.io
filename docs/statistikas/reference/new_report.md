# Start a new report

Creates a folder with a report skeleton in the statistikas.lt house
style: a title page
([`cover_page()`](https://alaburda.github.io/statistikas/reference/cover_page.md)),
the sections "Study design, objectives and primary outcome",
"Statistical methods", "Results", "Conclusions", "Signature" and
"References", and the Word reference document (Times New Roman, A4, a
header with the title and document ID and a footer with page numbers).
Render it with
[`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md),
not the Quarto Render button: that fills in the header and footer and
updates the fields.

## Usage

``` r
new_report(
  path,
  title = c(en = "Statistical Evaluation Report", lt = "Statistinio vertinimo ataskaita"),
  subtitle = "",
  client = "",
  author = "Paulius Alaburda",
  lang = get_lang(),
  doc_id = "",
  open = FALSE
)
```

## Arguments

- path:

  Folder to create. It must not exist or must be empty.

- title:

  Report title, e.g. "Statistical Evaluation Report". For two languages,
  a named vector `c(en = "...", lt = "...")`; a single title is used for
  both.

- subtitle:

  Study or product title, shown in the box on the title page. Named by
  language like `title`, or one for both.

- client:

  Client name for the title page. Named by language like `title`, or one
  for both.

- author:

  Author shown in the "Prepared by" block and the signature.

- lang:

  `"lt"`, `"en"`, or both for a bilingual report.

- doc_id:

  Document number shown in the page header, e.g. the contract number.
  Bilingual reports add `-EN` / `-LT`.

- open:

  Open the `.qmd` file(s) in RStudio afterwards, when available?

## Value

The paths of the new `.qmd` files, invisibly.

## Details

Every report gets the same three parts: `analysis.R` computes every
number, table and figure once, `strings.yml` holds the table and figure
labels in both languages (see
[`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
and
[`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)),
and one `.qmd` file per language holds the prose. With one language the
`.qmd` is named after the title; with `lang = c("en", "lt")` you get
`<title>_en.qmd` and `<title>_lt.qmd`, checked against each other by
[`check_parity()`](https://alaburda.github.io/statistikas/reference/check_parity.md).

The example analysis (defects in boxed units, pooled and hierarchical)
is there to show the pattern; replace it with the study data.

## Examples

``` r
dir <- file.path(tempdir(), "ser")
new_report(dir, title = "Statistical Evaluation Report",
           subtitle = "Transport validation of product X",
           client = "UAB Example", lang = "en", doc_id = "SER-2026-01")
#> Created C:\Users\alabu\AppData\Local\Temp\RtmpKyOY9D/ser/statistical-evaluation-report.qmd
list.files(dir)
#> [1] "analysis.R"                        "reference.docx"                   
#> [3] "statistical-evaluation-report.qmd" "strings.yml"                      

dir2 <- file.path(tempdir(), "ser-bilingual")
new_report(dir2, title = c(en = "Statistical Evaluation Report",
                           lt = "Statistinio vertinimo ataskaita"),
           lang = c("en", "lt"), doc_id = "SER-2026-02")
#> Created C:\Users\alabu\AppData\Local\Temp\RtmpKyOY9D/ser-bilingual/statistical-evaluation-report_en.qmd, C:\Users\alabu\AppData\Local\Temp\RtmpKyOY9D/ser-bilingual/statistical-evaluation-report_lt.qmd
list.files(dir2)
#> [1] "analysis.R"                          
#> [2] "reference.docx"                      
#> [3] "statistical-evaluation-report_en.qmd"
#> [4] "statistical-evaluation-report_lt.qmd"
#> [5] "strings.yml"                         
```
