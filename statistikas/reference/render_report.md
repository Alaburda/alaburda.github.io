# Render reports to Word

Runs Quarto for the Word version, fills in the page header and footer
(title, document ID and version from the front matter; "Page 1 of 9" or
"Puslapis 1 iš 9") and lets Word update the table of contents and page
fields. With `formats = c("docx", "pdf")` it also saves a PDF made from
that same Word file, so the PDF looks exactly like the document the
client opens. Word does this on Windows; elsewhere, or when Word is
missing, LibreOffice writes the PDF and fields are updated when the
document is opened.

## Usage

``` r
render_report(
  input = ".",
  formats = "docx",
  quiet = TRUE,
  update_fields = TRUE
)
```

## Arguments

- input:

  `.qmd` file(s) or a folder.

- formats:

  Any of `"docx"` (default), `"pdf"` and `"html"`. `"pdf"` needs
  `"docx"` and adds it if missing.

- quiet:

  Hide Quarto's progress output?

- update_fields:

  Let Word update the table of contents and other fields and save the
  `.docx` (Windows with Word only)?

## Value

A list with one named character vector of written files per report,
invisibly.

## Details

Give a folder to render every report in it. English and Lithuanian
versions (`*_en.qmd`, `*_lt.qmd`) are checked with
[`check_parity()`](https://alaburda.github.io/statistikas/reference/check_parity.md)
first.

Front matter fields used for the header and footer: `title`, `lang`,
`params: doc_id`, `params: version`, `footer` (e.g. `"Confidential"`),
and `header-left` / `header-right` to override the defaults.
