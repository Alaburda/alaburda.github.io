# Convert a Word document to PDF

Uses Microsoft Word through PowerShell on Windows, so fonts, tables and
page breaks match what Word shows; elsewhere, or when Word is missing,
it falls back to LibreOffice (`soffice`).

## Usage

``` r
docx_to_pdf(docx, pdf = sub("[.]docx$", ".pdf", docx))
```

## Arguments

- docx:

  Path to a `.docx` file.

- pdf:

  Path of the PDF to write.

## Value

The PDF path, invisibly.
