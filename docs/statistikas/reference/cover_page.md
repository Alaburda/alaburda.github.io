# Title page for a Word report

The statistikas.lt title page used in client reports: the client on top,
the client's logo centred, the report title in capitals, the study title
in a box, and a "Prepared by" block with contact details, followed by a
page break. Call it in the first chunk of the report; the front matter
should then have no `title`, `author` or `date` (they would print
Pandoc's own title block above it) and set `header-left` for the page
header instead.

## Usage

``` r
cover_page(
  title,
  subtitle = NULL,
  client = NULL,
  logo = NULL,
  logo_width = "2.4in",
  prepared_by = "Paulius Alaburda",
  details = NULL,
  client_label = tr("customer", lang = lang),
  lang = get_lang()
)
```

## Arguments

- title:

  Report title, e.g. "Statistical Evaluation Report". Printed in
  capitals.

- subtitle:

  Study or product title, shown in the box. `NULL` or `""` for none (as
  for `client` and `logo`).

- client:

  Client name, shown on top after `client_label`. `NULL` for none.

- logo:

  Path to the client's logo (PNG or JPEG), relative to the report.

- logo_width:

  Logo width, e.g. `"2.4in"`.

- prepared_by:

  Lines of the "Prepared by" block: name (in bold), then role, contact
  details and so on.

- details:

  Named character vector of further lines, e.g.
  `c(doc_id = "SER-1", version = "0.1")`; names are looked up with
  [`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md).

- client_label:

  Label before the client; defaults to "Customer" / "Užsakovas".

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

Markdown, for a chunk's output
([`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)).

## Details

The layout comes from paragraph styles in the package's reference
document ("Cover Client", "Cover Logo", "Cover Title", "Cover Box",
"Cover Text").

## Examples

``` r
cover_page("Statistical Evaluation Report", "Transport validation of X",
           client = "UAB Example", lang = "en",
           prepared_by = c("Paulius Alaburda", "Biostatistician", "info@statistikas.lt"))
#> [1] "::: {custom-style=\"Cover Client\"}\n**Customer:** UAB Example\n:::\n\n::: {custom-style=\"Cover Title\"}\nStatistical Evaluation Report\n:::\n\n::: {custom-style=\"Cover Box\"}\nTransport validation of X\n:::\n\n::: {custom-style=\"Cover Text\"}\n**Prepared by:**\n:::\n\n::: {custom-style=\"Cover Text\"}\n**Paulius Alaburda**\\\nBiostatistician\\\ninfo@statistikas.lt\n:::\n\n```{=openxml}\n<w:p><w:r><w:br w:type=\"page\" /></w:r></w:p>\n```\n"
#> attr(,"class")
#> [1] "knit_asis"
#> attr(,"knit_cacheable")
#> [1] NA
```
