# Writing a client report

Client reports (statistical evaluation reports, statistical analysis
reports) are delivered as Word documents. This article goes from an
empty folder to the `.docx` the client receives.

## Start the project

``` r
dir <- file.path(tempdir(), "2026-12-client")
new_report(dir,
           title = "Statistical Evaluation Report",
           subtitle = "Transport validation of product X (ASTM D4169, DC13)",
           client = "UAB Example",
           lang = "en",
           doc_id = "SER-2026-03")
#> Created C:\Users\alabu\AppData\Local\Temp\RtmpE7k7nf/2026-12-client/statistical-evaluation-report.qmd
list.files(dir)
#> [1] "analysis.R"                        "reference.docx"                   
#> [3] "statistical-evaluation-report.qmd" "strings.yml"
```

| File | What goes in it |
|----|----|
| `analysis.R` | Data, every number, every table and figure (as functions) |
| `strings.yml` | Table titles, notes, column headings, axis titles, in English and Lithuanian |
| `statistical-evaluation-report.qmd` | The prose, with inline R for the numbers |
| `reference.docx` | Word styles: Times New Roman, A4, header and footer, title page styles |

Keeping computation in `analysis.R` means the `.qmd` reads like the
report and a second language version costs only the prose
([`vignette("bilingual-reports")`](https://alaburda.github.io/statistikas/articles/bilingual-reports.md)).
The template already contains a small example analysis of defects in
boxed units; replace it with the study data.

## Structure

The template has the sections used since the 2026 validation reports:

1.  **Study design, objectives and primary outcome**: the design and the
    intervention, how units were grouped, the objective as one sentence,
    the primary and secondary outcomes with their definitions.
2.  **Statistical methods**: estimators with their formulas (“where *n*
    is the number of units …”), how clustering was handled, the tests,
    and a paragraph of reporting conventions (decimals, two-sided 5%
    level, p values below .001, R version).
3.  **Results**: the first table appears here. One subsection per
    outcome when there are several.
4.  **Conclusions**: a numbered list, one point per outcome, each with
    the estimate and its interval.
5.  **Signature** and **References** (unnumbered).

Leave out what the client does not need to make a decision: sections on
how the data were extracted or cleaned, data descriptions, “Discussion
and limitations”, appendices with listings, file hashes or session
information, and tables that only repeat a sentence.

## Writing

- Write every abbreviation in full on first use, with the abbreviation
  in parentheses: “relative humidity (RH)”, then “RH”. In Lithuanian,
  terms from English as “(angl. *intraclass correlation coefficient*,
  ICC)”.
- Plain declarative sentences in the past tense: the result, then at
  most one line of interpretation. No “In other words”, no justifying
  every statement, no repeated caveats, little bold.
- The objective is a sentence, not a list.
- Refer to tables and figures (“Table 2”), not to section numbers.
- State results with authority: “With 95% confidence, no more than 1 in
  200 units would fail under the test conditions.”
- “Pooled” and “hierarchical” for analyses that treat units as
  independent or as clustered.

## Title page

The first chunk after setup draws the title page:

``` r
cover_page("Statistical Evaluation Report",
           "Transport validation of product X (ASTM D4169, DC13)",
           client = "UAB Example",
           logo = "logo_client.png",
           prepared_by = c("Paulius Alaburda", tr("biostatistician"),
                           "info@statistikas.lt"),
           details = c(doc_id = params$doc_id, version = params$version,
                       date = "2026-12-01"))
```

The client’s name sits on top, then the logo, the report title in
capitals, the study title in a box and the “Prepared by” block, followed
by a page break. Because of it, the front matter has no `title`,
`author` or `date`; `header-left` gives the page header its title
instead.

## Numbers in the text

Write numbers with inline R so the text and the tables never disagree:

``` markdown
Defects were found in `r x` of `r fmt_num(N, 0)` units (`r fmt_pct(x / N, 2)`;
Table `r tab_no("overview")`).
```

## Tables and figures

List them once in `analysis.R`, in order of appearance:

``` r
set_numbering(tables = c("overview", "sensitivity"), figures = c("byship"))
tab_no("sensitivity")
#> [1] 2
fig_caption("byship", "Defect rates by shipping box with 95% CIs", lang = "en")
#> [1] "**Figure 1.** *Defect rates by shipping box with 95% CIs*"
```

A table function then takes its number and title from the key, the title
coming from `tt_<key>` in `strings.yml`:

``` r
tbl_overview <- function() {
  as_apa_flextable(df, key = "overview", note = tr("tn_overview"),
                   col_names = tr(c("shipping_box", "defects", "rate", "ci_pooled")))
}
```

and a figure chunk gets its caption from
[`fig_caption()`](https://alaburda.github.io/statistikas/reference/fig_caption.md):

```` markdown
```{r}
#| label: byship
#| fig-cap: !expr fig_caption("byship", tr("ft_byship"))
fig_byship()
```
````

Adding a table means adding its key to
[`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md);
every number in the text and captions follows.

## Signature and references

``` r
info_table(c("prepared_by", "signature", "date"),
           c("Paulius Alaburda, biostatistician", "", ""), lang = "en")
```

|             |                                   |
|-------------|-----------------------------------|
| Prepared by | Paulius Alaburda, biostatistician |
| Signature   |                                   |
| Date        |                                   |

References are typed in APA style under `# References {.unnumbered}`.

## Render

``` r
render_report(dir)                              # Word
render_report(dir, formats = c("docx", "pdf"))  # and a PDF, when asked for
```

[`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
runs Quarto, fills in the page header (title; document ID and version)
and footer (“Confidential”; “Page 1 of 9”), and on Windows lets Word
update the fields. Render with it rather than the Quarto Render button,
which leaves the header and footer empty.

Before sending, open the document and look at every page: tables on one
page with their title and note, figures readable at print size, every
abbreviation defined.

## Draft notes

A paragraph in the “Reviewer Note” style stands out in drafts; delete it
before release.

``` markdown
::: {custom-style="Reviewer Note"}
Check the lot numbers with the client.
:::
```
