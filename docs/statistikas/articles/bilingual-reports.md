# Bilingual reports

Lithuanian manufacturers file English reports in their technical
documentation and sometimes want a Lithuanian copy. Which languages a
contract needs is agreed per contract; the package handles one or both
the same way.

## One analysis, two files of prose

``` r
dir <- file.path(tempdir(), "ser-bilingual")
new_report(dir,
           title = c(en = "Statistical Evaluation Report",
                     lt = "Statistinio vertinimo ataskaita"),
           subtitle = c(en = "Transport validation of product X",
                        lt = "Gaminio X transportavimo validacija"),
           client = "UAB Example",
           lang = c("en", "lt"), doc_id = "SER-2026-04")
#> Created C:\Users\alabu\AppData\Local\Temp\RtmpywHEKH/ser-bilingual/statistical-evaluation-report_en.qmd, C:\Users\alabu\AppData\Local\Temp\RtmpywHEKH/ser-bilingual/statistical-evaluation-report_lt.qmd
list.files(dir)
#> [1] "analysis.R"                          
#> [2] "reference.docx"                      
#> [3] "statistical-evaluation-report_en.qmd"
#> [4] "statistical-evaluation-report_lt.qmd"
#> [5] "strings.yml"
```

Both `.qmd` files `source("analysis.R")` after
[`set_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md),
so every number, table and figure is computed once and printed in the
language of the file that asked for it. Document IDs get `-EN` / `-LT`.

## Labels: `strings.yml` and `tr()`

Short texts used by tables and figures live in `strings.yml`, one key
per label:

``` yaml
tt_overview:
  en: "Defect rates by shipping box"
  lt: "Defektų dažniai pagal transportavimo dėžę"
shipping_box: {en: "Shipping box", lt: "Transportavimo dėžė"}
units_of:     {en: "%s units",     lt: "%s vienetai"}
```

``` r
f <- file.path(dir, "strings.yml")
cat('units_of: {en: "%s units", lt: "%s vienetai"}\n', file = f, append = TRUE)
load_strings(f)
tr("shipping_box", lang = "lt")
#> [1] "Transportavimo dėžė"
tr(c("shipping_box", "all_boxes"), lang = "en")
#> [1] "Shipping box" "All boxes"
tr("units_of", 600, lang = "lt")
#> [1] "600 vienetai"
```

Common labels (document control, “95% CI”, “Total”, “Defects”, “95% CI,
pooled”, …) are built in, so they need not be repeated.

Categories that come from the data, such as defect types in a laboratory
report, are translated with
[`tr_values()`](https://alaburda.github.io/statistikas/reference/tr_values.md)
and a key prefix:

``` r
cat('defect_Crushed: {en: "Crushed", lt: "Sutraiškyta"}\n', file = f, append = TRUE)
load_strings(f)
tr_values(c("Crushed", "Abrasion"), prefix = "defect_", lang = "lt")
#> [1] "Sutraiškyta" "Abrasion"
```

Values without a label are kept as they are.

## Numbers in Lithuanian

``` r
set_lang("lt")
fmt_num(1234.5, 1)
#> [1] "1 234,5"
fmt_pct(0.0467, 2)
#> [1] "4,67 %"
fmt_ci(0.0192, 0.0932, 2)
#> [1] "1,92–9,32 %"
fmt_rate_ci(0, 600, 2)
#> [1] "0–0,50 %"
fmt_p(0.0004)
#> [1] "< 0,001"
```

Table and figure numbers also follow the language: “1 lentelė”, “1
pav.”. In the text write `` `r tab_no("overview")` `` lentelėje, so the
case ending stays in the prose.

``` r
set_numbering(tables = "overview", figures = "byship")
fig_caption("byship", "Defektų dažniai pagal transportavimo dėžę")
#> [1] "**1 pav.** *Defektų dažniai pagal transportavimo dėžę*"
set_lang("en")
```

## Keeping the versions in step

[`check_parity()`](https://alaburda.github.io/statistikas/reference/check_parity.md)
compares the two files: heading levels, chunk labels, styled blocks
(reviewer notes, callouts) and the order in which table and figure keys
are used.
[`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
runs it for every `*_en.qmd` / `*_lt.qmd` pair before rendering.

``` r
qmd <- file.path(dir, c("statistical-evaluation-report_en.qmd",
                        "statistical-evaluation-report_lt.qmd"))
check_parity(qmd[1], qmd[2])
#> statistical-evaluation-report_en.qmd and statistical-evaluation-report_lt.qmd have the same structure.
```

## Lithuanian style

- Non-breaking space before `%` and as the thousands separator
  (`fmt_*()` does it); in `strings.yml` type it yourself (`95 % PI`).
- Terms from English: “vidinės klasės koreliacijos koeficientas (angl.
  *intraclass correlation coefficient*, ICC)”.
- Quotation marks „…“.
- Section headings of the template: “Tyrimo planas, tikslai ir
  pagrindinė baigtis”, “Statistiniai metodai”, “Rezultatai”, “Išvados”,
  “Parašas”, “Literatūra”.
