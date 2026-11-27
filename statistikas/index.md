# statistikas

Helpers for statistikas.lt client projects: numbers, percentages and p
values written the way Lithuanian and English reports write them, APA
tables and charts in the house style, statistics for validation data
(zero-failure bounds, clustered units), and a report template rendered
to Word.

Documentation: <https://alaburda.github.io/statistikas/>

``` r
# install.packages("pak")
pak::pak("Alaburda/statistikas")
```

## Formatting

``` r
library(statistikas)

fmt_p(c(0.5, 0.0312, 0.0004))
#> "0,500" "0,031" "< 0,001"
fmt_num(c(3.14159, 1234.5))
#> "3,14" "1 234,50"                       # non-breaking spaces

set_lang("en")                              # switch a whole report
fmt_p(0.0312, prefix = TRUE)                #> "p = .031"
fmt_pct(0.0467, 2)                          #> "4.67%"
fmt_rate_ci(c(0, 25), 600, digits = 2)      #> "0–0.50%" "2.71%–6.09%"
```

## Validation statistics

``` r
zero_failure_bound(600)                     # 0 failures in 600: one-sided 95% upper bound, 0.50%
one_in(zero_failure_bound(600))             # "no more than 1 in 200"
success_run_n(1 - 0.005)                    # units to show a rate below 0.5%: 598
rho <- icc_binary(c(0, 1, 0, 2, 3, 9, 2, 4, 1, 0, 2, 1), m = 50)
zero_failure_bound(600 / design_effect(rho, 50))   # hierarchical analysis
```

## Tables and charts

``` r
as_apa_flextable(df, key = "overview", col_names = tr(c("shipping_box", "defects", "rate")),
                 note = tr("tn_overview"))

ggplot(d, aes(box, rate, fill = box)) +
  geom_col(colour = "black", linewidth = 0.3) +
  scale_fill_statistikas() +                # MetBrewer Egypt
  scale_y_continuous(labels = label_pct()) +
  theme_statistikas(grid = "y")             # theme_bw base, Times New Roman, legend below
```

## Reports

``` r
new_report("2026-12-client", subtitle = "Transport validation of product X",
           client = "UAB Example", lang = "en", doc_id = "SER-2026-03")
render_report("2026-12-client")             # Word; formats = c("docx", "pdf") adds a PDF
```

The skeleton has a title page, the sections “Study design, objectives
and primary outcome”, “Statistical methods”, “Results”, “Conclusions”,
“Signature” and “References”, an `analysis.R` that computes every
number, table and figure, and a `strings.yml` of labels in both
languages. With `lang = c("en", "lt")` you get one `.qmd` per language
over the same analysis.

See the articles:

- [Writing a client
  report](https://alaburda.github.io/statistikas/articles/client-reports.html)
- [Tables and
  charts](https://alaburda.github.io/statistikas/articles/tables-and-charts.html)
- [Validation
  statistics](https://alaburda.github.io/statistikas/articles/validation-statistics.html)
- [Bilingual
  reports](https://alaburda.github.io/statistikas/articles/bilingual-reports.html)
