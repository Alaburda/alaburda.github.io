# Get started

statistikas holds the helpers used in every statistikas.lt client
project: numbers written the way Lithuanian and English reports write
them, APA tables and charts in the house style, statistics for
validation data, and a report template that renders to Word.

``` r
library(statistikas)
```

## One switch for the language

Every formatting function takes `lang`, and defaults to the language set
once per report with
[`set_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

``` r
set_lang("lt")
fmt_num(1234.567, 1)
#> [1] "1 234,6"
fmt_pct(0.0467, 2)
#> [1] "4,67 %"
fmt_p(c(0.0432, 0.0004))
#> [1] "0,043"   "< 0,001"

set_lang("en")
fmt_num(1234.567, 1)
#> [1] "1,234.6"
fmt_pct(0.0467, 2)
#> [1] "4.67%"
fmt_p(c(0.0432, 0.0004))
#> [1] ".043"   "< .001"
fmt_p(0.0432, prefix = TRUE)
#> [1] "p = .043"
```

Lithuanian output uses the decimal comma, a non-breaking space before
`%` and as the thousands separator, and `< 0,001` for small p values.
English output follows APA: no leading zero for p values.

## Intervals and rates

``` r
fmt_ci(0.0192, 0.0932)
#> [1] "1.9%–9.3%"
binom_ci(25, 600)
#>    x   n   estimate      lower      upper
#> 1 25 600 0.04166667 0.02714295 0.06089598
fmt_rate_ci(c(0, 25), 600, digits = 2)
#> [1] "0–0.50%"     "2.71%–6.09%"
```

[`fmt_rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
follows the convention of the validation reports: an exact 95%
confidence interval, or from 0 to the one-sided upper bound when nothing
failed.
[`vignette("validation-statistics")`](https://alaburda.github.io/statistikas/articles/validation-statistics.md)
covers the rest.

## A table and a chart

``` r
d <- data.frame(box = c("A", "B", "C"), n = 200, defects = c(3, 18, 4))
d$rate <- fmt_pct(d$defects / d$n, 2)
d$ci <- fmt_rate_ci(d$defects, d$n, digits = 2)

as_apa_flextable(d, number = 1, title = "Defects by shipping box",
                 col_names = c("Box", "n", "Defects", "Rate", "95% CI"),
                 note = "Exact 95% CIs.")
```

| Table 1                 |     |         |       |              |
|-------------------------|-----|---------|-------|--------------|
| Defects by shipping box |     |         |       |              |
| Box                     | n   | Defects | Rate  | 95% CI       |
| A                       | 200 | 3       | 1.50% | 0.31%–4.32%  |
| B                       | 200 | 18      | 9.00% | 5.42%–13.85% |
| C                       | 200 | 4       | 2.00% | 0.55%–5.04%  |
| Exact 95% CIs.          |     |         |       |              |
|                         |     |         |       |              |

``` r
library(ggplot2)
#> Warning: package 'ggplot2' was built under R version 4.4.3
ci <- rate_ci(d$defects, d$n)
ci$box <- d$box

ggplot(ci, aes(box, estimate, fill = box)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.18, linewidth = 0.4) +
  geom_point(shape = 21, size = 2.8, colour = "black", show.legend = FALSE) +
  scale_fill_statistikas() +
  scale_y_continuous(labels = label_pct(), limits = c(0, NA)) +
  labs(x = "Shipping box", y = "Defect rate") +
  theme_statistikas(grid = "y")
```

![Defect rates with 95% confidence intervals for shipping boxes A, B and
C; box B is
highest.](statistikas_files/figure-html/unnamed-chunk-6-1.png)

## A report

``` r
new_report("2026-12-client", subtitle = "Transport validation of product X",
           client = "UAB Example", lang = "en", doc_id = "SER-2026-03")
render_report("2026-12-client")
```

[`vignette("client-reports")`](https://alaburda.github.io/statistikas/articles/client-reports.md)
walks through the report from the first draft to the Word file the
client receives.

## Where next

- [`vignette("client-reports")`](https://alaburda.github.io/statistikas/articles/client-reports.md):
  report structure, title page, numbering and rendering.
- [`vignette("tables-and-charts")`](https://alaburda.github.io/statistikas/articles/tables-and-charts.md):
  APA tables, grouped rows, the chart theme and palettes.
- [`vignette("validation-statistics")`](https://alaburda.github.io/statistikas/articles/validation-statistics.md):
  zero-failure bounds, “1 in X”, clustering and effective sample size.
- [`vignette("bilingual-reports")`](https://alaburda.github.io/statistikas/articles/bilingual-reports.md):
  one analysis, English and Lithuanian prose.
