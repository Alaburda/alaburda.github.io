# Tables and charts

## APA tables

[`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md)
turns a data frame or a gtsummary table into an APA table for Word: the
number in bold and the title in italics above, rules only above and
below the column headings and at the foot, no shading, no vertical
lines, Times New Roman. The note goes under the table in italics. Text
columns are left-aligned, numbers centred. Word keeps the table, its
title and its note on one page when they fit.

``` r
d <- data.frame(
  box = c("A", "B", "C"),
  condition = c("-30 °C, 72 h", "+60 °C / 90% RH, 72 h", "+60 °C / 15% RH, 72 h"),
  defects = c("3/200", "18/200", "4/200"),
  rate = fmt_pct(c(3, 18, 4) / 200, 2)
)
as_apa_flextable(d, number = 1, title = "Defects by shipping box",
                 col_names = c("Box", "Conditioning", "Defects", "Rate"),
                 note = "RH, relative humidity.")
```

| Table 1                 |                       |         |       |
|-------------------------|-----------------------|---------|-------|
| Defects by shipping box |                       |         |       |
| Box                     | Conditioning          | Defects | Rate  |
| A                       | -30 °C, 72 h          | 3/200   | 1.50% |
| B                       | +60 °C / 90% RH, 72 h | 18/200  | 9.00% |
| C                       | +60 °C / 15% RH, 72 h | 4/200   | 2.00% |
| RH, relative humidity.  |                       |         |       |
|                         |                       |         |       |

`note_label = TRUE` starts the note with an upright “Note.” as the APA
manual does; the statistikas.lt style leaves it out. `width = 1` makes a
table with long text fill the page width and wrap.

### Grouped rows

Tables such as “for each component: all boxes, then each box” are built
with
[`stack_groups()`](https://alaburda.github.io/statistikas/reference/stack_groups.md).
The heading rows span the table in bold and the rows under them are
indented.

``` r
by_box <- function(x, n) {
  data.frame(box = c("All boxes", "A", "B", "C"),
             defects = paste0(x, "/", n),
             ci = fmt_rate_ci(x, n, digits = 2))
}
stack_groups(list(
  "Primary packaging"   = by_box(c(0, 0, 0, 0), c(600, 200, 200, 200)),
  "Secondary packaging" = by_box(c(25, 3, 18, 4), c(600, 200, 200, 200))
)) |>
  as_apa_flextable(number = 2, title = "Defects by component and shipping box",
                   col_names = c("Component", "Defects", "95% CI"),
                   note = "Exact 95% CIs; with no defects, 0 to the one-sided 95% upper bound.")
```

| Table 2 |  |  |
|----|----|----|
| Defects by component and shipping box |  |  |
| Component | Defects | 95% CI |
| Primary packaging |  |  |
| All boxes | 0/600 | 0–0.50% |
| A | 0/200 | 0–1.49% |
| B | 0/200 | 0–1.49% |
| C | 0/200 | 0–1.49% |
| Secondary packaging |  |  |
| All boxes | 25/600 | 2.71%–6.09% |
| A | 3/200 | 0.31%–4.32% |
| B | 18/200 | 5.42%–13.85% |
| C | 4/200 | 0.55%–5.04% |
| Exact 95% CIs; with no defects, 0 to the one-sided 95% upper bound. |  |  |
|  |  |  |

### gtsummary

``` r
theme_gtsummary_statistikas(lang = "en")
gtsummary::tbl_summary(mtcars[, c("mpg", "hp", "am")], by = am) |>
  as_apa_flextable(number = 3, title = "Cars by transmission")
```

[TABLE]

[`theme_gtsummary_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_gtsummary_statistikas.md)
makes gtsummary format p values with
[`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md);
in Lithuanian it also uses decimal commas, and
`as_apa_flextable(lang = "lt")` translates gtsummary’s labels and
footnotes (Rodiklis, Mediana, p reikšmė, …).

### Key-value tables

``` r
info_table(c("doc_id", "version", "status"), c("SER-2026-03", "0.1", tr("draft")))
```

|             |             |
|-------------|-------------|
| Document ID | SER-2026-03 |
| Version     | 0.1         |
| Status      | Draft       |

## Charts

[`theme_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_statistikas.md)
is the chart style of the client reports: a
[`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
base with a dark panel border, light grid lines, short ticks, Times New
Roman (the `"serif"` family) and the legend under the plot. Bars and
points are drawn with a black outline and filled from the palette.

``` r
theme_set(theme_statistikas())

by_group <- data.frame(
  group = factor(paste0(rep(c("A", "B", "C"), each = 4), "-", 1:4),
                 levels = rev(paste0(rep(c("A", "B", "C"), each = 4), "-", 1:4))),
  box = rep(c("A", "B", "C"), each = 4),
  defects = c(0, 1, 0, 2, 3, 9, 2, 4, 1, 0, 2, 1)
)

ggplot(by_group, aes(defects, group, fill = box)) +
  geom_col(width = 0.65, colour = "black", linewidth = 0.3) +
  scale_fill_statistikas(name = "Shipping box") +
  scale_x_continuous(breaks = seq(0, 10, 2), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Defective units", y = "Grouping box") +
  theme_statistikas(grid = "x")
```

![Horizontal bars of defective units in twelve grouping boxes, coloured
by shipping
box.](tables-and-charts_files/figure-html/unnamed-chunk-6-1.png)

`grid = "x"` suits horizontal bars, `"y"` vertical ones. The theme of
statistikas 0.1–0.4 is still there as `style = "minimal"`.

### Palettes

``` r
pals <- c("egypt", "statistikas", "okabe_ito", "mono")
sw <- do.call(rbind, lapply(pals, function(p) {
  cols <- statistikas_pal(p)
  data.frame(palette = p, i = seq_along(cols), col = cols)
}))
ggplot(sw, aes(i, factor(palette, levels = rev(pals)), fill = col)) +
  geom_tile(colour = "white", linewidth = 1) +
  scale_fill_identity() +
  labs(x = NULL, y = NULL) +
  theme_statistikas(grid = "none") +
  theme(axis.text.x = element_blank(), axis.ticks = element_blank())
```

![Colour swatches of the egypt, statistikas, okabe_ito and mono
palettes.](tables-and-charts_files/figure-html/unnamed-chunk-7-1.png)

`"egypt"` (MetBrewer Egypt, blue first) is the default. Use grey
`#BFBFBF` for an “other” or “unchanged” group, `"okabe_ito"` when colour
vision matters most, `"mono"` for black-and-white print and `"viridis"`
for ordered groups.

### Axis labels in the report language

[`label_pct()`](https://alaburda.github.io/statistikas/reference/label_pct.md)
and
[`label_num()`](https://alaburda.github.io/statistikas/reference/label_pct.md)
format axis labels like the text: decimal commas in Lithuanian, and just
enough decimals for every break to be exact.

``` r
label_pct()(c(0, 0.0025, 0.005, 0.0075))
#> [1] "0.00%" "0.25%" "0.50%" "0.75%"
label_pct(lang = "lt")(c(0, 0.05, 0.1))
#> [1] "0 %"  "5 %"  "10 %"
label_num(each = TRUE)(c(0, 0.001, 0.01, 0.1, 1))   # log axes
#> [1] "0"     "0.001" "0.01"  "0.1"   "1"
```

### Figure captions

In a report, captions come from the numbering:

``` r
set_numbering(figures = c("groupbox"))
fig_caption("groupbox", "Defects per grouping box of 50 units")
#> [1] "**Figure 1.** *Defects per grouping box of 50 units*"
fig_caption("groupbox", "Defektai kiekvienoje 50 vienetų grupavimo dėžutėje", lang = "lt")
#> [1] "**1 pav.** *Defektai kiekvienoje 50 vienetų grupavimo dėžutėje*"
```

Figures render at 6.3 × 3.9 inches and 300 dpi through `ragg`, set in
the template’s front matter; change `fig-height` per chunk when a chart
needs less height.
