# Package index

## Reports

Start, write and render a client report in Word.

- [`new_report()`](https://alaburda.github.io/statistikas/reference/new_report.md)
  : Start a new report
- [`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
  : Render reports to Word
- [`cover_page()`](https://alaburda.github.io/statistikas/reference/cover_page.md)
  : Title page for a Word report
- [`info_table()`](https://alaburda.github.io/statistikas/reference/info_table.md)
  : Two-column information table
- [`session_info_table()`](https://alaburda.github.io/statistikas/reference/session_info_table.md)
  : Software versions as a table
- [`docx_to_pdf()`](https://alaburda.github.io/statistikas/reference/docx_to_pdf.md)
  : Convert a Word document to PDF

## Two languages

One analysis, English and Lithuanian prose.

- [`set_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md)
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md)
  : Report language
- [`load_strings()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  [`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  [`has_label()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  : Labels in the report language
- [`tr_values()`](https://alaburda.github.io/statistikas/reference/tr_values.md)
  : Translate values found in the data
- [`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)
  [`tab_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)
  [`fig_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)
  : Number tables and figures the same way in every language
- [`fig_caption()`](https://alaburda.github.io/statistikas/reference/fig_caption.md)
  : Figure caption with its number
- [`check_parity()`](https://alaburda.github.io/statistikas/reference/check_parity.md)
  : Check that two language versions of a report match

## Formatting numbers

- [`fmt_num()`](https://alaburda.github.io/statistikas/reference/fmt_num.md)
  : Format numbers for a report
- [`fmt_pct()`](https://alaburda.github.io/statistikas/reference/fmt_pct.md)
  [`fmt_ci()`](https://alaburda.github.io/statistikas/reference/fmt_pct.md)
  : Format percentages and intervals
- [`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md)
  : Format p values
- [`label_pct()`](https://alaburda.github.io/statistikas/reference/label_pct.md)
  [`label_num()`](https://alaburda.github.io/statistikas/reference/label_pct.md)
  : Axis labels in the report language

## Tables

- [`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md)
  : Publication-style (APA) tables for Word
- [`stack_groups()`](https://alaburda.github.io/statistikas/reference/stack_groups.md)
  : Stack tables into groups with heading rows
- [`theme_gtsummary_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_gtsummary_statistikas.md)
  : gtsummary theme for reports

## Charts

- [`theme_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_statistikas.md)
  : ggplot2 theme for reports
- [`scale_colour_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md)
  [`scale_color_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md)
  [`scale_fill_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md)
  : Discrete colour and fill scales
- [`statistikas_pal()`](https://alaburda.github.io/statistikas/reference/statistikas_pal.md)
  : Colour palettes

## Validation statistics

Failure rates, zero-failure bounds and clustered units.

- [`binom_ci()`](https://alaburda.github.io/statistikas/reference/binom_ci.md)
  : Exact binomial confidence intervals
- [`rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
  [`fmt_rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
  : Defect rates with confidence intervals, zero counts included
- [`one_in()`](https://alaburda.github.io/statistikas/reference/one_in.md)
  : Read a failure rate as "1 in X"
- [`zero_failure_bound()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md)
  [`success_run_reliability()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md)
  [`success_run_n()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md)
  : Zero-failure results: bounds, reliability and sample size
- [`icc_binary()`](https://alaburda.github.io/statistikas/reference/icc_binary.md)
  [`design_effect()`](https://alaburda.github.io/statistikas/reference/icc_binary.md)
  : Clustering of a binary outcome
