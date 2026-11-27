# Changelog

## statistikas 0.5.0

What the November 2026 statistical evaluation report settled, turned
into package functions and templates.

### Report template

- [`new_report()`](https://alaburda.github.io/statistikas/reference/new_report.md)
  follows the structure of that report: title page
  ([`cover_page()`](https://alaburda.github.io/statistikas/reference/cover_page.md)),
  “Study design, objectives and primary outcome”, “Statistical methods”
  (formulas, pooled and hierarchical analysis, reporting conventions),
  “Results”, “Conclusions”, “Signature” and “References”. No table of
  contents, document-control table, data sections or appendices.
- Every report, in one language or two, now gets `analysis.R` and
  `strings.yml` next to the `.qmd`; one set of templates serves both
  cases.
- New arguments `subtitle` and `client` fill in the title page. The
  default title is “Statistical Evaluation Report” / “Statistinio
  vertinimo ataskaita”.
- [`cover_page()`](https://alaburda.github.io/statistikas/reference/cover_page.md)
  skips an empty client, subtitle or logo.

### Validation statistics

- [`rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
  and
  [`fmt_rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md):
  exact 95% intervals, or 0 to the one-sided upper bound when nothing
  failed, with `deff` for the hierarchical analysis.
- [`one_in()`](https://alaburda.github.io/statistikas/reference/one_in.md):
  an upper bound read as “no more than 1 in X units”, rounded so the
  stated rate is never below the bound.

### Tables and charts

- `as_apa_flextable(key = )` takes the number from `tab_no(key)` and the
  title from the label `tt_<key>`; `col_names =` sets the column
  headings.
- [`stack_groups()`](https://alaburda.github.io/statistikas/reference/stack_groups.md)
  and `as_apa_flextable(group_rows = )`: grouped rows with a bold
  heading row per group and the rows below indented.
- [`label_pct()`](https://alaburda.github.io/statistikas/reference/label_pct.md)
  and
  [`label_num()`](https://alaburda.github.io/statistikas/reference/label_pct.md):
  axis labels in the report language, with just enough decimals for
  every break.
- [`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  accepts several keys at once;
  [`has_label()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  checks keys.
- Built-in labels for defect-rate tables (“Defects”, “Defect rate”, “95%
  CI, pooled”, “95% CI, hierarchical”, “Effective n”,
  “Biostatistician”). Lithuanian “95 % PI” labels use a non-breaking
  space.

### Documentation

- Articles: getting started, writing a client report, tables and charts,
  validation statistics, bilingual reports; a pkgdown site.

## statistikas 0.4.0

### Bilingual reports

- `new_report(lang = c("en", "lt"))` creates a bilingual project: one
  `.qmd` per language for the prose, a shared `analysis.R` and a
  `strings.yml` of labels.
- [`tr()`](https://alaburda.github.io/statistikas/reference/load_strings.md),
  [`load_strings()`](https://alaburda.github.io/statistikas/reference/load_strings.md)
  and
  [`tr_values()`](https://alaburda.github.io/statistikas/reference/tr_values.md):
  labels in the report language from YAML, with built-in labels for
  document control and common table headings.
- [`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md),
  [`tab_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md),
  [`fig_no()`](https://alaburda.github.io/statistikas/reference/set_numbering.md)
  and
  [`fig_caption()`](https://alaburda.github.io/statistikas/reference/fig_caption.md):
  table and figure numbers by key, the same in both languages (“1
  lentelė”, “1 pav.”).
- [`check_parity()`](https://alaburda.github.io/statistikas/reference/check_parity.md):
  compares the structure of the English and Lithuanian files;
  [`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
  runs it for every `*_en.qmd` / `*_lt.qmd` pair.

### Word output

- The reference document is A4 with a header (title; document ID and
  version) and footer (e.g. “Confidential”; “Page 1 of 9” / “Puslapis 1
  iš 9”), filled in by
  [`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
  from the front matter.
- [`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md)
  renders Word only by default (PDF and HTML on request), accepts a
  folder, and lets Word update the table of contents and fields.
- [`cover_page()`](https://alaburda.github.io/statistikas/reference/cover_page.md):
  the statistikas.lt title page (client, centred client logo, report
  title in capitals, study title in a box, “Prepared by” block and
  document details), with “Cover …” paragraph styles in the reference
  document.
- Section headings are close to body size (13 pt / 12 pt), as in earlier
  reports.
- A “Reviewer Note” paragraph style for draft notes.
- [`info_table()`](https://alaburda.github.io/statistikas/reference/info_table.md):
  label–value tables for document control and signatures.
- [`session_info_table()`](https://alaburda.github.io/statistikas/reference/session_info_table.md):
  software versions for a computational record.
- [`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md):
  the note under a table is printed in italics on its own, without
  “Note.” (`note_label = TRUE` restores the APA label). Text columns are
  left-aligned and numbers centred; a little space after each table;
  `width =` to fit long text to the page; table number and title keep
  their size when the body uses a smaller font. Tables are kept on one
  page (with their number, title and note) when they fit.

### Charts

- [`theme_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_statistikas.md)
  now draws the statistikas.lt client-chart style by default: a
  [`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
  base with a dark panel border, light grey grid on both axes, short
  ticks, black axis titles, Times New Roman and the legend below the
  plot. The previous borderless look is `style = "minimal"`.
- New default palette `"egypt"` (MetBrewer Egypt, blue first) for
  [`statistikas_pal()`](https://alaburda.github.io/statistikas/reference/statistikas_pal.md)
  and the colour/fill scales; templates draw points with a black
  outline.

### Statistics

- [`binom_ci()`](https://alaburda.github.io/statistikas/reference/binom_ci.md):
  Clopper–Pearson intervals, optionally widened by a design effect (Korn
  & Graubard).
- [`zero_failure_bound()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md),
  [`success_run_reliability()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md),
  [`success_run_n()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md):
  what zero failures demonstrate, and the sample size needed.
- [`icc_binary()`](https://alaburda.github.io/statistikas/reference/icc_binary.md)
  and
  [`design_effect()`](https://alaburda.github.io/statistikas/reference/icc_binary.md):
  clustering of yes/no outcomes.
- [`fmt_pct()`](https://alaburda.github.io/statistikas/reference/fmt_pct.md)
  and
  [`fmt_ci()`](https://alaburda.github.io/statistikas/reference/fmt_pct.md):
  percentages and intervals in either language.

## statistikas 0.3.0

- [`new_report()`](https://alaburda.github.io/statistikas/reference/new_report.md):
  a Quarto report skeleton from templates inside the package (Lithuanian
  or English), with a Word reference document in Times New Roman.
- [`render_report()`](https://alaburda.github.io/statistikas/reference/render_report.md):
  Word and HTML through Quarto, then PDF from the Word file, in one
  call. No need for the Quarto Render button.
- [`docx_to_pdf()`](https://alaburda.github.io/statistikas/reference/docx_to_pdf.md):
  Microsoft Word on Windows, LibreOffice elsewhere.

## statistikas 0.2.0

- [`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md):
  gtsummary tables or data frames as publication-style (APA) flextables
  for Word: booktabs rules only, plain column headings, table number in
  bold and title in italics above, `Pastaba.` / `Note.` below, Times New
  Roman. Lithuanian output translates gtsummary’s labels and footnotes
  (Rodiklis, Mediana, p reikšmė, ŠS, PI, …).
- [`theme_gtsummary_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_gtsummary_statistikas.md):
  gtsummary uses
  [`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md),
  decimal commas and en-dash ranges in Lithuanian.
- [`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md)
  and
  [`fmt_num()`](https://alaburda.github.io/statistikas/reference/fmt_num.md)
  accept all-`NA` logical vectors (table rows without a value).

## statistikas 0.1.0

- [`fmt_p()`](https://alaburda.github.io/statistikas/reference/fmt_p.md):
  exact p values to three decimals, `< 0,001` below that; APA style (no
  leading zero) in English.
- [`fmt_num()`](https://alaburda.github.io/statistikas/reference/fmt_num.md):
  fixed decimals, decimal comma and non-breaking thousands space in
  Lithuanian.
- [`set_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md)
  /
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md):
  one switch for the report language.
- [`theme_statistikas()`](https://alaburda.github.io/statistikas/reference/theme_statistikas.md)
  and
  [`scale_colour_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md)
  /
  [`scale_fill_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md)
  with the `statistikas`, `mono`, `okabe_ito` and `viridis` palettes.
