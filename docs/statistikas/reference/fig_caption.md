# Figure caption with its number

For the `fig-cap` chunk option:
`#| fig-cap: !expr fig_caption("trend", tr("trend_title"))`. English
captions read "**Figure 1.** *Title*", Lithuanian ones "**1 pav.**
*Pavadinimas*".

## Usage

``` r
fig_caption(key, title, lang = get_lang())
```

## Arguments

- key:

  A figure key given to
  [`set_numbering()`](https://alaburda.github.io/statistikas/reference/set_numbering.md).

- title:

  Caption text.

- lang:

  `"lt"` or `"en"`; defaults to
  [`get_lang()`](https://alaburda.github.io/statistikas/reference/set_lang.md).

## Value

A Markdown string.
