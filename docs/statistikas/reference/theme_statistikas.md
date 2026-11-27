# ggplot2 theme for reports

The statistikas.lt chart style, as used in client reports since 2016: a
[`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
base with a dark panel border, light grey grid lines, short tick marks,
black axis titles with grey axis labels, Times New Roman, a left-aligned
title and the legend under the plot. Draw bars and points with a black
outline (`colour = "black"`, `shape = 21` for points) and fill them from
[`scale_fill_statistikas()`](https://alaburda.github.io/statistikas/reference/scale_colour_statistikas.md).

## Usage

``` r
theme_statistikas(
  base_size = 11,
  base_family = "serif",
  grid = c("xy", "x", "y", "none"),
  style = c("bw", "minimal")
)
```

## Arguments

- base_size:

  Base font size in points.

- base_family:

  Font family; match the body text of the report. The default `"serif"`
  is Times New Roman on Windows and works on every graphics device,
  unlike the name `"Times New Roman"`, which R's own PDF device does not
  know.

- grid:

  Which major grid lines to draw: `"xy"`, `"x"`, `"y"` or `"none"`.
  Horizontal bar charts read best with `"x"`.

- style:

  `"bw"` (default) or `"minimal"`.

## Value

A ggplot2 theme.

## Details

`style = "minimal"` gives the borderless theme of statistikas 0.1-0.4.

## Examples

``` r
library(ggplot2)
ggplot(mtcars, aes(factor(cyl), fill = factor(am))) +
  geom_bar(colour = "black", linewidth = 0.3) +
  scale_fill_statistikas() +
  theme_statistikas(grid = "y")
```
