# Discrete colour and fill scales

Discrete colour and fill scales

## Usage

``` r
scale_colour_statistikas(palette = "egypt", reverse = FALSE, ...)

scale_color_statistikas(palette = "egypt", reverse = FALSE, ...)

scale_fill_statistikas(palette = "egypt", reverse = FALSE, ...)
```

## Arguments

- palette:

  Palette name.

- reverse:

  Reverse the order?

- ...:

  Passed to
  [`ggplot2::discrete_scale()`](https://ggplot2.tidyverse.org/reference/discrete_scale.html),
  e.g. `name` or `labels`.

## Value

A ggplot2 scale.

## Examples

``` r
library(ggplot2)
ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point() +
  scale_colour_statistikas()
```
