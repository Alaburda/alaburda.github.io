# Colour palettes

- `"egypt"` (default): MetBrewer "Egypt", blue first, the colours of
  statistikas.lt client charts (4). Use grey `"#BFBFBF"` for an
  "unchanged" or "other" group.

- `"statistikas"`: the statistikas.lt website colours (6).

- `"mono"`: greys for black-and-white print (6).

- `"okabe_ito"`: Okabe-Ito, safe for colour vision deficiencies (8).

- `"viridis"`: viridis, any number of colours; good for ordered groups.

## Usage

``` r
statistikas_pal(
  palette = c("egypt", "statistikas", "mono", "okabe_ito", "viridis"),
  n = NULL,
  reverse = FALSE
)
```

## Arguments

- palette:

  Palette name.

- n:

  Number of colours. Defaults to the whole palette (8 for viridis).

- reverse:

  Reverse the order?

## Value

A character vector of hex colours.

## Examples

``` r
statistikas_pal("okabe_ito", 3)
#> [1] "#E69F00" "#56B4E9" "#009E73"
```
