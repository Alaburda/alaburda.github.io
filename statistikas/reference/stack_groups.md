# Stack tables into groups with heading rows

Binds data frames with the same columns under a heading row each, for
tables such as "for each component: all boxes, then each box". The
heading rows are marked, and
[`as_apa_flextable()`](https://alaburda.github.io/statistikas/reference/as_apa_flextable.md)
prints them across the table in bold with the rows below indented.

## Usage

``` r
stack_groups(groups)
```

## Arguments

- groups:

  A named list of data frames with the same columns; the names are the
  headings.

## Value

A data frame (all columns as text) with the heading rows marked in
`attr(, "group_rows")`.

## Examples

``` r
d <- stack_groups(list(Syringe = data.frame(n = 1:2), Case = data.frame(n = 3:4)))
d
#>         n
#> 1 Syringe
#> 2       1
#> 3       2
#> 4    Case
#> 5       3
#> 6       4
attr(d, "group_rows")
#> [1] 1 4
```
