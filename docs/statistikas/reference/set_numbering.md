# Number tables and figures the same way in every language

Quarto's cross-references write "Table 1" in English but cannot write
the Lithuanian "1 lentelė" / "1 pav.", and they do not decline the word
inside a sentence ("1 lentelėje"). Instead, list the tables and figures
of a report once, in the order they appear, and ask for their numbers by
key: `as_apa_flextable(number = tab_no("sample"))`,
`fig_caption("trend", ...)`, and in the text an inline R expression with
`tab_no("sample")`, written as "Table 2" in English or "2 lentelėje" in
Lithuanian. Both language versions then share the numbers, and adding a
table means adding its key to one list.

## Usage

``` r
set_numbering(tables = character(), figures = character())

tab_no(key)

fig_no(key)
```

## Arguments

- tables, figures:

  Character vectors of keys, in order of appearance.

- key:

  A key given to `set_numbering()`.

## Value

`set_numbering()`: the previous numbering, invisibly. `tab_no()`,
`fig_no()`: an integer.

## Examples

``` r
set_numbering(tables = c("sample", "results"), figures = "trend")
tab_no("results")
#> [1] 2
fig_caption("trend", "Monthly counts", lang = "lt")
#> [1] "**1 pav.** *Monthly counts*"
```
