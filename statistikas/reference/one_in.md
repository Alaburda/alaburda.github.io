# Read a failure rate as "1 in X"

Turns a rate into the X of "no more than 1 in X units". X is rounded
down, so the stated rate (1/X) is never below the rate it stands for:
the upper bound for 0 failures in 600 units, 0.498%, is "1 in 200"
(0.500%), not "1 in 201" (0.4975%, slightly below the bound).

## Usage

``` r
one_in(p)
```

## Arguments

- p:

  Rates (proportions), above 0.

## Value

An integer vector.

## Details

Clients read "with 95% confidence, no more than 1 in 200 units would
fail" more easily than an upper bound in percent or a "reliability". Use
it on upper bounds
([`zero_failure_bound()`](https://alaburda.github.io/statistikas/reference/zero_failure_bound.md),
`rate_ci()$upper`).

## Examples

``` r
ub <- zero_failure_bound(600)
one_in(ub)
#> [1] 200
sprintf("No more than 1 in %d units would fail.", one_in(ub))
#> [1] "No more than 1 in 200 units would fail."
```
