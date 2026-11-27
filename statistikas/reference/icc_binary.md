# Clustering of a binary outcome

`icc_binary()` estimates the intraclass correlation of a yes/no outcome
from event counts per cluster with the one-way ANOVA estimator (Ridout
et al., 1999); clusters may differ in size. `design_effect()` turns an
ICC into the factor by which clustering inflates the variance,
`1 + (m - 1) * icc`; `n / design_effect()` is the effective sample size.

## Usage

``` r
icc_binary(x, m)

design_effect(icc, m)
```

## Arguments

- x:

  Events per cluster.

- m:

  Cluster sizes: one value for equal clusters, or one per cluster.

- icc:

  Intraclass correlation.

## Value

A number (the estimate can be slightly negative when clusters vary less
than chance would make them).

## References

Ridout MS, Demétrio CGB, Firth D (1999). Biometrics 55:137–148. Kish L
(1965). Survey Sampling. Wiley.

## Examples

``` r
# Defects in 12 boxes of 50 units
defects <- c(0, 1, 0, 2, 3, 9, 2, 4, 1, 0, 2, 1)
rho <- icc_binary(defects, m = 50)
design_effect(rho, 50)
#> [1] 3.121697
```
