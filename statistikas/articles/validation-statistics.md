# Validation statistics: zero failures and clustering

Packaging and transport validations of medical devices end with a count:
how many of the tested units failed. Often none did. This article shows
how statistikas turns such counts into the statements of a statistical
evaluation report, with an example study:

- 600 units, packed 50 to a grouping box, four grouping boxes to a
  shipping box, three shipping boxes, each conditioned differently
  before the same transport simulation;
- no primary packaging failures, and 25 damaged cases spread unevenly
  over the grouping boxes.

``` r
m <- 50
by_group <- data.frame(
  shipping_box = rep(c("A", "B", "C"), each = 4),
  grouping_box = paste0(rep(c("A", "B", "C"), each = 4), "-", 1:4),
  n = m,
  primary = 0,
  case = c(0, 1, 0, 2, 3, 9, 2, 4, 1, 0, 2, 1)
)
N <- sum(by_group$n)
x_case <- sum(by_group$case)
```

## No failures: the upper bound

With no failures in *n* units, the exact one-sided upper confidence
bound for the failure rate is

$$p_{U} = 1 - (1 - C)^{1/n},$$

where *C* is the confidence level. At 95% it is close to the “rule of
three”, 3/*n*.

``` r
ub <- zero_failure_bound(N)
fmt_pct(ub, 2)
#> [1] "0.50%"
3 / N
#> [1] 0.005
```

## “1 in X”

Clients read an upper bound more easily as “no more than 1 in X units”.
[`one_in()`](https://alaburda.github.io/statistikas/reference/one_in.md)
rounds X down, so the stated rate is never below the bound:

``` r
one_in(ub)
#> [1] 200
```

> No primary packaging failures were observed in the 600 units tested.
> The one-sided 95% upper confidence bound for the failure rate was
> 0.50%: with 95% confidence, no more than 1 in 200 units would fail
> under the test conditions.

Avoid “reliability” (1 − *p*_(U)) in the text; it is the same number
turned around and clients mistake it for a measured success rate.

## How many units are needed

To show a failure rate below *p* without failures takes
$n = \lceil\ln(1 - C)/\ln(1 - p)\rceil$ units:

``` r
success_run_n(1 - c(0.01, 0.005, 0.003))
#> [1] 299 598 998
```

So 600 units are enough to show a rate below 0.5% but not below 0.3%.

## Some failures: exact intervals

[`binom_ci()`](https://alaburda.github.io/statistikas/reference/binom_ci.md)
gives Clopper–Pearson intervals.
[`rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
applies the report convention row by row: the exact two-sided interval
when there are failures, 0 to the one-sided bound when there are none.
[`fmt_rate_ci()`](https://alaburda.github.io/statistikas/reference/rate_ci.md)
writes it.

``` r
rate_ci(c(0, x_case), N)
#>    x   n   estimate      lower       upper one_sided
#> 1  0 600 0.00000000 0.00000000 0.004980443      TRUE
#> 2 25 600 0.04166667 0.02714295 0.060895976     FALSE
fmt_rate_ci(c(0, x_case), N, digits = 2)
#> [1] "0–0.50%"     "2.71%–6.09%"
```

## Clustering: pooled and hierarchical analyses

Units in the same box are dropped, squeezed and shaken together, so
their outcomes are not independent. The pooled analysis ignores that;
the hierarchical analysis replaces *n* with an effective sample size

$$n_{\text{eff}} = \frac{n}{\text{DEFF}},\qquad\text{DEFF} = 1 + (m - 1)\rho,$$

where *m* is the number of units per grouping box and ρ the intraclass
correlation coefficient (ICC). With no primary failures there is nothing
to estimate ρ from, so it is estimated from case damage, the outcome
that did vary between boxes:

``` r
rho <- icc_binary(by_group$case, m)
deff <- design_effect(rho, m)
n_eff <- N / deff
c(icc = rho, deff = deff, n_eff = n_eff)
#>          icc         deff        n_eff 
#>   0.04329994   3.12169712 192.20314389

ub_h <- zero_failure_bound(n_eff)
c(pooled = fmt_pct(ub, 2), hierarchical = fmt_pct(ub_h, 2))
#>       pooled hierarchical 
#>      "0.50%"      "1.55%"
c(pooled = one_in(ub), hierarchical = one_in(ub_h))
#>       pooled hierarchical 
#>          200           64
```

The hierarchical bound is wider because 600 clustered units carry the
information of about 192 independent ones. It changes the “1 in X”
statement, so report both:

> With 95% confidence, no more than 1 in 200 units would fail under the
> test conditions (1 in 64 in the hierarchical analysis).

For case damage, the hierarchical interval comes from the effective
sample size as well (Korn & Graubard, 1998):

``` r
fmt_rate_ci(x_case, N, digits = 2)
#> [1] "2.71%–6.09%"
fmt_rate_ci(x_case, N, digits = 2, deff = deff)
#> [1] "1.82%–8.04%"
```

### Sensitivity to the ICC

The ICC borrowed from another outcome is an assumption. A table over a
range of values shows how much rests on it.

``` r
rhos <- sort(c(0, 0.001, 0.01, 0.02, rho, 0.1, 0.5, 1))
sens <- data.frame(
  rho = ifelse(rhos == rho, paste0(fmt_num(rhos, 3), " *"), fmt_num(rhos, 3)),
  deff = fmt_num(design_effect(rhos, m), 2),
  n_eff = fmt_num(N / design_effect(rhos, m), 0),
  ub = fmt_pct(zero_failure_bound(N / design_effect(rhos, m)), 2)
)
as_apa_flextable(sens, number = 1,
                 title = "Upper bound for the primary packaging failure rate by ICC",
                 col_names = c("ρ", "DEFF", "Effective n", "95% upper bound"),
                 note = "m = 50 units per grouping box. * ICC estimated from case damage.")
```

| Table 1 |  |  |  |
|----|----|----|----|
| Upper bound for the primary packaging failure rate by ICC |  |  |  |
| ρ | DEFF | Effective n | 95% upper bound |
| 0.000 | 1.00 | 600 | 0.50% |
| 0.001 | 1.05 | 572 | 0.52% |
| 0.010 | 1.49 | 403 | 0.74% |
| 0.020 | 1.98 | 303 | 0.98% |
| 0.043 \* | 3.12 | 192 | 1.55% |
| 0.100 | 5.90 | 102 | 2.90% |
| 0.500 | 25.50 | 24 | 11.95% |
| 1.000 | 50.00 | 12 | 22.09% |
| m = 50 units per grouping box. \* ICC estimated from case damage. |  |  |  |
|  |  |  |  |

``` r
curve <- data.frame(rho = c(0, 10^seq(-4, 0, length.out = 200)))
curve$ub <- zero_failure_bound(N / design_effect(curve$rho, m))

ggplot(curve, aes(rho, ub)) +
  geom_vline(xintercept = rho, linetype = "dashed", colour = statistikas_pal(n = 2)[2]) +
  geom_line(colour = statistikas_pal(n = 1), linewidth = 0.8) +
  scale_x_continuous(trans = scales::pseudo_log_trans(sigma = 0.001, base = 10),
                     breaks = c(0, 0.001, 0.01, 0.1, 1), labels = label_num(each = TRUE)) +
  scale_y_continuous(labels = label_pct(), limits = c(0, NA)) +
  labs(x = "Intraclass correlation ρ (log scale)", y = "95% upper bound")
```

![Upper bound for the failure rate rising with the intraclass
correlation on a log scale, with the estimated ICC
marked.](validation-statistics_files/figure-html/unnamed-chunk-10-1.png)

With ρ = 1 every grouping box behaves as one unit and the effective
sample size is the number of grouping boxes (12).

## Comparing boxes

``` r
by_ship <- aggregate(cbind(n, case) ~ shipping_box, data = by_group, FUN = sum)
fisher.test(rbind(by_ship$case, by_ship$n - by_ship$case))$p.value |> fmt_p(prefix = TRUE)
#> [1] "p < .001"
```

When each climatic condition is applied to one shipping box, condition
and box are confounded: a difference between boxes cannot be attributed
to the condition. Say so in the methods, present results for each
condition, and note that the pooled estimate weights the conditions
equally.

## The methods paragraph

The report template
([`new_report()`](https://alaburda.github.io/statistikas/reference/new_report.md))
contains a methods section written for this design. Its core:

> Defect rates are presented with exact two-sided 95% confidence
> intervals (CI; Clopper & Pearson, 1934). When no failures were
> observed, the one-sided upper confidence bound was calculated as
> $p_{U} = 1 - (1 - C)^{1/n}$, where *n* is the number of units and *C*
> is the confidence level (0.95). As units in the same grouping box were
> handled together and were not independent, the effective sample size
> was calculated as $n_{\text{eff}} = n/\text{DEFF}$,
> $\text{DEFF} = 1 + (m - 1)\rho$, where DEFF is the design effect
> (Kish, 1965), *m* is the number of units per grouping box and ρ is the
> intraclass correlation coefficient (ICC), estimated with the one-way
> analysis of variance estimator (Ridout et al., 1999).

## References

Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or
fiducial limits illustrated in the case of the binomial. *Biometrika,
26*(4), 404–413.

Kish, L. (1965). *Survey sampling*. Wiley.

Korn, E. L., & Graubard, B. I. (1998). Confidence intervals for
proportions with small expected number of positive counts estimated from
survey data. *Survey Methodology, 24*(2), 193–201.

Ridout, M. S., Demétrio, C. G. B., & Firth, D. (1999). Estimating
intraclass correlation for binary data. *Biometrics, 55*(1), 137–148.
