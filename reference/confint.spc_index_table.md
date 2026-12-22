# Confidence intervals of Phase I indices

Design-based confidence intervals of the indices of an
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
table, \\I \pm q \\ SE\\. By default `q` is the quantile of a t
distribution on the **design degrees of freedom** of each estimate,
stored in the `df` column of the long table: the number of primary
sampling units (clusters) with at least one household of the group minus
the number of strata with at least one (Korn and Graubard 1999). A
region observed in 10 enumeration areas of 2 strata has 8 degrees of
freedom, so its 95% interval uses 2.31 standard errors, not 1.96: with
few clusters the linearised standard error is itself imprecise and
normal intervals undercover (the Monte Carlo study
`inst/montecarlo/mc_indices.R` finds 0.82 to 0.90 coverage of the normal
intervals with 120 households per region and an intra-cluster
correlation of 0.2). `quantile = "normal"` gives the normal intervals.
Legacy tables have no standard errors, hence no intervals.

## Usage

``` r
# S3 method for class 'spc_index_table'
confint(object, parm = NULL, level = 0.95, quantile = c("t", "normal"), ...)
```

## Arguments

- object:

  An `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md).

- parm:

  Indices to keep (default all).

- level:

  Confidence level.

- quantile:

  `"t"` (default; t quantile on the design degrees of freedom) or
  `"normal"`.

- ...:

  Ignored.

## Value

The long table of `object` (group columns, `year`, `index`, `value`,
`se`, `n`, `pop`, `df`) with the columns `q` (the multiplier used),
`lower` and `upper`.

## References

Korn, E. L. and Graubard, B. I. (1999). *Analysis of Health Surveys*.
Wiley, Section 5.2.

## See also

[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md),
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)

## Examples

``` r
p <- as_profile(waemu_synthetic)
tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0"))
ci <- confint(tab)
head(ci[, c("region", "year", "index", "value", "df", "lower", "upper")])
#>   region year index     value df       lower     upper
#> 1      1 2018  gini 0.2680971  2  0.02162675 0.5145675
#> 2      1 2021  gini 0.3398604  2  0.06890529 0.6108155
#> 3      2 2018  gini 0.2683864  1 -0.35969482 0.8964675
#> 4      2 2021  gini 0.3308495  2  0.23890984 0.4227891
#> 5      3 2018  gini 0.3384556  1 -0.33640998 1.0133212
#> 6      3 2021  gini 0.3548388  1 -0.99473797 1.7044156
# normal intervals are narrower when a region has few clusters
head(confint(tab, quantile = "normal")$q)
#> [1] 1.959964 1.959964 1.959964 1.959964 1.959964 1.959964
```
