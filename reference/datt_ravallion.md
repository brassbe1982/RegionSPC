# Datt-Ravallion growth and redistribution decomposition

Splits the change of a poverty index between two years into a growth
component (change of the mean with the Lorenz curve held fixed), a
redistribution component (change of the Lorenz curve with the mean held
fixed) and a residual (Datt and Ravallion 1992), or into growth and
redistribution only with the Shapley rule. Welfare is first expressed
relative to each household's own poverty line, \\x/z\\, so that
countries with different lines and price levels can be pooled.

## Usage

``` r
datt_ravallion(
  profile,
  years = NULL,
  index = "fgt0",
  by = NULL,
  method = c("datt_ravallion", "shapley"),
  welfare = NULL,
  unit = c("person", "household"),
  line = NULL
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- years:

  Base and comparison years.

- index:

  Poverty index: `"fgt0"`, `"fgt1"`, `"fgt2"`, `"watts"`, `"sen"` or
  `"sst"`.

- by:

  Optional grouping column (one decomposition per group).

- method:

  `"datt_ravallion"` (with residual) or `"shapley"`.

- welfare:

  Welfare column (`NULL` for `total / hhsize`).

- unit:

  `"person"` or `"household"`.

- line:

  Poverty-line column (default as in
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)).

## Value

A data frame with one row per group: `p0`, `p1`, `change`, `growth`,
`redistribution`, `residual`.

## Examples

``` r
p <- as_profile(waemu_synthetic)
datt_ravallion(p, index = "fgt0", by = "country")
#>   group index year0 year1        p0        p1      change       growth
#> 1   BFA  fgt0  2018  2021 0.1749905 0.1499326 -0.02505789 -0.019502325
#> 2   CIV  fgt0  2018  2021 0.2414298 0.2188737 -0.02255612  0.003842572
#> 3   TGO  fgt0  2018  2021 0.1634568 0.1999889  0.03653210  0.016050689
#>   redistribution     residual
#> 1     0.01287093 -0.018426494
#> 2    -0.03370585  0.007307151
#> 3     0.01933896  0.001142452
datt_ravallion(p, index = "fgt0", by = "country", method = "shapley")
#>   group index year0 year1        p0        p1      change       growth
#> 1   BFA  fgt0  2018  2021 0.1749905 0.1499326 -0.02505789 -0.028715572
#> 2   CIV  fgt0  2018  2021 0.2414298 0.2188737 -0.02255612  0.007496148
#> 3   TGO  fgt0  2018  2021 0.1634568 0.1999889  0.03653210  0.016621915
#>   redistribution residual
#> 1    0.003657682        0
#> 2   -0.030052270        0
#> 3    0.019910184        0
```
