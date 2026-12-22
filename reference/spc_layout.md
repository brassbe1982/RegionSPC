# Switch an index table between wide and long layouts

Switch an index table between wide and long layouts

## Usage

``` r
spc_layout(x, layout = c("wide", "long"))
```

## Arguments

- x:

  An `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md).

- layout:

  `"wide"` (one row per group; columns `<index>_<year>`,
  `<index>_change`, `<index>_se_<year>`, `n_<year>`) or `"long"` (one
  row per group, year and index). The growth rate `<index>_change` is
  `NA` where it is undefined: a zero base value (simple rate, e.g. a
  region with no poor household in the base year) or two zero values
  (midpoint rate); it is never `Inf` or `NaN`.
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  flags these cases in `growth_flag` and still evaluates the S3 rule on
  the change.

## Value

An `spc_index_table` in the requested layout.

## Examples

``` r
tab <- spc_indices(as_profile(waemu_synthetic), by = "country",
                   indices = "gini", se = "none")
spc_layout(tab, "long")
#> <spc_index_table> 1 index x 3 groups x 2 years
#>   by: country; unit: person; welfare: total/hhsize
#>   growth: simple (2018 -> 2021); se: none
#>  country year index  value se   n     pop df
#>      BFA 2018  gini 0.3454 NA 312  637500 NA
#>      BFA 2021  gini 0.3460 NA 312  636000 NA
#>      CIV 2018  gini 0.3707 NA 792 1844000 NA
#>      CIV 2021  gini 0.3396 NA 792 1753000 NA
#>      TGO 2018  gini 0.3241 NA 120  242600 NA
#>      TGO 2021  gini 0.3237 NA 120  254400 NA
```
