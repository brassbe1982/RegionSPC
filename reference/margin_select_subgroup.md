# Compare marginal families by subgroup

Fits each candidate margin separately within every level of each
subgroup, with a simplified mean equation, and ranks the margins by AIC
within the level: the subgroup-level margin selection recommended in
Section 5.2.1 of the companion article. The fits are univariate
GAMLSS-type models
([`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html)) on a
subsample of at most `n_max` households per level (drawn at random), so
the comparison is fast; it informs the choice of `margins` in
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md).

## Usage

``` r
margin_select_subgroup(
  profile,
  by = c("residency", "gender", "poorest_quintile"),
  margins = c("LN", "GA", "WEI", "DAGUM", "SM"),
  responses = c("food", "nonfood"),
  covariates = c("year", "hhsize"),
  n_max = 3000,
  region = "region_id",
  seed = 1
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  /
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  object (or any data frame with the responses and covariates).

- by:

  Subgroups, as in
  [`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md);
  `"all"` is always added.

- margins:

  Candidate GJRM margins, e.g. `"LN"`, `"GA"`, `"WEI"`, `"iG"`,
  `"FISK"`, `"DAGUM"`, `"SM"`.

- responses:

  Response columns.

- covariates:

  Covariates of the location equation (a covariate constant within a
  level is dropped there).

- n_max:

  Largest number of households per subgroup level.

- region:

  Region column (for `"poorest_quintile"`).

- seed:

  Random seed of the subsamples.

## Value

An object of class `spc_margin_select`: a data frame with one row per
subgroup, level, response and margin: `n`, `AIC`, `BIC`, `ks_D` (KS
statistic of the quantile residuals), `delta_AIC` (from the best margin
of the level), `rank`, `converged`; attribute `best` (the best margin of
every level and response).

## See also

[`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md),
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  p <- as_profile(waemu_synthetic)
  ms <- margin_select_subgroup(p, by = "gender",
                               margins = c("LN", "GA", "DAGUM"),
                               covariates = c("year", "hhsize"),
                               n_max = 600)
  attr(ms, "best")
}
#>   subgroup          level response margin   n LN_delta_AIC
#> 1      all All households     food  DAGUM 600     0.753604
#> 2      all All households  nonfood     LN 600     0.000000
#> 3   gender         Female     food     LN 467     0.000000
#> 4   gender         Female  nonfood     LN 467     0.000000
#> 5   gender           Male     food     LN 600     0.000000
#> 6   gender           Male  nonfood     LN 600     0.000000
# }
```
