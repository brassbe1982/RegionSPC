# Region-specific change in food/non-food dependence

Re-estimates the dependence equation of the MPLPMS with regional effects
that differ between the two profiles, and tests whether dependence
(Kendall's tau) rose more in the regions where poverty rose more: the
analysis that Section 5.3 of the companion article requires to turn the
joint reading of Table 8 ("co-movement was higher when poverty was
deeper") into a tested, region-level finding.

## Usage

``` r
dependence_shift(
  profile,
  phase1 = NULL,
  index = "watts",
  method = c("interaction", "separate"),
  n = NULL,
  mean_covariates = .mplpms_light_mean,
  disp_covariates = .mplpms_light_disp,
  region_smooth = c("mrf", "re"),
  scale_region = FALSE,
  age_smooth = TRUE,
  dep_region = TRUE,
  adjacency = NULL,
  copula = "N",
  region = "region_id",
  year = "year",
  keep_fit = TRUE,
  seed = 1,
  ...
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  /
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  object with two survey years.

- phase1:

  Optional
  [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  object (regional) or data frame with `change` and `region_id` (or
  `country` and `region`) columns.

- index:

  Poverty index of `phase1` (e.g. `"watts"`, `"fgt0"`).

- method:

  `"interaction"` or `"separate"`.

- n:

  Optional subsample size.

- mean_covariates, disp_covariates:

  Covariates of the mean and scale equations (see
  [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md));
  the dependence equation uses `disp_covariates` (without the year for
  `"separate"`).

- region_smooth:

  Regional smoother (`"mrf"` or `"re"`).

- scale_region:

  Keep the regional smoother in the two scale equations? `FALSE`
  (default) gives a lighter model whose regional terms are in the mean
  and dependence equations only.

- age_smooth:

  Enter age as a smooth (see
  [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)).

- dep_region:

  Keep the regional smoother (main effect) in the dependence equation of
  the `"interaction"` model? With `FALSE` the region-by-profile random
  effect carries all regional variation of the dependence, a lighter
  model; the change between profiles is estimated in the same way.

- adjacency:

  Neighbour structure for `"mrf"` (default
  [`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)).

- copula:

  Copula family.

- region, year:

  Region and year columns.

- keep_fit:

  Keep the fitted model(s) in the result.

- seed:

  Seed of the subsample.

- ...:

  Further arguments for
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  (e.g. `iterlimsp`, `recode`).

## Value

An object of class `spc_dependence_shift`: a list with `regions` (per
region: `n`, `tau_<y1>`, `tau_<y2>`, `dtau`, `deta`, `deta_se`, `z`,
`p_value`, and the Phase I `poverty_change`, `S3`, `priority`), `test`
(the tests above), `fit` (when `keep_fit`) and `settings`.

## Details

- `method = "interaction"` (default): one fit whose dependence equation
  has, besides the year effect and the regional smoother, a random
  effect of the region-by-profile interaction,
  `s(region_year, bs = "re")`. The change of region \\r\\ on the copula
  scale is \\\Delta\eta_r = \beta\_{y_2} + c\_{r,y_2} - c\_{r,y_1}\\,
  with its standard error from the covariance of the fit.

- `method = "separate"`: one fit per profile (a dependence equation with
  the regional smoother); \\\Delta\eta_r\\ is the difference of the
  regional linear predictors (independent profiles).

`dtau` is the change of the survey-weighted average of the fitted
household tau of each region. The Phase I link (`phase1`, an
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
table of the regions) gives the change of the chosen poverty `index` by
region; the `test` table reports the Spearman correlation between `dtau`
and the poverty change, the slope of a regression of \\\Delta\eta_r\\ on
the poverty change weighted by \\1/SE^2\\, a Welch test of `dtau`
between regions with and without the S3 signal on that index, and the
Spearman correlation between `dtau` and the poverty growth rate (the
rates of figure 15, which the article names; regions with a zero base
value drop out).

Fits are feasible on a stratified cluster subsample (`n`, see
[`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md))
and a reduced formula (the default `mean_covariates`,
`disp_covariates`); pass `iterlimsp` (through `...`) to cap the
smoothing-parameter iterations.

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md),
[`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md),
[`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(4)
  sim <- mplpms_simulate(n = 1500, n_regions = 6, ncol = 3)
  ds <- dependence_shift(sim$data, mean_covariates = c("year", "x1"),
                         disp_covariates = "year", region_smooth = "re",
                         recode = "none")
  ds$regions[, c("region_id", "dtau", "deta", "deta_se")]
}
#>   region_id          dtau         deta    deta_se
#> 1         4  0.0371467520  0.073253936 0.07655950
#> 2         1  0.0223876784  0.044104258 0.07909296
#> 3         2  0.0056456620  0.010960852 0.07873706
#> 4         6 -0.0005726181 -0.001140964 0.07993296
#> 5         3 -0.0029877188 -0.005945747 0.08039486
#> 6         5 -0.0375849330 -0.072556941 0.07455427
# }
```
