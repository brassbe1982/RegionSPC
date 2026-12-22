# Regional results of the MPLPMS

Extracts the region-level results of a fitted
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
model:

## Usage

``` r
mplpms_regional(fit, geometry = NULL, by = "region", level = 0.95)
```

## Arguments

- fit:

  An `mplpms` object.

- geometry:

  Optional `sf` layer with a column matching the region identifier
  (default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  for WAEMU fits); stored for
  [`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md).

- by:

  `"region"` or `c("region", "year")` for the averaged parameters.

- level:

  Interval level.

## Value

An object of class `mplpms_regional`: a list with `effects` (raw MRF
effects), `totals` (regional totals and within-country contrasts),
`parameters`, `percent`, `geometry`, `region` (identifier column) and
`settings`.

## Details

- `effects`: the spatial (MRF, or region random) effect of every region
  in each equation that has one (`mu1`, `mu2`, `sigma1`, `sigma2`,
  `theta`; with three-parameter margins also `nu1`, `nu2`, the
  dependence equation being the last one, as in GJRM), with standard
  errors and intervals (Figs 22 to 26 of the companion article). Effects
  are on the scale of the linear predictor: log mean consumption for
  `mu1`/`mu2`, log scale for `sigma1`/`sigma2` and the copula link
  (atanh for the Gaussian copula) for `theta`. Each region's effect is
  computed from the smooth term found **by name** (`s(region_id)`) and
  evaluated at the region **by name**, never by position, so a permuted
  factor or neighbour list cannot mislabel the map (the lesson of audit
  finding A9).

- `totals`: the **identified** regional quantities of each equation with
  a region effect: `total`, the regional total (country random effect +
  MRF effect, i.e. the region's full departure from the parametric
  part), and `within`, the within-country MRF contrast (the region's MRF
  effect minus the unweighted mean MRF effect of the regions of its
  country), each with standard error and interval from the joint
  posterior covariance. With normalised weights the split between the
  country random effect and the MRF is only weakly identified (the two
  terms trade off against each other), so the raw MRF effects in
  `effects` can move a lot while `total` and `within` do not;
  [`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md)
  therefore maps `total` by default. When the equation has no country
  random effect, `total` equals the MRF effect.

- `parameters`: the survey-weighted average of the fitted household
  parameters in each region: `mu1`, `mu2` (linear predictors), `sigma1`,
  `sigma2`, `theta` and Kendall's `tau` (Figs 27 to 29). The column
  `sigma1_legacy` (`sqrt(pi^2 sigma / 3)`) is the transform shown in the
  published maps.

- `percent`: parametric coefficients of the two mean equations
  (`estimate`, `se`, `z`, `p_value`) and, for every term but the
  intercept, the percentage effect `100 (exp(b) - 1)` with its interval
  (the "% higher" statements of Table 8). The intercept is a log level,
  not a contrast, so its `percent`, `percent_lower` and `percent_upper`
  are `NA`; the print method says so.

## See also

[`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md),
[`mplpms_smooths()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_smooths.md),
[`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  fit <- mplpms(sim$data, formula = f)
  reg <- mplpms_regional(fit, geometry = sim$geometry)
  reg
  head(reg$effects)
  head(reg$totals)
  reg$parameters[, c("region_id", "sigma1", "sigma2", "tau")]
}
#>   region_id    sigma1    sigma2       tau
#> 1         1 0.5768499 0.6986645 0.4481146
#> 2         2 0.5745252 0.6432590 0.4481146
#> 3         3 0.5608902 0.5743155 0.4481146
#> 4         4 0.6012150 0.7060587 0.4481146
#> 5         5 0.5827543 0.6533738 0.4481146
#> 6         6 0.5428906 0.5899131 0.4481146
# }
```
