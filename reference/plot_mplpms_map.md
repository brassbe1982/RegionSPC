# Map regional MPLPMS results

Choropleth (ggplot2) of a regional MPLPMS quantity: a fitted parameter
averaged by region (`"tau"`, `"theta"`, `"sigma1"`, `"sigma2"`, `"mu1"`,
`"mu2"`, `"sigma1_legacy"`, `"sigma2_legacy"`), a spatial effect
(`"effect_mu1"`, ..., `"effect_theta"`), or, for an
[`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)
result, `"p_joint"`, `"p_indep"` or `"ratio"`. Regions are joined to the
geometry by identifier.

## Usage

``` r
plot_mplpms_map(
  regional,
  param = "tau",
  geometry = NULL,
  id = "region_id",
  year = NULL,
  effect = c("total", "within", "mrf"),
  title = NULL,
  palette = "viridis"
)
```

## Arguments

- regional:

  An `mplpms_regional` or `mplpms_probs` object.

- param:

  Quantity to map.

- geometry:

  `sf` layer (default: the one stored in `regional`, else
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)).

- id:

  Identifier column of `geometry`.

- year:

  For results by region and year, the year to map.

- effect:

  For `param = "effect_*"`: `"total"` (default), `"within"` or `"mrf"`.

- title:

  Plot title.

- palette:

  A
  [`ggplot2::scale_fill_viridis_c()`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)
  option.

## Value

A `ggplot` object.

## Details

For a spatial effect, `effect` chooses what is mapped: `"total"`
(default; country random effect + MRF effect), `"within"` (the MRF
effect relative to the mean of the regions of the same country) or
`"mrf"` (the raw MRF term). The first two are identified; the raw MRF
term is not well identified separately from the country effect when the
model has both (see
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)).
Objects saved before the `totals` element existed fall back to the raw
MRF term with a message.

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
  plot_mplpms_map(reg, "tau")
  plot_mplpms_map(reg, "effect_mu1")              # regional total
  plot_mplpms_map(reg, "effect_mu1", effect = "mrf")
  plot_mplpms_map(mplpms_probs(fit), "p_joint", geometry = sim$geometry)
}

# }
```
