# Joint deprivation probabilities from the MPLPMS

For every household, the probability that its food AND its non-food
consumption both fall below given thresholds, under the fitted copula
(joint) and under independence (product of the univariate fits of
`uni.fit = TRUE`), aggregated by region with survey weights (Fig 4 of
the companion article). The computation is that of GJRM's
`copula.prob()` (the successor of `jc.probs()`), vectorised over
households with GJRM's own building blocks (`distrHsAT()`, `BiCDF()`):
`copula.prob()` itself accepts one household at a time.

## Usage

``` r
mplpms_probs(
  fit,
  thresholds = c("bloc_mean", "poverty_line", "custom"),
  y1 = NULL,
  y2 = NULL,
  by = "region",
  min.pr = 1e-16,
  max.pr = 0.999999
)
```

## Arguments

- fit:

  An `mplpms` object fitted with `uni.fit = TRUE` (the default of
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)).

- thresholds:

  `"bloc_mean"`, `"poverty_line"` or `"custom"`.

- y1, y2:

  Thresholds for `"custom"`.

- by:

  Aggregation: `"region"`, `c("region", "year")`, `"country"` or
  `"none"`.

- min.pr, max.pr:

  Probability bounds (as in GJRM).

## Value

An object of class `mplpms_probs`: a list with `households` (thresholds,
marginal probabilities `p1`, `p2`, joint `p_joint` and independence
`p_indep`), `regional` (weighted means in percent and their ratio),
`thresholds` and `settings`.

## Details

Thresholds:

- `"bloc_mean"`: the unweighted mean food and non-food consumption of
  the estimation sample, as in the published analysis
  (`m1 = mean(dali)`, `m2 = mean(dnal)`);

- `"poverty_line"`: household-specific thresholds `z * hhsize * s` for
  food and `z * hhsize * (1 - s)` for non-food, where `z` is the
  household's poverty line (per person and year) and `s` the
  survey-weighted food share of consumption in its country and year: a
  household is jointly deprived when both its food and its non-food
  spending fall short of the poverty-line budget split at the national
  food share. The thresholds are in the units of the responses (annual
  household spending), with the line taken as it is in the profile (no
  spatial or temporal deflator, like the nominal welfare default of
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)).
  The national food share is an aggregate budget share, lower than the
  food share of households near the line (Engel's law), so the food
  threshold is conservative and the non-food threshold generous; give
  `"custom"` thresholds for another split;

- `"custom"`: `y1` and `y2` given (scalars or one value per household).

The probabilities of every household equal those of
`GJRM::copula.prob(fit$fit, y1, y2, newdata = fit$data[i, ])` (and
`joint = FALSE` for independence) with the same `min.pr` and `max.pr`.

## See also

[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md),
[`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md)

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
  pr <- mplpms_probs(fit)                  # below the bloc means
  pr
  head(pr$regional)
  head(mplpms_probs(fit, "poverty_line", by = "country")$regional)
}
#>   country   n  p_joint  p_indep       p1       p2    ratio
#> 1     AAA 208 31.55295 25.22809 39.38333 42.50723 1.250707
#> 2     BBB 392 40.33828 34.39812 49.99046 49.18743 1.172688
# }
```
