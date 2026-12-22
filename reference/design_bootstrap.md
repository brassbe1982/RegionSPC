# Cluster bootstrap of the MPLPMS over enumeration areas

Measures how much the survey design, enumeration areas (clusters)
sampled within strata, widens the confidence intervals of the MPLPMS
(Section 5.2.6 of the companion article: the model-based intervals treat
households as independent and are therefore lower bounds). The model is
refitted on `B` Rao-Wu rescaling bootstrap replicates: in each stratum
with \\n_h \ge 2\\ clusters, \\n_h - 1\\ clusters are drawn with
replacement and their weights rescaled (the replicate weights of
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
with `se = "bootstrap"`). For every parametric coefficient of the five
equations and for the average Kendall's tau the result compares the
bootstrap standard error with the model-based one: `deft` = SE(boot) /
SE(model) is the factor by which the intervals widen, and `deff` =
deft^2 the design effect relative to the model-based variance (the
misspecification effect of Skinner 1989: it combines clustering,
stratification and the variation of the weights, which the weighted
likelihood treats as frequency weights; the effective sample size is
about n / deff).

## Usage

``` r
design_bootstrap(
  profile,
  formula = NULL,
  B = 50,
  cores = min(2L, parallel::detectCores()),
  n = NULL,
  mean_covariates = .mplpms_light_mean,
  disp_covariates = .mplpms_light_disp,
  region_smooth = c("mrf", "re", "none"),
  adjacency = NULL,
  scale_region = FALSE,
  age_smooth = TRUE,
  copula = "N",
  margins = c("LN", "LN"),
  strata = "strata",
  cluster = "cluster",
  level = 0.95,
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
  object with `cluster` and `strata` columns.

- formula:

  Optional
  [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md);
  by default a reduced specification built from `mean_covariates` and
  `disp_covariates`.

- B:

  Number of bootstrap replicates.

- cores:

  Number of worker processes (default `min(2, cores)`).

- n:

  Optional subsample size.

- mean_covariates, disp_covariates:

  Covariates of the default formula.

- region_smooth:

  Regional smoother of the default formula (`"none"` keeps only the
  country random effect, the fastest choice when only the parametric
  coefficients are of interest).

- adjacency:

  Neighbour structure for `"mrf"`.

- scale_region, age_smooth:

  Default formula: keep the regional smoother in the scale equations
  (default `FALSE`, a lighter model); enter age as a smooth.

- copula, margins:

  Copula and margins.

- strata, cluster:

  Design columns.

- level:

  Interval level.

- seed:

  Seed of the subsample and of the replicate weights (drawn in the main
  process, so the results do not depend on `cores`; the random number
  stream of the session is restored).

- ...:

  Further arguments for
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  (e.g. `iterlimsp`).

## Value

An object of class `spc_design_bootstrap`: a list with `table` (per
coefficient: `equation`, `term`, `estimate`, `se_model`, `se_boot`,
`deft`, `deff`, model and percentile bootstrap intervals), `summary`
(median and range of deft and deff by equation), `replicates` (the B x p
matrix of estimates), `B_ok` (replicates that converged) and `settings`
(including `boot_strata`, the strata of the replicates, and
`lonely_share`, the share of clusters in single-cluster strata).

## Details

**Strata of the bootstrap.** On the full sample the replicates resample
clusters within the design strata (`strata`). On a subsample (`n`) the
clusters were drawn within the groups of
[`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)
(country x year x region), and many design strata keep a single cluster;
a single-cluster stratum contributes no bootstrap variance, so
resampling within the design strata would understate the variance (for a
10,000-household WAEMU subsample, 15% of the clusters sit in such
strata). The replicates of a subsample therefore resample within the
subsampling groups, and the subsample weights carry the inverse
second-phase fractions. A warning is given when more than 5% of the
clusters remain in single-cluster strata.

Replicate fits run in parallel through `future.apply` (multisession)
when installed, otherwise a `parallel` PSOCK cluster; `cores` defaults
to at most 2. Worker processes load the installed copy of RegionSPC.
Fits are feasible on a stratified cluster subsample (`n`, see
[`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md);
whole clusters are kept, so the subsample keeps the design) with a
reduced formula; pass `iterlimsp` through `...` to cap the
smoothing-parameter iterations.

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md),
[`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md),
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(7)
  sim <- mplpms_simulate(n = 1200, n_regions = 6, ncol = 3)
  d <- sim$data
  d$cluster <- paste(d$region_id, sample(1:8, nrow(d), TRUE))
  d$strata <- d$region_id
  f <- mplpms_formula(d, mean_covariates = "x1", disp_covariates = character(),
                      country_re = FALSE, region_smooth = "re")
  db <- design_bootstrap(d, formula = f, B = 4, cores = 1, recode = "none")
  db$summary
}
#>     equation coefficients median_deft median_deff   min_deff  max_deff
#> 1        mu1            2   0.4279062   0.2551689 0.02542637 0.4849115
#> 2        mu2            2   0.5067784   0.2603850 0.19990407 0.3208660
#> 3     sigma1            1   1.3881109   1.9268520 1.92685196 1.9268520
#> 4     sigma2            1   1.3737318   1.8871392 1.88713918 1.8871392
#> 5      theta            1   1.5449388   2.3868357 2.38683575 2.3868357
#> 6 dependence            1   1.6095461   2.5906385 2.59063851 2.5906385
# }
```
