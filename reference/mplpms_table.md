# Model-comparison table from fitted MPLPMS objects

Builds one row of the Table 7 analogue per fitted model (see
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)
for the columns).

## Usage

``` r
mplpms_table(
  fits,
  n.sim = 200,
  level = 0.95,
  interval = c("mean", "gjrm_summary")
)
```

## Arguments

- fits:

  A list of `mplpms` (or `gjrm`) objects; names, if any, are kept in a
  `model` column.

- n.sim:

  Posterior draws for the sigma, theta and tau intervals.

- level:

  Interval level.

- interval:

  `"mean"` (default) or `"gjrm_summary"`; see Details.

## Value

A data frame with one row per fit (columns `sigma1_lower`,
`sigma1_upper`, ..., `tau_upper` hold the intervals; the column
`interval` records the choice), ranked as in
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)
(regular fits first, by AIC).

## Details

**Intervals of sigma1, sigma2, theta and tau.** These parameters vary by
household (they have their own regression equations), and the table
reports one point value and one interval for each:

- `interval = "mean"` (default): the point value is the household
  average of the fitted parameter, and the interval is the posterior
  interval **of that household average**, from `n.sim` draws of the
  coefficients ([`GJRM::rMVN()`](https://rdrr.io/pkg/GJRM/man/rMVN.html)
  with the Bayesian covariance `Vb`): for each draw the parameter is
  averaged over the households, and the interval is given by the
  quantiles of these averages. It is the interval of a single summary
  quantity, the bloc-average dependence.

- `interval = "gjrm_summary"`: the interval printed by GJRM's
  [`summary()`](https://rdrr.io/r/base/summary.html) (and hence the
  published Table 7): for each household the quantiles of its own
  parameter over the draws are computed, and the lower and upper bounds
  are then averaged over the households. This is an average of
  household-level intervals, not the interval of the average; it is
  wider whenever the parameter varies with covariates. GJRM prints no
  tau interval; here tau is treated the same way as theta.

The point values are the same under both choices (sigma from GJRM's
`sigma1.a`/`sigma2.a`, theta and tau the household means). Both
intervals are simulation based, so they vary slightly with the seed and
`n.sim`.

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
  mplpms_table(list(gauss = fit), n.sim = 50)
  mplpms_table(list(gauss = fit), n.sim = 50, interval = "gjrm_summary")
}
#>   model copula margins      AIC      BIC    logLik     edf   n iter_if
#> 1 gauss      N   LN/LN 32928.97 33017.56 -16444.34 20.1475 600       4
#>   iter_inner iter_sp     max_grad   pd eigen_min    eigen_max    sigma1
#> 1          8       4 2.064872e-10 TRUE  171.3509 1.007879e+12 0.5737559
#>   sigma1_lower sigma1_upper    sigma2 sigma2_lower sigma2_upper     theta
#> 1    0.5257948    0.6150466 0.6465061    0.5901537    0.7145021 0.6471932
#>   theta_lower theta_upper       tau tau_lower tau_upper regular  time_min
#> 1   0.6094506   0.6927493 0.4481146  0.417221 0.4872045    TRUE 0.1162833
#>       interval delta_AIC rank
#> 1 gjrm_summary         0    1
# }
```
