# Subgroup diagnostics of the MPLPMS margins

Checks the marginal distributions of a fitted
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
model within the subgroups that carry the policy interest (Section 5.2.1
of the companion article): the pooled quantile-residual diagnostics of
the article can hide misfit in rural households, female-headed
households or the poorest regions. For every subgroup level and response
the normalised quantile residuals `z` (see
[`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md))
are compared with the standard normal:

## Usage

``` r
margin_diagnostics(
  x,
  by = c("residency", "gender", "poorest_quintile"),
  weighted = TRUE,
  n_ks = 2000,
  probs = 199,
  seed = 1
)

# S3 method for class 'spc_margin_diag'
plot(x, y = NULL, ...)
```

## Arguments

- x:

  An `mplpms` fit or an
  [`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md)
  data frame.

- by:

  Subgroups (see Details).

- weighted:

  Weight the tail shares and moments by the survey weight? (The KS
  statistics are unweighted.)

- n_ks:

  Size of the subsample for `ks_p_sub`.

- probs:

  Number of quantiles stored for the QQ plots.

- seed:

  Seed for the KS subsample.

- y:

  Subgroup variable to plot (default the first one after `"all"`).

- ...:

  Ignored.

## Value

An object of class `spc_margin_diag`: a list with `table` (one row per
subgroup variable, level and response: `n`, moments, `ks_D`, `ks_p`,
`ks_p_sub` (nominal, conservative p-values; see Details), `tail05`,
`tail10`, `tail05_ratio`), `qq` (sample and theoretical quantiles for
the QQ plots), `by` and `note`. Its
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method draws
the QQ plots of one subgroup variable. The random subsample of
`ks_p_sub` does not change the random number stream of the session.

## Details

- moments of `z` (mean 0, sd 1, skewness 0, excess kurtosis 0 under a
  correct margin);

- the Kolmogorov-Smirnov statistic `ks_D` and its p-value. With tens of
  thousands of households any departure is significant, so `ks_D` (the
  largest gap between the empirical and the normal CDF) is the measure
  to compare across subgroups; `ks_p_sub` is the p-value on a random
  subsample of `n_ks` residuals, a test at a sample size where it is
  informative. **Both p-values are nominal**: they come from the
  Kolmogorov distribution for a fully specified null, but the margins
  were fitted to the same households, so under a correct model the
  statistic is stochastically smaller than that distribution (the
  Lilliefors effect) and the nominal p-values are conservative (too
  large). A small p-value is evidence of misfit; a large one is not
  evidence of fit. Within a subgroup that is a small part of the sample
  the effect of the estimation is small;

- lower-tail calibration, the share of households with `u` below 0.05
  and 0.10 (the lower tail decides the poverty measures): a share above
  the nominal value means the margin puts too little mass in the lower
  tail of that subgroup.

Built-in subgroups: `"residency"` (urban/rural), `"gender"` (sex of the
household head), `"poorest_quintile"` (regions in the bottom quintile of
weighted mean consumption per capita against the other regions). Any
other name is taken as a column of the data (e.g. `"country"`, `"year"`,
`"heduc2"`).

## See also

[`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md),
[`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md)

## Examples

``` r
# PIT data of a correctly specified model: uniform margins
set.seed(2)
n <- 3000
pit <- data.frame(u1 = runif(n), u2 = runif(n),
                  Residency = sample(c("Urban", "Rural"), n, TRUE),
                  hgender2 = sample(c("Male", "Female"), n, TRUE),
                  region_id = sample(1:10, n, TRUE),
                  food = rlnorm(n, 13), nonfood = rlnorm(n, 12),
                  hhsize = 5, weight = 1)
md <- margin_diagnostics(pit)
md
#> <spc_margin_diag> quantile-residual checks for 7 subgroup levels
#>          subgroup                    level response    n     mean    sd
#>               all           All households     food 3000  0.01630 1.010
#>               all           All households  nonfood 3000  0.00764 1.010
#>         residency                    Rural     food 1526  0.01690 1.000
#>         residency                    Rural  nonfood 1526  0.04990 1.050
#>         residency                    Urban     food 1474  0.01560 1.030
#>         residency                    Urban  nonfood 1474 -0.03610 0.979
#>            gender                   Female     food 1513  0.00839 1.020
#>            gender                   Female  nonfood 1513 -0.02250 1.020
#>            gender                     Male     food 1487  0.02430 1.010
#>            gender                     Male  nonfood 1487  0.03840 1.010
#>  poorest_quintile            Other regions     food 2384  0.01260 1.010
#>  poorest_quintile            Other regions  nonfood 2384  0.01190 1.020
#>  poorest_quintile Poorest-quintile regions     food  616  0.03060 1.040
#>  poorest_quintile Poorest-quintile regions  nonfood  616 -0.00867 0.987
#>  skewness   ks_D tail05
#>   0.02020 0.0191 0.0470
#>  -0.02710 0.0149 0.0490
#>  -0.02670 0.0201 0.0498
#>  -0.02660 0.0355 0.0518
#>   0.06550 0.0213 0.0441
#>  -0.04710 0.0264 0.0461
#>   0.00502 0.0256 0.0449
#>  -0.04820 0.0235 0.0529
#>   0.03620 0.0165 0.0491
#>  -0.00254 0.0293 0.0451
#>  -0.01240 0.0209 0.0466
#>  -0.06020 0.0197 0.0482
#>   0.13400 0.0280 0.0487
#>   0.11100 0.0227 0.0519
#> Note: KS p-values are nominal: the margins were fitted to the same
#>     data, so they are conservative (too large); compare ks_D across
#>     subgroups.
plot(md, "residency")
```
