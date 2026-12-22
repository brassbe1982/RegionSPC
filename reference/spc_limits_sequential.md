# Sequential control limits over three or more profiles

Shewhart, EWMA and CUSUM charts of a regional index over successive
survey profiles, with in-control parameters estimated from a Phase I
baseline. For each unit, the baseline mean \\\mu_0\\ is the mean of the
index over its \\m\\ baseline profiles. Each profile is standardised,
\\z_t = (I_t - \mu_0)/\sigma_t\\, where \\\sigma_t\\ is the in-control
standard deviation of \\I_t - \mu_0\\, which accounts for the estimation
of \\\mu_0\\ (with \\m = 2\\ baseline profiles, ignoring it would
multiply the false-alarm rate of a 3-sigma Shewhart rule by about 5):

- with standard errors (sampling noise): \\\sigma_t^2 = s_t^2 +
  V(\mu_0)\\ for a Phase II profile and \\s_t^2 (1 - 2/m) + V(\mu_0)\\
  for a baseline profile, where \\V(\mu_0) = \sum_j s_j^2 / m^2\\ over
  the baseline profiles (a Phase II profile without a standard error
  takes the root mean square of the baseline ones);

- without standard errors: \\\sigma_t^2 = s_p^2 (1 + 1/m)\\ (Phase II)
  or \\s_p^2 (1 - 1/m)\\ (baseline), where \\s_p\\ is the pooled
  within-unit standard deviation over the baseline profiles.

## Usage

``` r
spc_limits_sequential(
  series,
  index = NULL,
  method = c("shewhart", "ewma", "cusum"),
  baseline_profiles = NULL,
  L = 3,
  lambda = 0.2,
  k = 0.5,
  h = 5,
  two_sided = FALSE
)
```

## Arguments

- series:

  An `spc_index_table` with three or more years (from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  on a profile with three or more survey years), or a data frame with
  columns `unit`, `year`, `value` and optionally `se`.

- index:

  Index name (needed for an `spc_index_table`).

- method:

  `"shewhart"`, `"ewma"` or `"cusum"`.

- baseline_profiles:

  Years forming the Phase I baseline; default all but the last profile.

- L:

  Limit multiplier (Shewhart and EWMA).

- lambda:

  EWMA smoothing constant.

- k, h:

  CUSUM reference value and decision interval (in standard deviations).

- two_sided:

  Also flag downward shifts (Shewhart and EWMA).

## Value

An object of class `spc_sequential`: a data frame with `unit`, `year`,
`phase` (`"I"` or `"II"`), `value`, `mu0`, `sigma` (the standard
deviation \\\sigma_t\\ of \\I_t - \mu_0\\), `z`, `statistic`, `lcl`,
`ucl` and `signal`, with attributes `method` and `baseline_profiles`.

## Details

The rules applied to \\z_t\\ are

- `"shewhart"`: signal when \\z_t \> L\\ (one-sided: a higher index is
  worse; `two_sided = TRUE` also flags \\z_t \< -L\\);

- `"ewma"`: \\E_t = \lambda z_t + (1-\lambda) E\_{t-1}\\, \\E_0 = 0\\,
  limit \\L \sqrt{\lambda/(2-\lambda)(1-(1-\lambda)^{2t})}\\;

- `"cusum"`: \\C_t = \max(0, C\_{t-1} + z_t - k)\\, signal when \\C_t \>
  h\\.

The statistics run over all profiles; profiles of the baseline are
marked as Phase I.

## See also

[`spc_arl()`](https://brassbe1982.github.io/RegionSPC/reference/spc_arl.md)

## Examples

``` r
set.seed(1)
s <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
                year = rep(c(2018, 2021, 2024, 2027), 3),
                value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30, 0.30,
                          0.50, 0.49, 0.50, 0.51),
                se = 0.01)
spc_limits_sequential(s, method = "ewma")
#> <spc_sequential> ewma; baseline: 2018, 2021, 2024 (sigma from standard
#>     errors); 1 signal(s)
#>  unit year value   se phase    mu0    sigma       z    ucl lcl statistic signal
#>     A 2018  0.40 0.01     I 0.4033 0.008165 -0.4082 0.6000  NA -0.081650  FALSE
#>     A 2021  0.41 0.01     I 0.4033 0.008165  0.8165 0.7684  NA  0.097980  FALSE
#>     A 2024  0.40 0.01     I 0.4033 0.008165 -0.4082 0.8590  NA -0.003266  FALSE
#>     A 2027  0.47 0.01    II 0.4033 0.011550  5.7740 0.9123  NA  1.152000   TRUE
#>     B 2018  0.30 0.01     I 0.3033 0.008165 -0.4082 0.6000  NA -0.081650  FALSE
#>     B 2021  0.31 0.01     I 0.3033 0.008165  0.8165 0.7684  NA  0.097980  FALSE
#>     B 2024  0.30 0.01     I 0.3033 0.008165 -0.4082 0.8590  NA -0.003266  FALSE
#>     B 2027  0.30 0.01    II 0.3033 0.011550 -0.2887 0.9123  NA -0.060350  FALSE
#>     C 2018  0.50 0.01     I 0.4967 0.008165  0.4082 0.6000  NA  0.081650  FALSE
#>     C 2021  0.49 0.01     I 0.4967 0.008165 -0.8165 0.7684  NA -0.097980  FALSE
#>     C 2024  0.50 0.01     I 0.4967 0.008165  0.4082 0.8590  NA  0.003266  FALSE
#>     C 2027  0.51 0.01    II 0.4967 0.011550  1.1550 0.9123  NA  0.233600  FALSE
spc_limits_sequential(s, method = "cusum", baseline_profiles = c(2018, 2021, 2024))
#> <spc_sequential> cusum; baseline: 2018, 2021, 2024 (sigma from
#>     standard errors); 1 signal(s)
#>  unit year value   se phase    mu0    sigma       z ucl lcl statistic signal
#>     A 2018  0.40 0.01     I 0.4033 0.008165 -0.4082   5   0    0.0000  FALSE
#>     A 2021  0.41 0.01     I 0.4033 0.008165  0.8165   5   0    0.3165  FALSE
#>     A 2024  0.40 0.01     I 0.4033 0.008165 -0.4082   5   0    0.0000  FALSE
#>     A 2027  0.47 0.01    II 0.4033 0.011550  5.7740   5   0    5.2740   TRUE
#>     B 2018  0.30 0.01     I 0.3033 0.008165 -0.4082   5   0    0.0000  FALSE
#>     B 2021  0.31 0.01     I 0.3033 0.008165  0.8165   5   0    0.3165  FALSE
#>     B 2024  0.30 0.01     I 0.3033 0.008165 -0.4082   5   0    0.0000  FALSE
#>     B 2027  0.30 0.01    II 0.3033 0.011550 -0.2887   5   0    0.0000  FALSE
#>     C 2018  0.50 0.01     I 0.4967 0.008165  0.4082   5   0    0.0000  FALSE
#>     C 2021  0.49 0.01     I 0.4967 0.008165 -0.8165   5   0    0.0000  FALSE
#>     C 2024  0.50 0.01     I 0.4967 0.008165  0.4082   5   0    0.0000  FALSE
#>     C 2027  0.51 0.01    II 0.4967 0.011550  1.1550   5   0    0.6547  FALSE
```
