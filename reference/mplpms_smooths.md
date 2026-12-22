# Smooth functions of the MPLPMS: age and country effects

Returns the estimated smooth of household-head age in the two mean
equations and the country random effects of all five equations, with
pointwise intervals, as data and as `ggplot2` figures (Fig 21 of the
companion article). Terms are found by name.

## Usage

``` r
mplpms_smooths(fit, age = "hage", country = NULL, n_grid = 100, level = 0.95)
```

## Arguments

- fit:

  An `mplpms` object.

- age:

  Name of the age covariate.

- country:

  Name of the country column.

- n_grid:

  Number of age values.

- level:

  Interval level.

## Value

A list of class `mplpms_smooths` with data frames `age` and `country`
and, when `ggplot2` is installed, the figures `age_plot` and
`country_plot`.

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  # the simulated data have no age: smooth the covariate x1 instead
  f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
                      disp_covariates = character(), xt = sim$adjacency,
                      age = "x1")
  sm <- mplpms_smooths(mplpms(sim$data, formula = f), age = "x1")
  sm
  head(sm$country)
}
#>    parameter country      estimate           se         lower        upper
#> 1        mu1     AAA -6.795768e-11 6.997856e-06 -1.371561e-05 1.371548e-05
#> 2        mu1     BBB  6.795768e-11 6.997856e-06 -1.371548e-05 1.371561e-05
#> 11       mu2     AAA  5.576850e-12 9.284906e-07 -1.819802e-06 1.819814e-06
#> 21       mu2     BBB -5.576850e-12 9.284906e-07 -1.819814e-06 1.819802e-06
#> 12    sigma1     AAA  5.401608e-12 9.679137e-07 -1.897071e-06 1.897081e-06
#> 22    sigma1     BBB -5.401608e-12 9.679137e-07 -1.897081e-06 1.897071e-06
# }
```
