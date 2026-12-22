# Probability integral transforms of a fitted MPLPMS

Returns, for every household of a fitted
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
model, the probability integral transforms (PIT) of the two responses
under their fitted margins, \\u_j = F_j(y_j \mid x)\\, and the
normalised quantile residuals \\z_j = \Phi^{-1}(u_j)\\ (Dunn and Smyth
1996). Under a correct margin each `z` is standard normal and each `u`
uniform, in every subgroup; the pairs \\(u_1, u_2)\\ are the copula data
used by
[`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md).

## Usage

``` r
mplpms_pit(
  fit,
  covariates = c("Residency", "milieu", "hgender2", "hgender", "heduc2", "wave", "hage")
)
```

## Arguments

- fit:

  An `mplpms` object.

- covariates:

  Columns of the model data to keep (for subgroups); absent ones are
  ignored.

## Value

A data frame of class `mplpms_pit` with the columns of `fit$frame`
(region, country, year, survey weight, responses, ...), the kept
covariates, `u1`, `u2`, `z1`, `z2`. Attributes `margins` and `copula`.

## Details

The PIT of a continuous margin is exact: the randomised quantile
residual reduces to `qnorm(F(y))`, so no randomisation is needed
(discrete margins are refused). Values are taken from the fitted object
(`fit$fit$p1`, `fit$fit$p2`, bounded by GJRM in \[`min.pr`, `max.pr`\]).
The result is small (a few columns per household), so it can be stored
instead of a multi-gigabyte fit and passed to
[`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md)
and
[`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md).

## See also

[`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md),
[`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 800, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  pit <- mplpms_pit(mplpms(sim$data, formula = f), covariates = "x2")
  head(pit)
  ks.test(pit$z1, "pnorm")
}
#> 
#>  Asymptotic one-sample Kolmogorov-Smirnov test
#> 
#> data:  pit$z1
#> D = 0.014536, p-value = 0.9959
#> alternative hypothesis: two-sided
#> 
# }
```
