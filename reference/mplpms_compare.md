# Compare copula families and margins of the MPLPMS

Fits the MPLPMS over a grid of copula families and marginal
distributions and returns the analogue of Table 7 of the companion
article, with the trust-region diagnostics needed to judge each fit.
Called on a list of fitted
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
objects, it rebuilds the table without refitting.

## Usage

``` r
mplpms_compare(profile, ...)

# Default S3 method
mplpms_compare(
  profile,
  copulas = c("N", "C0", "J0", "F", "AMH", "FGM"),
  margins_grid = list(c("LN", "LN")),
  parallel = 1,
  keep_fits = TRUE,
  cache_dir = NULL,
  n.sim = 200,
  ...
)

# S3 method for class 'list'
mplpms_compare(profile, n.sim = 200, ...)
```

## Arguments

- profile:

  A profile (fit the grid), or a list of `mplpms` objects (rebuild the
  table).

- ...:

  Further arguments for
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  (e.g. `formula`, `weights`, `legacy`).

- copulas:

  Copula families (GJRM codes).

- margins_grid:

  List of margin pairs.

- parallel:

  Number of worker processes (`1` = sequential). Workers are PSOCK
  clusters from the `parallel` package and need RegionSPC to be
  installed; each full WAEMU fit takes 3 to 5 GB of memory.

- keep_fits:

  Return the fitted objects (they are large).

- cache_dir:

  Optional directory where each fit is cached with
  [`fit_cache()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
  (key `mplpms_<copula>_<margins>`, with a fingerprint of the profile
  and of the arguments in `...` as `depends`, so that a fit is reused
  only for identical inputs).

- n.sim:

  Posterior draws for the intervals.

## Value

An object of class `mplpms_compare`: a list with `table` and `fits`
(named list, `NULL` entries for failed fits, or empty when
`keep_fits = FALSE`) and `errors`.

## Details

The table has one row per fit: regular fits
([`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md))
first, sorted by AIC, then the irregular ones, sorted by AIC (the
likelihood of an irregular fit is not a trustworthy maximum, so it never
outranks a regular fit); `delta_AIC` is the difference from the best
regular fit. Columns: `copula`, `margins`, `AIC`, `BIC`, `delta_AIC`,
`logLik`, `edf`, `n`, iteration counts (`iter_if` and `iter_inner` of
the trust region, `iter_sp` of the smoothing-parameter loop),
`max_grad`, `pd` (Hessian positive definite), `eigen_min`, `eigen_max`,
mean `sigma1` and `sigma2`, mean `theta` and Kendall's `tau` with 95%
intervals (posterior simulation of the coefficients; `tau` is averaged
over households), `regular`
([`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md)),
`time_min` and `rank`.

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md),
[`mplpms_table()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_table.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
  f <- mplpms_formula(sim$data, mean_covariates = "x1",
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  cmp <- mplpms_compare(sim$data, copulas = c("N", "F"), formula = f,
                        n.sim = 50)
  cmp
  # rebuild the table from fitted models
  mplpms_compare(cmp$fits, n.sim = 50)$table[, c("copula", "AIC", "rank")]
}
#>   copula      AIC rank
#> 1      N 32928.97    1
#> 2      F 32953.57    2
# }
```
