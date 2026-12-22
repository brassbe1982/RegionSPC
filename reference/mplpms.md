# Fit the MPLPMS (bivariate copula regression)

Fits the Phase II monitoring model: a bivariate copula regression of
household food and non-food consumption, with five equations (see
[`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md))
estimated by penalised maximum likelihood with
`GJRM::gjrm(model = "B", uni.fit = TRUE, gc.l = TRUE)`.

## Usage

``` r
mplpms(
  profile,
  formula = NULL,
  copula = "N",
  margins = c("LN", "LN"),
  weights = c("normalised", "raw", "none"),
  adjacency = NULL,
  legacy = FALSE,
  recode = c("auto", "ehcvm", "legacy", "none"),
  region = "region_id",
  country = "country",
  multistart = 1,
  ...
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  /
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  object (or a data frame) with the responses and covariates.

- formula:

  An
  [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)
  object or a list of five formulas; by default
  `mplpms_formula(profile, xt = adjacency)`.

- copula:

  Copula family (GJRM code): `"N"`, `"C0"`, `"C90"`, `"C180"`, `"C270"`,
  `"J0"`, `"G0"`, `"F"`, `"AMH"`, `"FGM"`, `"T"`, `"PL"`, `"HO"`, ...

- margins:

  Two marginal distributions (GJRM codes), e.g. `c("LN", "LN")`,
  `c("DAGUM", "DAGUM")`, `c("GA", "WEI")`.

- weights:

  `"normalised"` (default), `"raw"` or `"none"`.

- adjacency:

  Neighbour structure for the MRF smoother: an `spc_adjacency` object,
  an mgcv `xt` list, a polygon list or a named neighbour list. Default:
  [`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)
  (queen, islands linked), or the legacy graph when `legacy = TRUE`.
  Ignored when `formula` is given.

- legacy:

  Reproduce the published model (see Details).

- recode:

  `"auto"` (EHCVM dictionary recodes when raw codes are present; legacy
  recodes when `legacy = TRUE`), `"ehcvm"`, `"legacy"` or `"none"` (use
  the covariates as they are).

- region, country:

  Region and country columns.

- multistart:

  Number of starts (see Details).

- ...:

  Further arguments for
  [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html) (e.g.
  `iterlimsp`).

## Value

An object of class `mplpms`: a list with `fit` (the `gjrm` object),
`formula`, `frame` (region, country, year, survey weight, responses and
poverty line of each household used), `data` (the model data passed to
`gjrm()`), `settings`, `regularity`
([`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md)),
`call` and `time` (minutes).

## Details

Corrected defaults (see the errata of the companion article):

- **weights** are normalised to mean 1 (`"normalised"`). The published
  fit used the raw expansion weights (mean about 375) as frequency
  weights, which inflates the effective sample size about 375-fold, the
  AIC and BIC by the same factor, and shrinks the standard errors about
  19-fold (audit finding A6). Point estimates are identical under both
  choices up to optimiser tolerance; only inference changes.

- **recodes** use the EHCVM dictionary
  ([`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md));
  the legacy recodes swap the CEPE and BAC labels of `hdiploma2`
  (finding A7). The corrected `hOccupStat7D3` is built from `hactiv7j`
  by code.

- **adjacency** is queen contiguity of the bundled open-licence layer,
  with any island linked to its nearest region
  ([`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md);
  the WAEMU layer has none); the legacy polygon list gives a scrambled
  graph (finding A9).

`legacy = TRUE` restores the published choices: raw weights, the legacy
recodes
([`recode_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/recode_legacy.md))
and the neighbour graph of the legacy `WAEMU.polys` list (built into the
package), and so reproduces Table 7.

`multistart > 1` refits with different initial trust-region radii
(`rinit` = 1, 0.1, 10, 0.01, 100, ...) and keeps the regular fit with
the highest penalised log-likelihood.

## See also

[`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md),
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md),
[`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md),
[`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md),
[`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  set.seed(1)
  sim <- mplpms_simulate(n = 1500, n_regions = 9)
  f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
                      disp_covariates = character(), country_re = FALSE,
                      xt = sim$adjacency)
  fit <- mplpms(sim$data, formula = f)
  fit
  AIC(fit)
}
#> [1] 82250.45
# }
```
