# Model formulas of the MPLPMS

Builds the five equations of the MPLPMS (Table 6 of the companion
article): the means of log food and log non-food consumption (log-normal
margins), the two scale parameters and the copula dependence parameter.
Every equation contains the year and wave effects, residency, a country
random effect and a spatial smoother over regions; the two mean
equations add the household-head covariates and a smooth of age. The
defaults reproduce the published specification, i.e. the estimation code
of Appendix A of the article. Table 6 of the article also lists a
Gaussian random effect for the head's country of origin in the two mean
equations, but the published fit (Appendix A, Table 7) has none; to add
it, append `'s(hnation2, bs = "re")'` to the default `mean_covariates`.

## Usage

``` r
mplpms_formula(
  profile = NULL,
  mean_covariates = .mplpms_mean_default,
  disp_covariates = .mplpms_disp_default,
  dep_covariates = disp_covariates,
  response = c("food", "nonfood"),
  region = "region_id",
  country = "country",
  region_smooth = c("mrf", "re", "none"),
  country_re = TRUE,
  age_smooth = TRUE,
  age = "hage",
  factors = c("year", "wave"),
  xt = NULL
)
```

## Arguments

- profile:

  Optional
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  data (or any data frame) used to check the covariates.

- mean_covariates:

  Covariates of the two mean equations.

- disp_covariates:

  Covariates of the two scale equations.

- dep_covariates:

  Covariates of the dependence equation.

- response:

  Names of the two responses (default the profile columns `food` and
  `nonfood`).

- region:

  Column identifying regions (a factor whose levels are the names of the
  neighbour list).

- country:

  Column identifying countries.

- region_smooth:

  `"mrf"` (Markov random field, default), `"re"` (independent region
  random effects) or `"none"`.

- country_re:

  Include `s(country, bs = "re")`.

- age_smooth:

  Enter `age` as a thin-plate smooth.

- age:

  Name of the age covariate.

- factors:

  Covariates entered with
  [`as.factor()`](https://rdrr.io/r/base/factor.html).

- xt:

  mgcv `xt` for the MRF smoother: an `spc_adjacency` object (e.g. from
  [`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)),
  a list with element `nb`, `polys` or `penalty`, or `NULL` (then
  `region_smooth = "mrf"` uses
  [`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)
  of the WAEMU layer).

## Value

An object of class `mplpms_formula`: a list of five formulas (`mu1`,
`mu2`, `sigma1`, `sigma2`, `theta`) whose environment holds `xt`, with
attribute `settings`.

## Details

Covariates are given by column name. `year` and `wave` (or any name in
`factors`) enter as [`as.factor()`](https://rdrr.io/r/base/factor.html),
`age` as `s(age)` when `age_smooth = TRUE`; a string that already
contains `(` is used verbatim (e.g. `"s(hhsize, k = 5)"`). When
`profile` is given, covariates absent from it, and factors with a single
level, are dropped with a message, so the same call works for the
generic profile of any bloc
([`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md));
the country random effect is dropped when there is a single country.

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)

## Examples

``` r
f <- mplpms_formula()
f
#> <mplpms_formula> five equations; region smoother 'mrf' (xt: nb for 103
#>     regions)
#>   mu1    food ~ as.factor(year) + as.factor(wave) + Residency +
#>          s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) +
#>          hgender2 + s(hage) + hmstat4 + hreligion2 + heduc2 +
#>          LiteracyStat + hdiploma2 + hhandig2 + hSectEconAct +
#>          hOccupStat7D3 + hOccupStat12M + hhsize
#>   mu2    nonfood ~ as.factor(year) + as.factor(wave) + Residency +
#>          s(country, bs = "re") + s(region_id, bs = "mrf", xt = xt) +
#>          hgender2 + s(hage) + hmstat4 + hreligion2 + heduc2 +
#>          LiteracyStat + hdiploma2 + hhandig2 + hSectEconAct +
#>          hOccupStat7D3 + hOccupStat12M + hhsize
#>   sigma1 ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
#>   sigma2 ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
#>   theta  ~as.factor(year) + as.factor(wave) + Residency + s(country,
#>          bs = "re") + s(region_id, bs = "mrf", xt = xt)
# a reduced specification for a generic bloc profile
p <- as_profile(waemu_synthetic)
mplpms_formula(p, mean_covariates = c("year", "milieu", "hhsize"),
               disp_covariates = "year", region_smooth = "re")
#> <mplpms_formula> five equations; region smoother 're'
#>   mu1    food ~ as.factor(year) + s(country, bs = "re") + s(region_id,
#>          bs = "re") + milieu + hhsize
#>   mu2    nonfood ~ as.factor(year) + s(country, bs = "re") +
#>          s(region_id, bs = "re") + milieu + hhsize
#>   sigma1 ~as.factor(year) + s(country, bs = "re") + s(region_id, bs =
#>          "re")
#>   sigma2 ~as.factor(year) + s(country, bs = "re") + s(region_id, bs =
#>          "re")
#>   theta  ~as.factor(year) + s(country, bs = "re") + s(region_id, bs =
#>          "re")
```
