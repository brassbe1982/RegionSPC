# Endogeneity check of education or participation (recursive copula)

Treats a binary household characteristic, the head's education or
labour-market participation, as endogenous and estimates it jointly with
one consumption outcome in a recursive bivariate copula model
([`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html) with a probit
margin for the binary variable and a log-normal margin for the outcome,
the binary variable entering the outcome equation): Section 5.2.2 of the
companion article. The copula parameter of the Gaussian copula is the
endogeneity correlation \\\rho\\ between the unobservables of the two
equations; \\\rho = 0\\ means the conditional association of the MPLPMS
can be read without an endogeneity correction. The effect of the binary
variable on log consumption is reported from the recursive model and
from the naive (exogenous) model with the same covariates.

## Usage

``` r
endog_check(
  profile,
  outcome = c("food", "nonfood"),
  endog = "education",
  instrument = "loo_cluster",
  covariates = c("year", "country", "Residency", "hgender2", "hage", "hhsize"),
  n = NULL,
  copula = "N",
  margin = "LN",
  cluster = "cluster",
  level = 0.95,
  seed = 1,
  keep_fit = FALSE,
  ...
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  /
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  object.

- outcome:

  Outcome column, `"food"` or `"nonfood"`.

- endog:

  `"education"`, `"participation"` or a 0/1 column.

- instrument:

  `"loo_cluster"` or a column name.

- covariates:

  Exogenous covariates of both equations (`"year"`, `"wave"` and
  `"country"` enter as factors).

- n:

  Optional subsample size
  ([`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)).

- copula:

  Copula family (`"N"`: rho is the correlation).

- margin:

  Margin of the outcome (a two-parameter GJRM margin, e.g. `"LN"`,
  `"GA"`, `"WEI"`, `"FISK"`).

- cluster:

  Cluster column (for the default instrument).

- level:

  Interval level.

- seed:

  Seed of the subsample.

- keep_fit:

  Keep the `gjrm` fit.

- ...:

  Further arguments for
  [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html).

## Value

An object of class `spc_endog`: a list with `table` (one row: `outcome`,
`endog`, `n`, `share_endog`, `theta`, `rho_lower`, `rho_upper`, `tau`,
`p_value` (Wald test of rho = 0 on the link scale), `first_z`, `effect`,
`effect_lower`, `effect_upper` (percent effect of the binary variable on
the outcome in the recursive model), `naive_effect`, `naive_lower`,
`naive_upper`, `outcome_icc`: the intra-cluster correlation of the naive
model's quantile residuals, see Details), `fit`, `settings`. The sign
convention of rho: a positive value means that the unobservables raising
the binary variable also raise consumption, so the naive effect is
biased upwards.

## Details

- `endog = "education"`: any formal education of the head (`heduc2` not
  `"None"`, or raw `heduc > 2`: none and pre-school are "None");

- `endog = "participation"`: the head worked in the last 7 days
  (`hOccupStat7D3 == "Occupied"`, or raw `hactiv7j == 1`);

- any other name: a 0/1 column.

Identification uses an exclusion restriction, `instrument`: by default
the leave-one-out mean of the binary variable in the household's cluster
(enumeration area; clusters are taken within strata when a `strata`
column is present), a local supply and norms shifter assumed to enter
the binary equation only; any column name can be given instead. The
instrument's z statistic in the binary equation is reported (`first_z`).
Identification also draws on the nonlinearity of the probit, so a weak
instrument leaves rho estimable but imprecise.

**The default instrument is invalid when consumption has a cluster
component** (local prices, markets, wealth of the neighbourhood) that is
correlated with the cluster's share of the endogenous variable: the
instrument then enters the outcome through that component, and the
recursive model attributes the cluster-level association to the
household's own variable. With a cluster factor that raises both, rho is
biased towards negative values and the recursive effect upwards, even
when there is no household-level endogeneity (a simulation with rho = 0
and a cluster effect of 0.3 on log consumption gives rho = -0.74 and a
recursive effect of +231% for a true +35%). `outcome_icc`, the
intra-cluster correlation of the quantile residuals of the naive outcome
model, measures that component: when it is clearly above 0 (the WAEMU
log consumption residuals have 0.24 to 0.31), the default instrument
should not be used to sign the endogeneity bias, and a printed caution
says so. A valid instrument must be a column whose exclusion can be
defended.

## See also

[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)

## Examples

``` r
# \donttest{
if (requireNamespace("GJRM", quietly = TRUE)) {
  # simulated: education raises food spending and shares an
  # unobservable with it (rho = 0.4)
  set.seed(5)
  n <- 1500
  cl <- rep(1:150, each = 10)
  z <- rnorm(150)[cl]
  e1 <- rnorm(n); e2 <- 0.4 * e1 + sqrt(1 - 0.16) * rnorm(n)
  ed <- as.integer(0.8 * z + e1 > 0)
  d <- data.frame(food = exp(12 + 0.3 * ed + 0.5 * e2), cluster = cl,
                  educ = ed, x = rnorm(n), weight = 1)
  ec <- endog_check(d, outcome = "food", endog = "educ",
                    covariates = "x")
  ec
}
#> <spc_endog> educ -> food (n = 1,500)
#>   endogeneity correlation 0.506 [0.378, 0.615], p = 7.01e-12;
#>       instrument z = 16.6
#>   effect on food: recursive 20.5% [7.69, 34.7]; naive 72.3% [63.9,
#>       81.1]
# }
```
