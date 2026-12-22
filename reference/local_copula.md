# Local copula selection and lower-tail dependence

Selects the copula family separately for each region, each country or a
set of flagged regions, on the probability integral transforms (PIT) of
the fitted MPLPMS margins (Section 5.2.3 of the companion article). The
MPLPMS imposes one family (Gaussian, without tail dependence) on all 103
regions; local selection shows where another form of dependence fits
better and, in particular, where joint extremes in the lower tail (a
shock compressing food and non-food spending at once) are more frequent
than the Gaussian copula implies.

## Usage

``` r
local_copula(
  x,
  by = "region_id",
  flagged = NULL,
  families = c("gaussian", "t", "clayton", "gumbel", "frank", "joe"),
  engine = c("auto", "rvinecopulib", "VineCopula", "grid"),
  min_n = 100,
  weighted = TRUE
)

# S3 method for class 'spc_local_copula'
plot(
  x,
  y = NULL,
  type = c("chart", "map"),
  geometry = NULL,
  id = "region_id",
  top = 40,
  ...
)
```

## Arguments

- x:

  An `mplpms` fit or an
  [`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md)
  data frame.

- by:

  Unit column: `"region_id"` (default), `"country"` or any column of
  `x`.

- flagged:

  Optional vector of units (values of `by`, e.g. the regions of
  [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)).
  Only those units are fitted, plus two pooled rows: `"flagged set"` and
  `"other units"`.

- families:

  Candidate families (rvinecopulib names: `"gaussian"`, `"t"`,
  `"clayton"`, `"gumbel"`, `"frank"`, `"joe"`).

- engine:

  `"auto"`, `"rvinecopulib"`, `"VineCopula"` or `"grid"`.

- min_n:

  Smallest number of households of a unit.

- weighted:

  Use the survey weights.

- y:

  Ignored.

- type:

  `"chart"` (lambda_L by unit, ordered, coloured by family, with the
  model-free tail concentration at q = 0.10 as open circles) or `"map"`
  (choropleth of lambda_L; needs `geometry`).

- geometry:

  `sf` layer for `type = "map"` (default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)).

- id:

  Identifier column of `geometry`.

- top:

  Number of units shown in the chart (largest lambda_L first).

- ...:

  Ignored.

## Value

An object of class `spc_local_copula`: a data frame with one row per
unit: `unit`, `n`, `family`, `rotation`, `gjrm_code`, `par`, `par2`,
`tau`, `lambda_L`, `lambda_U`, `aic`, `aic_gaussian`,
`delta_aic_gaussian` (AIC of the Gaussian copula minus that of the
selected family; positive when the selected family fits better),
`emp_lambda05`, `emp_lambda10`. Attributes `by`, `engine`. Its
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method draws
the lower-tail dependence chart (or a map).

## Details

The PIT pairs \\(u_1, u_2)\\ come from
[`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md);
since the margins condition on the covariates and on the regional
effects, the pairs of a unit are its copula data. For each unit with at
least `min_n` households the family is selected by AIC (survey weights,
normalised to mean 1, enter the likelihood) with one of three engines:

- `"rvinecopulib"`:
  [`rvinecopulib::bicop()`](https://vinecopulib.github.io/rvinecopulib/reference/bicop.html)
  over `families` (rotations included);

- `"VineCopula"`:
  [`VineCopula::BiCopSelect()`](https://rdrr.io/pkg/VineCopula/man/BiCopSelect.html)
  over the same families;

- `"grid"`: a built-in maximum-likelihood fit of the Gaussian, Clayton,
  survival Clayton, Gumbel, survival Gumbel and Frank copulas (the
  one-parameter GJRM families), with independence as the baseline.
  `"auto"` uses the first available.

For every unit the result gives the family, its GJRM code (to refit with
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)),
Kendall's tau, the lower- and upper-tail dependence coefficients
\\\lambda_L, \lambda_U\\ of the selected family (Clayton
\\2^{-1/\theta}\\; survival Gumbel and Joe \\2 - 2^{1/\theta}\\; t \\2
t\_{\nu+1}(-\sqrt{(\nu+1)(1-\rho)/(1+\rho)})\\; 0 for the Gaussian and
Frank copulas), the AIC gain over the Gaussian copula and the model-free
lower-tail concentration \\P(U_1 \< q, U_2 \< q)/q\\ at `q = 0.05` and
`0.10` (for the Gaussian copula with tau 0.35 it is about 0.28 at q =
0.10 and tends to 0 as q goes to 0).

## See also

[`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md),
[`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md),
[`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)

## Examples

``` r
# copula data with Clayton (lower-tail) dependence in region "A"
set.seed(3)
n <- 600
th <- 2
u <- runif(n); t <- runif(n)
v <- ((t^(-th / (1 + th)) - 1) * u^(-th) + 1)^(-1 / th)  # Clayton draw
pit <- data.frame(region_id = rep(c("A", "B"), each = n),
                  u1 = c(u, runif(n)), u2 = c(v, runif(n)), weight = 1)
lc <- local_copula(pit, engine = "grid")
lc[, c("unit", "family", "tau", "lambda_L", "emp_lambda10")]
#>   unit  family       tau  lambda_L emp_lambda10
#> 1    A clayton 0.5068155 0.7137287    0.4833333
#> 2    B   indep 0.0000000 0.0000000    0.0500000
plot(lc)
```
