# DFL reweighting decomposition of an index change

DiNardo-Fortin-Lemieux decomposition of the change of an index between
two years into a composition effect (households' characteristics) and a
within (structure) effect. A weighted logit of the year-2 indicator on
the covariates, fitted on the pooled sample, gives the reweighting
factor \\\psi(x) = \[P(t_1 \| x) / P(t_2 \| x)\] \[P(t_2) / P(t_1)\]\\
that gives year-2 households the covariate distribution of year 1. With
\\C\\ the index of year-2 welfare under the reweighted year-2 sample,
\\I_2 - I_1 = (I_2 - C) + (C - I_1)\\: composition plus within.

## Usage

``` r
dfl_decompose(
  profile,
  covariates,
  years = NULL,
  index = "fgt0",
  by = NULL,
  welfare = NULL,
  unit = c("person", "household"),
  line = NULL,
  trim = 0.99,
  epsilon = 0.5
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- covariates:

  Character vector of covariate columns (factors or numeric) of the
  logit.

- years:

  Base and comparison years.

- index:

  Index (any of
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)'s
  indices).

- by:

  Optional grouping column; the logit is fitted once on the whole sample
  and the decomposition computed per group.

- welfare:

  Welfare column (`NULL` for `total / hhsize`).

- unit:

  `"person"` or `"household"`.

- line:

  Poverty-line column (default as in
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)).

- trim:

  Upper quantile at which the reweighting factor is trimmed (`NULL` for
  no trimming).

- epsilon:

  Atkinson parameter.

## Value

A data frame with one row per group: `i0`, `i1`, `counterfactual`,
`change`, `composition`, `within`, `composition_share`. The attribute
`model` holds the fitted logit.

## Examples

``` r
p <- as_profile(waemu_synthetic)
p$urban <- factor(p$milieu == 1)
dfl_decompose(p, covariates = c("urban", "hhsize", "hage"),
              index = "fgt0", by = "country")
#>   group index year0 year1        i0        i1 counterfactual      change
#> 1   BFA  fgt0  2018  2021 0.1749905 0.1499326      0.1354095 -0.02505789
#> 2   CIV  fgt0  2018  2021 0.2414298 0.2188737      0.2087011 -0.02255612
#> 3   TGO  fgt0  2018  2021 0.1634568 0.1999889      0.1974251  0.03653210
#>   composition      within composition_share
#> 1 0.014523099 -0.03958099       -0.57958188
#> 2 0.010172642 -0.03272876       -0.45099248
#> 3 0.002563813  0.03396829        0.07017972
```
