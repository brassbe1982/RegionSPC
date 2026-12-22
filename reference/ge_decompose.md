# Generalised entropy (Theil) decomposition into between and within groups

Splits GE(\\\alpha\\) inequality in each year into a within-group part,
\\\sum_g (N_g/N)^{1-\alpha} (Y_g/Y)^\alpha GE_g\\, and a between-group
part (the index of the distribution in which every household has its
group mean). For \\\alpha = 1\\ (Theil) the within weights are income
shares; for \\\alpha = 0\\ (mean log deviation) population shares.

## Usage

``` r
ge_decompose(
  profile,
  group = "country",
  alpha = 1,
  welfare = NULL,
  unit = c("person", "household")
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- group:

  Column defining the subgroups (e.g. `"country"`, `"region"`,
  `"milieu"`).

- alpha:

  GE parameter (0, 1 or 2).

- welfare:

  Welfare column (`NULL` for `total / hhsize`).

- unit:

  `"person"` or `"household"`.

## Value

A data frame with one row per year: `total`, `within`, `between`,
`between_share`; the attribute `groups` gives each group's population
share, income share, index and contribution.

## Examples

``` r
p <- as_profile(waemu_synthetic)
ge_decompose(p, group = "country")
#>   year index     total    within     between between_share
#> 1 2018   ge1 0.2430768 0.2222205 0.020856309    0.08580133
#> 2 2021   ge1 0.1993409 0.1921936 0.007147327    0.03585480
```
