# FGT subgroup decomposition

Decomposes FGT(\\\alpha\\) poverty of each year additively over
subgroups: \\P = \sum_g (N_g/N) P_g\\. Each household is compared with
its own poverty line.

## Usage

``` r
fgt_decompose(
  profile,
  group = "country",
  alpha = c(0, 1, 2),
  welfare = NULL,
  unit = c("person", "household"),
  line = NULL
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

  FGT parameter(s): 0 headcount, 1 gap, 2 severity.

- welfare:

  Welfare column (`NULL` for `total / hhsize`).

- unit:

  `"person"` or `"household"`.

- line:

  Poverty-line column (default as in
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)).

## Value

A data frame with one row per year, alpha and group: `pop_share`, `fgt`,
`contribution` (`pop_share * fgt`) and `pct_contribution` (percentage of
the total).

## Examples

``` r
p <- as_profile(waemu_synthetic)
d <- fgt_decompose(p, group = "country", alpha = 0)
d
#>   year alpha group  pop_share       fgt contribution pct_contribution
#> 1 2018     0   BFA 0.23404318 0.1749905   0.04095534        18.706552
#> 2 2018     0   CIV 0.67689550 0.2414298   0.16342278        74.644157
#> 3 2018     0   TGO 0.08906131 0.1634568   0.01455768         6.649291
#> 4 2021     0   BFA 0.24061304 0.1499326   0.03607575        17.995785
#> 5 2021     0   CIV 0.66312736 0.2188737   0.14514116        72.401248
#> 6 2021     0   TGO 0.09625960 0.1999889   0.01925085         9.602967
tapply(d$contribution, d$year, sum)
#>      2018      2021 
#> 0.2189358 0.2004678 
```
