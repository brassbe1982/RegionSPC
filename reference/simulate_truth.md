# Population values of the indices of a simulated bloc

Computes the population (superpopulation) values of the Phase I indices
of every region (or country) and profile of a bloc simulated by
[`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md),
by deterministic quadrature: a product grid of `n` x `n` mid-point
quantiles of the copula (through its conditional inverse, the Rosenblatt
transform) in each stratum, mixed over the urban and rural strata with
the population shares. With the Gaussian copula the cluster effect is
absorbed exactly (each stratum is bivariate log-normal); with another
copula and `icc > 0` the cluster effect is integrated on an additional
`n_ea` x `n_ea` grid. Population values depend only on the parameters,
so identical region-profiles are computed once. The mid-point error is
of order 1/n (it comes mainly from the truncated upper tail) and is
removed to first order by Richardson extrapolation, \\2 T(n) - T(n/2)\\
(`extrapolate = TRUE`; not applied to the headcount, a step function on
the grid whose error is below \\1/n\\): with `n = 600`, the Gini,
Atkinson, Watts and FGT values agree with 48 million random draws to
within 5e-5, and the Theil index to within 2e-4.

## Usage

``` r
simulate_truth(
  x,
  by = c("region", "country"),
  indices = NULL,
  epsilon = 0.5,
  n = 200L,
  n_ea = 7L,
  extrapolate = TRUE
)
```

## Arguments

- x:

  A data frame from
  [`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md)
  (or its `truth` attribute).

- by:

  `"region"` or `"country"` (a mixture of the regions with their numbers
  of households).

- indices:

  Indices, as in
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md);
  default all.

- epsilon:

  Atkinson inequality aversion.

- n:

  Grid size per dimension.

- n_ea:

  Grid size of the cluster effect for non-Gaussian copulas.

- extrapolate:

  Richardson extrapolation from the grids `n` and `n/2`.

## Value

A data frame with `country`, `region_id`, `region` (for
`by = "region"`), `year`, `index` and `value`.

## Details

Per-capita consumption is independent of the household size, so the
person-level values estimated by
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
(`unit = "person"`) and the household-level values coincide.

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 2,
                     ea_per_region = 4, hh_per_ea = 5, truth = FALSE,
                     population_seed = 1, seed = 1)
tv <- simulate_truth(sim, indices = c("gini", "fgt0"), n = 80)
head(tv)
#>   country region_id   region year index     value
#> 1     C01         1 Region 1 2018  gini 0.2989248
#> 2     C01         2 Region 2 2018  gini 0.2965305
#> 3     C02         3 Region 3 2018  gini 0.2983855
#> 4     C02         4 Region 4 2018  gini 0.2959106
#> 5     C01         1 Region 1 2021  gini 0.2989248
#> 6     C01         2 Region 2 2021  gini 0.2965305
simulate_truth(sim, by = "country", indices = "gini", n = 60)
#>   country year index     value
#> 1     C01 2018  gini 0.2983594
#> 2     C02 2018  gini 0.2986994
#> 3     C01 2021  gini 0.2983594
#> 4     C02 2021  gini 0.2986994
```
