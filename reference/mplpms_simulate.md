# Simulate data for the MPLPMS

Draws households on a grid of regions with log-normal food and non-food
consumption joined by a Gaussian copula: smooth spatial effects in both
means, two covariates, a year effect, and a known Kendall's tau. Used by
the tests and examples to check that
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
recovers the truth.

## Usage

``` r
mplpms_simulate(
  n = 2000,
  n_regions = 12,
  ncol = 4,
  tau = 0.35,
  sigma = c(0.5, 0.6),
  beta = matrix(c(0.2, 0.3, 0.1, 0.4), 2),
  year_effect = 0.1,
  weight_mean = 375
)
```

## Arguments

- n:

  Number of households.

- n_regions:

  Number of regions (laid out on a grid with `ncol` columns).

- ncol:

  Grid columns.

- tau:

  Kendall's tau of the Gaussian copula.

- sigma:

  Standard deviations of the two log responses.

- beta:

  Coefficients of `x1` (continuous) and `x2` (binary) in the two mean
  equations (a 2 x 2 matrix, one column per equation).

- year_effect:

  Effect of the second year on both log means.

- weight_mean:

  Mean of the (log-normal) sampling weights.

## Value

A list with `data` (a data frame with `food`, `nonfood`, `region_id`,
`region`, `country`, `year`, `weight`, `x1`, `x2`, `hhsize`,
`poverty_line`), `geometry` (an `sf` grid), `adjacency` (rook
contiguity,
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md))
and `truth` (`tau`, `rho`, `effects`: the region effects of the two
means, centred).

## Examples

``` r
sim <- mplpms_simulate(n = 500, n_regions = 6, ncol = 3)
head(sim$data)
#>        food   nonfood region_id region country year    weight         x1  x2
#> 1  825304.0  325452.4         1     R1     AAA 2021 183.73933 -1.7794842  no
#> 2  190125.1  124396.8         3     R3     BBB 2021 813.74613 -0.5969675  no
#> 3 1386967.6 1075258.3         6     R6     BBB 2021 116.51190  0.1324237 yes
#> 4  353463.3  407038.5         2     R2     BBB 2021  89.95572 -1.1648086  no
#> 5  787429.7  604630.1         5     R5     BBB 2018 309.45996  0.5353343 yes
#> 6  477429.8  254436.2         6     R6     BBB 2018 643.76758 -0.4383609  no
#>   hhsize poverty_line
#> 1      8        2e+05
#> 2      2        2e+05
#> 3      8        2e+05
#> 4      2        2e+05
#> 5      4        2e+05
#> 6      7        2e+05
sim$truth$effects
#>   region_id         mu1         mu2
#> 1         1  0.21111497  0.22052406
#> 2         2  0.21111497  0.05532915
#> 3         3 -0.13529519 -0.14008617
#> 4         4  0.01982514  0.13001270
#> 5         5  0.01982514 -0.03518221
#> 6         6 -0.32658502 -0.23059753
```
