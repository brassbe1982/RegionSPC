# Simulate a regional bloc of household consumption surveys

Generates a synthetic bloc (countries, regions, enumeration areas,
households) observed in two or more survey profiles, with a stratified
two-stage cluster design, log-normal food and non-food consumption
joined by a copula, regional effects that are spatially smooth (a Markov
random field on the region adjacency) or independent, and **known
shifts** injected in selected regions. The population values of the
indices are returned with the data, so that estimators, standard errors
and signal rules can be checked against the truth (the Monte Carlo
studies in `inst/montecarlo/` use it).

## Usage

``` r
simulate_bloc(
  geometry = NULL,
  n_countries = 3L,
  regions_per_country = 4L,
  years = c(2018L, 2021L),
  ea_per_region = 12L,
  hh_per_ea = 12L,
  icc = 0.2,
  mu = c(food = 12.2, nonfood = 11.9),
  sigma = c(food = 0.55, nonfood = 0.65),
  tau = 0.35,
  copula = c("N", "C0", "F"),
  region_effect = c("mrf", "re", "none"),
  region_sd = 0.2,
  region_cor = 0.6,
  mrf_lambda = 0.9,
  country_sd = 0.15,
  urban_share = c(0.2, 0.5),
  urban_effect = 0.3,
  trend = 0,
  inflation = 0.02,
  hhsize_mean = 5,
  weight_cv = 0.3,
  region_households = 50000,
  shifts = NULL,
  poverty_lines = NULL,
  line_ratio = 0.75,
  truth = TRUE,
  n_truth = 100L,
  population_seed = NULL,
  seed = NULL,
  profile = FALSE
)
```

## Arguments

- geometry:

  Optional `sf` layer with columns `region_id`, `region` and `country`
  (e.g.
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  for the 103 WAEMU regions). By default a grid of `n_countries` x
  `regions_per_country` square regions.

- n_countries, regions_per_country:

  Size of the default grid bloc (`regions_per_country` may be a vector,
  one value per country).

- years:

  Survey years of the profiles (one or more).

- ea_per_region:

  Enumeration areas sampled per region and profile (a scalar, or one
  value per region in the order of `geometry`).

- hh_per_ea:

  Households sampled per enumeration area.

- icc:

  Intra-cluster correlation of the log responses.

- mu:

  Base log means of per-capita food and non-food consumption.

- sigma:

  Standard deviations of the log responses within a stratum.

- tau:

  Kendall's tau of the household copula.

- copula:

  `"N"` (Gaussian), `"C0"` (Clayton, \\\tau \> 0\\) or `"F"` (Frank).

- region_effect:

  `"mrf"`, `"re"` or `"none"`.

- region_sd:

  Standard deviation of the regional effects.

- region_cor:

  Correlation of the food and non-food regional effects.

- mrf_lambda:

  Spatial dependence of the Leroux field (0 to 1).

- country_sd:

  Standard deviation of the country effects.

- urban_share:

  Range of the urban share of households in a region (drawn uniformly; a
  single value gives a constant share).

- urban_effect:

  Log-mean premium of the urban stratum.

- trend:

  Real growth of the log means per profile.

- inflation:

  Annual inflation of prices and poverty lines.

- hhsize_mean:

  Mean household size.

- weight_cv:

  Coefficient of variation of the non-informative weight adjustments.

- region_households:

  Mean number of households in a region.

- shifts:

  Data frame of injected shifts (see Details), or `NULL`.

- poverty_lines:

  Optional data frame of poverty lines (`country`, `year`,
  `poverty_line`).

- line_ratio:

  Level of the default poverty lines (see Details).

- truth:

  Compute the population index values with
  [`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md)
  (with `n_truth`).

- n_truth:

  Grid size passed to
  [`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md).

- population_seed, seed:

  Random seeds of the population and of the sample (see Details).

- profile:

  Return an
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object instead of the raw data frame.

## Value

A data frame with one row per household and the EHCVM-style columns that
[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
reads by default: `country`, `region`, `region_id`, `year`, `vague`,
`strata`, `milieu` (1 urban, 2 rural), `grappe` (enumeration area),
`hhid`, `hhweight`, `hhsize`, `dali`, `dnal`, `dtot` (household food,
non-food and total consumption), `food_pc`, `nonfood_pc` (per capita)
and `zref` (poverty line). Use
`as_profile(x, region_id = "region_id", strata = "strata")`, or
`profile = TRUE`. Attribute `truth`, a list with

- `indices`: the population index values by region and year (a data
  frame from
  [`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md);
  `NULL` when `truth = FALSE`);

- `regional`: the population parameters by region and year (log means by
  stratum, `sigma1`, `sigma2`, `tau`, `poverty_line`, `shifted`);

- `regions`: country and regional effects, urban shares and stratum
  sizes;

- `shifts` (the injected shifts, with `from`) and `shifted` (the ids of
  the shifted regions);

- `poverty_lines`;

- `mplpms`: the parameters of the MPLPMS of per-capita consumption
  (`tau`, `sigma`, `effects` = country plus regional effects, centred,
  `urban_effect`, `year_effects`);

- `params`: the call's arguments; `geometry` and `adjacency` (its queen
  contiguity from
  [`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md),
  usable as the `xt` of
  [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)).

## Details

**Population model.** For a household in stratum \\h\\ (urban or rural)
of region \\r\\, country \\k\\, profile \\t\\, the per-capita
consumption of food (\\j = 1\\) and non-food (\\j = 2\\) is \$\$\log
y\_{j} = \mu_j + a_k + u\_{rj} + \delta\_{U} 1(h = urban) + \gamma t +
\log P_t + \sigma_j (\sqrt{icc}\\\xi\_{cj} + \sqrt{1 - icc}\\
\epsilon\_{ij}),\$\$ where \\a_k\\ is a country effect, \\u\_{rj}\\ the
regional effect, \\P_t = (1 + inflation)^{(year - year_1)}\\ the price
level, \\\xi_c\\ a standard bivariate normal enumeration-area (cluster)
effect with correlation \\\rho = \sin(\pi\tau/2)\\ and
\\(\epsilon\_{i1}, \epsilon\_{i2})\\ standard normal margins joined by
the copula (`"N"` Gaussian, `"C0"` Clayton, `"F"` Frank) with Kendall's
tau \\\tau\\. `icc` is thus the intra-cluster correlation of each log
response; with the Gaussian copula each region-stratum pair is exactly
bivariate log-normal with standard deviations \\\sigma_j\\ and Kendall's
tau \\\tau\\. Household totals are the per-capita values times the
household size, which is drawn independently (1 + Poisson), so person-
and household-level distributions of per-capita consumption coincide.

**Regional effects.** `"mrf"`: a proper (Leroux) Gaussian Markov random
field on the queen adjacency of `geometry`, precision \\\lambda (D -
W) + (1 - \lambda) I\\, rescaled to an average marginal standard
deviation `region_sd`; `"re"`: independent normal effects; `"none"`. The
non-food effect is `region_cor` times the food effect plus an
independent field. Effects are centred over regions; country effects
over countries.

**Design.** Each region has two strata (urban, rural; `urban_share` of
its households are urban). In each profile, `ea_per_region` enumeration
areas are drawn (allocated proportionally, at least two per stratum when
`ea_per_region` is 4 or more; with 2 or 3 one stratum has a single area,
which adds no variance to the linearised standard errors, and with 1 the
region gets one area in each stratum) and `hh_per_ea` households in
each. A region observed in \\e\\ areas of two strata has \\e - 2\\
design degrees of freedom (see
[`confint.spc_index_table()`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md)).
The design weight is \\H\_{rh} / (n\_{rh} m)\\ times a non-informative
log-normal adjustment of coefficient of variation `weight_cv`, where
\\H\_{rh}\\ is the number of households in the stratum. Strata are
country x year x region x milieu (the default of
[`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)).

**Shifts.** `shifts` is a data frame with columns `region_id`, `type`,
`size` and optionally `from` (first year affected; default the last
year; a shift persists in later profiles):

- `"mean"`: `size` is added to both log means (a negative size is a fall
  in consumption, which raises poverty and leaves the scale-invariant
  inequality indices unchanged);

- `"inequality"`: both \\\sigma_j\\ are multiplied by \\1 + size\\, with
  the log means lowered by \\(\sigma\_{new}^2 - \sigma^2)/2\\ (a
  mean-preserving spread);

- `"dependence"`: `size` is added to Kendall's tau (household copula and
  cluster effects).

**Poverty lines** by country and year: `poverty_lines` (columns
`country`, `year`, `poverty_line`) or, by default, `line_ratio` times
\\\exp(\mu_1 + a_k) + \exp(\mu_2 + a_k)\\ (the sum of the medians in a
rural stratum of an average region), indexed to the price level \\P_t\\.

**Seeds.** `population_seed` fixes the population (country and regional
effects, urban shares, stratum sizes) and `seed` the sample, so that a
Monte Carlo study draws repeated samples from one population; the shift
scenarios of one `seed` use the same random numbers (common random
numbers). The random number generator state is restored after the
population is drawn with `population_seed`.

## See also

[`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md),
[`mplpms_simulate()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_simulate.md)
(a covariate-driven simulator for the MPLPMS alone)

## Examples

``` r
sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
                     ea_per_region = 6, hh_per_ea = 8,
                     shifts = data.frame(region_id = 2, type = "mean",
                                         size = -0.3),
                     population_seed = 1, seed = 2, n_truth = 60)
head(sim)
#>   country   region region_id year vague              strata milieu grappe hhid
#> 1     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1001
#> 2     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1002
#> 3     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1003
#> 4     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1004
#> 5     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1005
#> 6     C01 Region 1         1 2018     1 C01:2018:Region 1:1      1      1 1006
#>   hhweight hhsize      dali      dnal      dtot   food_pc nonfood_pc     zref
#> 1 1624.502      5 1725842.5  648309.9 2374152.4 345168.50  129661.98 244242.3
#> 2 1624.502      3  296930.0  285411.1  582341.2  98976.68   95137.04 244242.3
#> 3 1624.502      6  650394.8  583693.2 1234088.0 108399.13   97282.20 244242.3
#> 4 1624.502      7 3031046.1 1504813.6 4535859.7 433006.59  214973.37 244242.3
#> 5 1624.502      4  923895.7  713912.2 1637807.9 230973.94  178478.04 244242.3
#> 6 1624.502      3  810007.9  505985.7 1315993.6 270002.63  168661.91 244242.3
tr <- attr(sim, "truth")
tr$shifted
#> [1] 2
subset(tr$indices, index == "fgt0")
#>     country region_id   region year index     value
#> 97      C01         1 Region 1 2018  fgt0 0.2150591
#> 98      C01         2 Region 2 2018  fgt0 0.1791957
#> 99      C01         3 Region 3 2018  fgt0 0.1842997
#> 100     C02         4 Region 4 2018  fgt0 0.2398495
#> 101     C02         5 Region 5 2018  fgt0 0.2121384
#> 102     C02         6 Region 6 2018  fgt0 0.2399790
#> 103     C01         1 Region 1 2021  fgt0 0.2150591
#> 104     C01         2 Region 2 2021  fgt0 0.3606004
#> 105     C01         3 Region 3 2021  fgt0 0.1842997
#> 106     C02         4 Region 4 2021  fgt0 0.2398495
#> 107     C02         5 Region 5 2021  fgt0 0.2121384
#> 108     C02         6 Region 6 2021  fgt0 0.2399790
p <- as_profile(sim, region_id = "region_id", strata = "strata")
spc_indices(p, indices = c("gini", "fgt0"))
#> <spc_index_table> 2 indices x 6 groups x 2 years
#>   by: country x region; unit: person; welfare: total/hhsize
#>   growth: simple (2018 -> 2021); se: linearization
#>  country   region gini_2018 gini_2021 gini_change gini_se_2018 gini_se_2021
#>      C01 Region 1    0.2740    0.2673      -2.411      0.02857      0.04335
#>      C01 Region 2    0.3650    0.3408      -6.631      0.03957      0.06738
#>      C01 Region 3    0.2514    0.2351      -6.464      0.03003      0.03223
#>      C02 Region 4    0.3248    0.2797     -13.870      0.04330      0.03248
#>      C02 Region 5    0.2239    0.2688      20.040      0.01300      0.02619
#>      C02 Region 6    0.2359    0.2868      21.560      0.02610      0.02461
#>  fgt0_2018 fgt0_2021 fgt0_change fgt0_se_2018 fgt0_se_2021 n_2018 n_2021
#>    0.18590    0.3339       79.57      0.07145      0.10460     48     48
#>    0.14990    0.2480       65.49      0.07162      0.12940     48     48
#>    0.08392    0.1735      106.70      0.06024      0.04637     48     48
#>    0.09928    0.3151      217.40      0.05775      0.10190     48     48
#>    0.19630    0.1032      -47.42      0.04317      0.04542     48     48
#>    0.17960    0.2915       62.25      0.05767      0.13020     48     48
```
