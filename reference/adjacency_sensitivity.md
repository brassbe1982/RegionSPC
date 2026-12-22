# Sensitivity of the regional effects to the adjacency graph

Re-estimates the regional effects under alternative neighbourhood graphs
of the Markov random field smoother and compares the regional maps by
rank correlation (Section 5.2.4 of the companion article): queen and
rook contiguity, contiguity within national borders, distance bands and
k nearest neighbours (see
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md);
islands are linked to their nearest region as in
[`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)),
and, for WAEMU, the scrambled graph of the published fit (`"legacy"`,
audit finding A9).

## Usage

``` r
adjacency_sensitivity(
  profile,
  types = c("queen", "rook", "within_country", "distance", "knn"),
  reference = types[1],
  engine = c("gam", "mplpms"),
  geometry = bloc_geometry(),
  covariates = c("year", "wave", "Residency", "hgender2", "hage", "heduc2", "hhsize"),
  k = 4,
  d = NULL,
  n = NULL,
  top = 10,
  region = "region_id",
  country = "country",
  seed = 1,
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

- types:

  Graph types; `reference` must be among them.

- reference:

  Graph against which the others are compared.

- engine:

  `"gam"` or `"mplpms"`.

- geometry:

  `sf` layer of the regions (default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)).

- covariates:

  Covariates of the mean equations (`"year"` and `"wave"` enter as
  factors, `"hage"` as a smooth).

- k, d:

  Parameters of the `"knn"` and `"distance"` graphs.

- n:

  Optional subsample size
  ([`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)).

- top:

  Size of the top and bottom sets compared.

- region, country:

  Region and country columns.

- seed:

  Seed of the subsample.

- ...:

  Further arguments for
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  (engine `"mplpms"`).

## Value

An object of class `spc_adjacency_sensitivity`: a list with `effects`
(long: `type`, `parameter`, `region_id`, `region_effect`, `total`),
`comparison` (per type and parameter: Spearman and Pearson correlations
of the total effects with the reference, Spearman of the spatial
effects, the largest absolute difference, and the overlaps of the `top`
highest and lowest regions), `graphs` (links per type) and `settings`.

## Details

The compared quantity is the **regional total effect**, the country
random effect plus the spatial effect of the region, because under
within-country contiguity the MRF absorbs the country levels; the
spatial effect alone is also reported. Two engines:

- `"gam"` (default): each mean equation (log food, log non-food) is
  fitted on its own with
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) (Gaussian on
  the log scale, which is the log-normal margin), using the survey
  weights normalised to mean

  1.  Fast enough for the full sample.

- `"mplpms"`: the full copula regression
  [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  with a reduced formula (the regional smoother in the mean and
  dependence equations, not in the scale equations), on a subsample `n`;
  it adds the dependence equation.

## See also

[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md),
[`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md),
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)

## Examples

``` r
# \donttest{
if (requireNamespace("mgcv", quietly = TRUE)) {
  set.seed(6)
  sim <- mplpms_simulate(n = 1500, n_regions = 12, ncol = 4)
  as <- adjacency_sensitivity(sim$data, types = c("rook", "queen", "knn"),
                              reference = "rook",
                              geometry = sim$geometry,
                              covariates = c("year", "x1", "x2"), k = 3)
  as$comparison
}
#>    type reference parameter regions spearman_total pearson_total
#> 1 queen      rook       mu1      12       0.993007     0.9999147
#> 2 queen      rook       mu2      12       0.993007     0.9993053
#> 3   knn      rook       mu1      12       1.000000     0.9997674
#> 4   knn      rook       mu2      12       0.986014     0.9989772
#>   spearman_region max_abs_diff top_overlap bottom_overlap top
#> 1        0.993007  0.005583457          10             10  10
#> 2        0.972028  0.010308720          10             10  10
#> 3        1.000000  0.012790291          10             10  10
#> 4        0.979021  0.015299702          10             10  10
# }
```
