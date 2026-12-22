# Stratified cluster subsample of a profile

Draws whole clusters (enumeration areas) within groups (see `by`), so
that the subsample keeps the clustering of the survey design and the
share of each group. Used by the layer 9 functions
([`dependence_shift()`](https://brassbe1982.github.io/RegionSPC/reference/dependence_shift.md),
[`endog_check()`](https://brassbe1982.github.io/RegionSPC/reference/endog_check.md),
[`adjacency_sensitivity()`](https://brassbe1982.github.io/RegionSPC/reference/adjacency_sensitivity.md),
[`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md),
[`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md))
to keep new copula fits feasible: a full corrected WAEMU fit takes
hours, a fit on 15,000 to 20,000 households minutes.

## Usage

``` r
subsample_profile(
  profile,
  n,
  by = c("country", "year", "region_id"),
  cluster = "cluster",
  seed = NULL,
  weight = "weight",
  rescale = TRUE
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  /
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  object or data frame with a cluster column.

- n:

  Target number of households.

- by:

  Grouping columns within which clusters are drawn (absent columns are
  ignored); by default country, year and region, so that every region of
  the profile stays in the subsample.

- cluster:

  Cluster column (`"cluster"`; `"grappe"` in raw files).

- seed:

  Optional random seed (the random number stream of the session is
  restored afterwards).

- weight:

  Weight column rescaled when `rescale = TRUE` (ignored when absent).

- rescale:

  Multiply the weights by the inverse second-phase sampling fraction of
  their group (see Details).

## Value

The subsample (same class as `profile`), with attribute `subsample`:
target `n`, households drawn `n`, `fraction`, `clusters` drawn, the
grouping columns `by`, `seed`, `rescaled` and `weight_factor` (range of
the weight multipliers).

## Details

The sampling fraction is `n / nrow(profile)`, applied to the clusters of
every group (at least one cluster per group), so the number of
households drawn is close to, not exactly, `n`. Because the number of
clusters drawn in a group is rounded (and at least one), the realised
fraction \\k_g / N_g\\ varies between groups (from 0.069 to 0.100 for a
10,000-household WAEMU subsample, from 0.029 to 0.056 for 5,000). With
`rescale = TRUE` (default) the survey weights are therefore multiplied
by the inverse second-phase fraction \\N_g / k_g\\ of their group
(two-phase weights), so that the weighted subsample represents the
population as the full sample does; unchanged weights over-represent the
groups whose fraction was rounded up, also after normalisation to mean
1.

The subsample is a stratified cluster sample within the groups `by`. The
design strata of the profile, which are finer (region x milieu in the
EHCVM), are no longer sampled in fixed proportions and many keep a
single cluster (169 of 283 strata in a 5,000-household WAEMU subsample),
so variance estimation on a subsample should treat the groups `by` as
the strata, as
[`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)
does.

## Examples

``` r
p <- as_profile(waemu_synthetic)
s <- subsample_profile(p, n = 800, seed = 1)
nrow(s)
#> [1] 800
attr(s, "subsample")
#> $n_target
#> [1] 800
#> 
#> $n
#> [1] 800
#> 
#> $fraction
#> [1] 0.3267974
#> 
#> $clusters
#> [1] 100
#> 
#> $by
#> [1] "country" "year"   
#> 
#> $seed
#> [1] 1
#> 
#> $rescaled
#> [1] TRUE
#> 
#> $weight_factor
#> [1] 3.00000 3.09375
#> 
# whole clusters are kept
all(table(s$cluster) == table(p$cluster)[names(table(s$cluster))])
#> [1] TRUE
# the weighted subsample represents the same population
c(sum(p$weight), sum(s$weight))
#> [1] 1175928 1185271
```
