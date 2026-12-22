# Survey design of a profile

Builds the `survey` design object of a profile:
`svydesign(ids = ~cluster, strata = ~strata, weights = ~w, nest = TRUE)`,
with `w` the household weight (times household size for
`unit = "person"`). Useful to cross-check
[`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
against `convey`.

## Usage

``` r
profile_design(profile, unit = c("person", "household"), welfare = NULL)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- unit:

  `"person"` or `"household"`.

- welfare:

  Optional welfare column to add as `welfare` (default
  `total / hhsize`).

## Value

A `survey.design2` object whose data contain the profile columns, `w`
and `welfare`.

## Examples

``` r
des <- profile_design(as_profile(waemu_synthetic))
des
#> Stratified 1 - level Cluster Sampling design (with replacement)
#> With (306) clusters.
#> survey::svydesign(ids = ~cluster, strata = ~strata, weights = ~w, 
#>     nest = TRUE, data = d)
```
