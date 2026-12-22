# Weighted Lorenz curves

Lorenz curves of per-capita welfare by group (survey year by default),
with survey weights.

## Usage

``` r
plot_lorenz(
  profile,
  by = "year",
  weights = TRUE,
  welfare = NULL,
  unit = c("person", "household"),
  n_points = 200
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- by:

  Grouping column(s) of the profile, e.g. `"year"` (default) or
  `"country"`; several columns are combined.

- weights:

  Use survey weights (`weight`, times `hhsize` when `unit = "person"`);
  `FALSE` gives unweighted curves.

- welfare:

  Welfare column; `NULL` uses `total / hhsize`.

- unit:

  `"person"` or `"household"`.

- n_points:

  Number of points kept per curve.

## Value

A `ggplot` object; the curve data (with the Gini of each group) are in
its `data`.

## Examples

``` r
p <- as_profile(waemu_synthetic)
plot_lorenz(p)

plot_lorenz(p, by = "country")
```
