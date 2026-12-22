# Region adjacency for spatial smoothers

Builds the neighbourhood structure of the monitoring regions, returned
both as an `spdep`-style `nb` list and as the `xt` argument of mgcv's
Markov random field smoother (`s(region_id, bs = "mrf", xt = xt)`).

## Usage

``` r
region_adjacency(
  x = bloc_geometry(),
  type = c("queen", "rook", "within_country", "distance", "knn", "polys"),
  id = "region_id",
  d = NULL,
  k = 4,
  polys = NULL
)
```

## Arguments

- x:

  An `sf` layer from
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md).

- type:

  One of `"queen"`, `"rook"`, `"within_country"`, `"distance"`, `"knn"`,
  `"polys"`.

- id:

  Column of `x` that identifies regions (the factor levels of the
  smoother).

- d:

  Distance threshold in km for `type = "distance"`.

- k:

  Number of neighbours for `type = "knn"`.

- polys:

  mgcv polygon list for `type = "polys"`; by default built from `x` with
  [`polys_from_sf()`](https://brassbe1982.github.io/RegionSPC/reference/polys_from_sf.md).

## Value

An object of class `spc_adjacency`: a list with `nb` (class `"nb"`, with
`region.id` attribute), `xt` (for mgcv), `type`, `ids` and `islands`
(ids with no neighbour).

## Details

- `"queen"`: regions sharing at least one boundary point;

- `"rook"`: regions sharing a boundary segment;

- `"within_country"`: queen contiguity restricted to regions of the same
  country;

- `"distance"`: regions whose representative points are within `d`
  kilometres (by default the smallest distance that gives every region a
  neighbour);

- `"knn"`: the `k` nearest regions (made symmetric);

- `"polys"`: the legacy route, `xt = list(polys = polys)`, with which
  mgcv computes the neighbours itself (this reproduces the published
  models; `nb` is mgcv's own neighbour list when available). mgcv
  matches polygons to regions by the names of the list, so a supplied
  list is checked with
  [`polys_audit()`](https://brassbe1982.github.io/RegionSPC/reference/polys_audit.md)
  against `x`, with a warning when polygons carry the identifier of
  another region: in the legacy `WAEMU.polys` list only 5 of 103 names
  match the region drawn, and the resulting graph shares 31 of its 231
  links with the true contiguity. The default `"queen"` graph is the
  correct contiguity.

Contiguity is computed with `sf` (GEOS), so `spdep` is not required.

## Examples

``` r
g <- bloc_geometry()
a <- region_adjacency(g, "queen")
a
#> <spc_adjacency> type 'queen': 103 regions, 234 links, mean 4.54
#>     neighbours
#>   mgcv xt element: nb
a3 <- region_adjacency(g, "knn", k = 3)
summary(lengths(a3$nb))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   3.000   3.000   4.000   3.767   4.000   7.000 
```
