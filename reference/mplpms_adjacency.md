# Adjacency for the MPLPMS spatial smoother, with an island fix

Wraps
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)
and links regions that have no neighbour (islands) to their nearest
region, so that every region of the Markov random field (MRF) smoother
is penalised towards its neighbours: with `islands = "nearest"` each
island is linked to the region whose representative point is closest.
Distances are great-circle distances between points on the surface of
each region. On the bundled open-licence WAEMU layer
([`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md))
queen contiguity leaves no island (the Bolama archipelago, region 63 in
Guinea-Bissau, touches Quinara), so the rule adds no link there; it
applies to other layers and adjacency types (e.g. a layer without
Quinara, or a coarser simplification).

## Usage

``` r
mplpms_adjacency(
  x = bloc_geometry(),
  type = "queen",
  islands = c("nearest", "none"),
  ...
)
```

## Arguments

- x:

  An `sf` layer from
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md).

- type:

  Adjacency type passed to
  [`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md).

- islands:

  `"nearest"` (default) links each island to its nearest region (both
  ways); `"none"` leaves islands unlinked (mgcv then leaves their effect
  unpenalised).

- ...:

  Further arguments for
  [`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)
  (`id`, `d`, `k`, `polys`).

## Value

An `spc_adjacency` object (see
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md))
whose `xt = list(nb = ...)` element can be passed to
[`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)
or
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md).
The element `island_links` records the added links.

## See also

[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md),
[`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)

## Examples

``` r
a <- mplpms_adjacency()
nrow(a$island_links)            # no island on the WAEMU layer
#> [1] 0
a$xt$nb[["63"]]                 # Bolama's neighbour: Quinara (60)
#> [1] 60
# without Quinara, Bolama becomes an island and is linked to its nearest
# region
g <- bloc_geometry()
mplpms_adjacency(g[g$region_id != 60, ])$island_links
#>   island linked_to distance_km
#> 1     63        62    70.86289
```
