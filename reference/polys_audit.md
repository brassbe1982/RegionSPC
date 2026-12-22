# Check that an mgcv polygon list is labelled with the right regions

mgcv matches the names of `xt$polys` to the levels of the smoothed
factor, so each polygon must carry the identifier of the region it
draws. `polys_audit()` locates a point inside each polygon and reports
the region of a reference layer that contains it. Applied to the legacy
`WAEMU.polys` list against
[waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md),
it shows whether the legacy MRF smoother used the intended
neighbourhoods.

## Usage

``` r
polys_audit(polys, x = bloc_geometry())
```

## Arguments

- polys:

  A named mgcv polygon list.

- x:

  Reference `sf` layer with `region_id` and `region` columns (default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)).

## Value

A data frame with one row per polygon: `name`, `region_named` (the
region whose id is the polygon's name), `region_found` and `id_found`
(the region containing the polygon), and `match`.

## Examples

``` r
g <- bloc_geometry()
pl <- polys_from_sf(g[1:5, ])
polys_audit(pl, g)
#>   name     region_named     region_found id_found match
#> 1    1          Abidjan          Abidjan        1  TRUE
#> 2    2   Haut-Sassandra   Haut-Sassandra        2  TRUE
#> 3    3             Poro             Poro        3  TRUE
#> 4    4            Gbeke            Gbeke        4  TRUE
#> 5    5 Indénié-Djuablin Indénié-Djuablin        5  TRUE
names(pl) <- rev(names(pl))   # mislabelled list
polys_audit(pl, g)
#>   name     region_named     region_found id_found match
#> 1    5 Indénié-Djuablin          Abidjan        1 FALSE
#> 2    4            Gbeke   Haut-Sassandra        2 FALSE
#> 3    3             Poro             Poro        3  TRUE
#> 4    2   Haut-Sassandra            Gbeke        4 FALSE
#> 5    1          Abidjan Indénié-Djuablin        5 FALSE
```
