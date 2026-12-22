# Convert between sf polygons and mgcv polygon lists

mgcv's Markov random field smoother
(`s(region, bs = "mrf", xt = list(polys = ...))`) takes a named list of
two-column coordinate matrices in which `NA` rows separate the rings of
a region. `polys_from_sf()` builds such a list from an `sf` layer (as
the legacy script did with `polys.setup()`), and `sf_from_polys()`
converts it back.

## Usage

``` r
polys_from_sf(x, id = "region_id")

sf_from_polys(polys, crs = 4326)
```

## Arguments

- x:

  An `sf` data frame of polygons.

- id:

  Name of the column giving the list names (default `"region_id"`).

- polys:

  A named list of coordinate matrices.

- crs:

  Coordinate reference system of the result.

## Value

`polys_from_sf()` returns a named list of matrices; `sf_from_polys()`
returns an `sf` data frame with column `id`.

## Examples

``` r
g <- bloc_geometry()[1:3, ]
pl <- polys_from_sf(g)
str(pl[[1]])
#>  num [1:53, 1:2] -4.46 -4.39 -4.36 -4.26 -4.25 ...
#>  - attr(*, "dimnames")=List of 2
#>   ..$ : NULL
#>   ..$ : chr [1:2] "long" "lat"
sf_from_polys(pl)
#> Simple feature collection with 3 features and 1 field
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -7.08442 ymin: 5.218829 xmax: -3.716347 ymax: 10.41249
#> Geodetic CRS:  WGS 84
#>   id                       geometry
#> 1  1 MULTIPOLYGON (((-4.461135 5...
#> 2  2 MULTIPOLYGON (((-6.259067 7...
#> 3  3 MULTIPOLYGON (((-6.321333 9...
```
