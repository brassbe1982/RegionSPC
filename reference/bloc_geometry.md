# Region geometry of a bloc

Returns one `sf` row per monitoring region of a bloc, with the
`region_id`, `region` and `country` columns used by the rest of the
package. Three sources are available:

## Usage

``` r
bloc_geometry(
  spec = bloc_waemu(),
  regions = NULL,
  region_col = "region",
  polys = NULL,
  check = TRUE,
  source = NULL,
  relabel = TRUE
)
```

## Arguments

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md);
  default
  [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md).

- regions:

  Optional `sf` data frame of regions (source `"user"`), or the
  reference layer used to relabel `polys` (source `"legacy_polys"`).

- region_col:

  Name of the region-name column of `regions`.

- polys:

  Optional mgcv-style polygon list (named by `region_id`), converted
  with
  [`sf_from_polys()`](https://brassbe1982.github.io/RegionSPC/reference/polys_from_sf.md).
  For WAEMU the labels are checked against
  [waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md)
  with
  [`polys_audit()`](https://brassbe1982.github.io/RegionSPC/reference/polys_audit.md).

- check:

  If `TRUE`, check that the regions match those of `spec`.

- source:

  One of `"open"`, `"legacy_polys"` or `"user"`; `NULL` chooses from the
  arguments supplied.

- relabel:

  For `source = "legacy_polys"`: relabel the polygons by location
  (`TRUE`, the default) or keep the names of the list.

## Value

An `sf` data frame with columns `region_id`, `region`, `country` and
`geometry`, ordered by `region_id`.

## Details

- `"open"` (WAEMU only): the bundled layer
  [waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md),
  built from openly licensed boundaries (geoBoundaries and Natural
  Earth; see `system.file("COPYRIGHTS", package = "RegionSPC")`);

- `"legacy_polys"`: the exact polygons of the published analysis,
  rebuilt from the legacy mgcv list `WAEMU.polys` that the user supplies
  in `polys` (e.g. `import_legacy_rdata(path)$polys`). That list is
  derived from GADM 3.6, whose licence forbids redistribution, so it is
  not shipped with the package. Its names follow the GADM file order,
  not the region index (audit finding A9); with `relabel = TRUE` each
  polygon is given the identifier of the region of the reference layer
  (by default
  [waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md))
  that contains a point of its surface, which must be a one-to-one
  match;

- `"user"`: any `sf` layer supplied in `regions` (matched to the
  specification by the names in `region_col`, or by a `region_id`
  column), or an mgcv polygon list supplied in `polys` and used with its
  names as they are (with a warning when, as in `WAEMU.polys`, the names
  do not match the regions drawn).

By default the source is `"user"` when `regions` or `polys` is supplied
and `"open"` otherwise.

## See also

[waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md),
[`polys_audit()`](https://brassbe1982.github.io/RegionSPC/reference/polys_audit.md),
[`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)

## Examples

``` r
g <- bloc_geometry()
nrow(g)
#> [1] 103
head(sf::st_drop_geometry(g))
#>   region_id           region country
#> 1         1          Abidjan     CIV
#> 2         2   Haut-Sassandra     CIV
#> 3         3             Poro     CIV
#> 4         4            Gbeke     CIV
#> 5         5 Indénié-Djuablin     CIV
#> 6         6           Tonkpi     CIV
# a user-supplied layer, here a copy of three bundled regions
u <- bloc_geometry(regions = waemu_regions[1:3, ], check = FALSE)
u
#> Simple feature collection with 3 features and 3 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -7.08442 ymin: 5.218829 xmax: -3.716347 ymax: 10.41249
#> Geodetic CRS:  WGS 84
#>   region_id         region country                       geometry
#> 1         1        Abidjan     CIV MULTIPOLYGON (((-4.461135 5...
#> 2         2 Haut-Sassandra     CIV MULTIPOLYGON (((-6.259067 7...
#> 3         3           Poro     CIV MULTIPOLYGON (((-6.321333 9...
# the legacy polygons are rebuilt from a user-supplied mgcv list; a
# mislabelled toy list is relabelled by location
pl <- polys_from_sf(g[1:4, ])
names(pl) <- rev(names(pl))
bloc_geometry(polys = pl, source = "legacy_polys", check = FALSE)
#> Simple feature collection with 4 features and 3 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -7.08442 ymin: 5.218829 xmax: -3.716347 ymax: 10.41249
#> Geodetic CRS:  WGS 84
#>   region_id         region country                       geometry
#> 1         1        Abidjan     CIV MULTIPOLYGON (((-4.461135 5...
#> 2         2 Haut-Sassandra     CIV MULTIPOLYGON (((-6.259067 7...
#> 3         3           Poro     CIV MULTIPOLYGON (((-6.321333 9...
#> 4         4          Gbeke     CIV MULTIPOLYGON (((-4.659615 7...
```
