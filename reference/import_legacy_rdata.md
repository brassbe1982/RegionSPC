# Import the legacy WAEMU analysis data

Loads the RData file of the legacy analysis
(`WAEMUDatPanl_comb_1821.RData`), whose household table stores a full
region polygon in every row (audit finding A5), drops that per-row
geometry, and returns a geometry-free profile together with the region
layer built once (one polygon per region). Loading the full legacy file
needs about 9 GB of memory.

## Usage

``` r
import_legacy_rdata(
  path,
  households = "WAEMUDatPanl",
  polys = "WAEMU.polys",
  crs = 4326
)

legacy_split_geometry(data, crs = 4326)
```

## Arguments

- path:

  Path to the RData file.

- households:

  Name of the household table in the file.

- polys:

  Name of the mgcv polygon list in the file (`NULL` to skip).

- crs:

  Coordinate reference system given to the region layer when the stored
  geometry has none.

- data:

  A legacy household table with a per-row `geometry` column.

## Value

A list with elements

- `households`: the household table without geometry, factors converted
  to character;

- `profile`:
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  of `households`;

- `regions`: an `sf` data frame with one row per region (`region`,
  `country`, `region_id`, geometry);

- `polys`: the stored polygon list (or `NULL`).

## Functions

- `legacy_split_geometry()`: Split an in-memory legacy table into a
  geometry-free table and a region layer.

## See also

[`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md),
[`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)

## Examples

``` r
# a two-region toy file with the legacy layout
sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0),
  c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
WAEMUDatPanl <- data.frame(NAME_2 = rep(c("A", "B"), each = 3),
  GID_0 = "BFA", region_2 = rep(c("1", "2"), each = 3), year = 2018,
  hhweight = 1, grappe = 1:6, milieu = 1, vague = 1, dali = 2e5,
  dnal = 1e5, dtot = 3e5, hhsize = 2, zref = 194628.8, pcexp = 1.4e5)
WAEMUDatPanl$geometry <- sf::st_sfc(rep(list(sq(0), sq(1)), each = 3))
f <- file.path(tempdir(), "legacy_toy.RData")
save(WAEMUDatPanl, file = f)
imp <- import_legacy_rdata(f, polys = NULL)
imp$profile
#> <spc_profile> bloc WAEMU: 6 households, 1 country, 2 regions
#>   years: 2018 (n=6)
#>   clusters: 6  strata: 2
#>   optional columns present: pcexp
imp$regions
#> Simple feature collection with 2 features and 3 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 0 ymin: 0 xmax: 2 ymax: 1
#> Geodetic CRS:  WGS 84
#>   region country region_id                       geometry
#> 1      A     BFA         1 POLYGON ((0 0, 1 0, 1 1, 0 ...
#> 2      B     BFA         2 POLYGON ((1 0, 2 0, 2 1, 1 ...
```
