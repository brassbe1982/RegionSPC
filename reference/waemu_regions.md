# WAEMU monitoring regions

Simplified polygons of the 103 WAEMU monitoring regions, built from
openly licensed boundaries by `data-raw/waemu_regions_open.R`:

## Usage

``` r
waemu_regions
```

## Format

An `sf` data frame with 103 rows and columns `region_id`, `region`,
`admin1`, `country`, `country_name` and `geometry` (multipolygons, WGS
84). The names are those of
[waemu_crosswalk](https://brassbe1982.github.io/RegionSPC/reference/waemu_crosswalk.md).

## Source

geoBoundaries (<https://www.geoboundaries.org>), simplified gbOpen
layers BEN-ADM1-11314189, BFA-ADM1-92566538, CIV-ADM2-98640826,
GNB-ADM1-76643164, MLI-ADM1-92416918, SEN-ADM1-71046170 and
TGO-ADM1-44829518; Natural Earth 1:10m Admin 1 - States, Provinces
(<https://www.naturalearthdata.com>).

## Details

- geoBoundaries gbOpen (Runfola et al. 2020) first-level units of Benin
  (public domain), Burkina Faso and Mali (CC BY 4.0), Guinea-Bissau and
  Togo (ODbL 1.0, OpenStreetMap contributors) and Senegal (CC BY 3.0
  IGO), and second-level units of Côte d'Ivoire (CC BY 4.0);

- Natural Earth 1:10m admin-1 units of Niger (public domain), because
  the geoBoundaries Niger layer merges Tahoua with Agadez and Zinder
  with Diffa.

Each source feature is matched to a monitoring region through an
explicit name crosswalk (for example `Atlanique` to Atlantique,
`Koulikouro` to Koulikoro, `Tombouctou` to Timbuktu, `Me` to La Mé,
`Maritime Region` to Maritime). The Mali layer has the eight regions and
Bamako that predate Ménaka and Taoudénit, and the Togo layer includes
Lomé in Maritime, so the merges of the survey (Ménaka into Gao,
Taoudénit into Timbuktu, Lomé commune into Maritime) hold by
construction. Because neighbouring countries come from different
sources, gaps and overlaps along their common borders were removed
(closing of the outline, then mapshaper's `-clean`), and the layer was
simplified with
`rmapshaper::ms_simplify(keep = 0.25, keep_shapes = TRUE)`, which keeps
shared borders. Queen contiguity gives 234 links; every region has a
neighbour, and the 11 national borders shared by member countries are
all crossed.

Attribution and licence terms of each source are in
`system.file("COPYRIGHTS", package = "RegionSPC")`. The Guinea-Bissau
and Togo polygons are derived from OpenStreetMap data, (c) OpenStreetMap
contributors, available under the Open Database License (ODbL 1.0); a
database adapted from them must be shared under the ODbL.

The geometry of the published analysis (GADM 3.6) is not distributed,
because the GADM licence forbids redistribution; it can be rebuilt from
the user's copy of the legacy data with
`bloc_geometry(polys = WAEMU.polys, source = "legacy_polys")`.

## References

Runfola, D. et al. (2020). geoBoundaries: A global database of political
administrative boundaries. *PLOS ONE* 15(4): e0231866.
[doi:10.1371/journal.pone.0231866](https://doi.org/10.1371/journal.pone.0231866)

## See also

[`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)

## Examples

``` r
if (requireNamespace("sf", quietly = TRUE)) {
  print(waemu_regions[1:3, ])
}
#> Simple feature collection with 3 features and 5 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -7.08442 ymin: 5.218829 xmax: -3.716347 ymax: 10.41249
#> Geodetic CRS:  WGS 84
#>   region_id         region             admin1 country  country_name
#> 1         1        Abidjan            Abidjan     CIV Côte d'Ivoire
#> 2         2 Haut-Sassandra Sassandra-Marahoué     CIV Côte d'Ivoire
#> 3         3           Poro            Savanes     CIV Côte d'Ivoire
#>                         geometry
#> 1 MULTIPOLYGON (((-4.461135 5...
#> 2 MULTIPOLYGON (((-6.259067 7...
#> 3 MULTIPOLYGON (((-6.321333 9...
```
