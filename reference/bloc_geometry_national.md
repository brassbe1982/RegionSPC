# National geometry of a bloc

Dissolves the region geometry of a bloc into one polygon per country
with
[`sf::st_union()`](https://r-spatial.github.io/sf/reference/geos_combine.html).

## Usage

``` r
bloc_geometry_national(spec = bloc_waemu(), geometry = NULL)
```

## Arguments

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md);
  default
  [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md).

- geometry:

  Optional region geometry (`sf` with a `country` column); default
  [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  of `spec`.

## Value

An `sf` data frame with columns `country`, `name` (when the
specification gives country names) and `geometry`, one row per country.

## Examples

``` r
nat <- bloc_geometry_national()
nat
#> Simple feature collection with 8 features and 2 fields
#> Geometry type: GEOMETRY
#> Dimension:     XY
#> Bounding box:  xmin: -17.52152 ymin: 4.360553 xmax: 15.96815 ymax: 24.99876
#> Geodetic CRS:  WGS 84
#>   country          name                       geometry
#> 1     BEN         Benin POLYGON ((1.651906 7.518576...
#> 2     BFA  Burkina Faso POLYGON ((2.09441 11.4835, ...
#> 3     CIV Côte d'Ivoire POLYGON ((-3.851405 5.22148...
#> 4     GNB Guinea-Bissau MULTIPOLYGON (((-16.10974 1...
#> 5     MLI          Mali POLYGON ((-9.136138 15.4972...
#> 6     NER         Niger POLYGON ((2.405041 11.94545...
#> 7     SEN       Senegal POLYGON ((-15.41443 13.7431...
#> 8     TGO          Togo POLYGON ((1.639167 7.757778...
```
