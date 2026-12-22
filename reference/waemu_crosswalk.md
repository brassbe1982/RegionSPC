# WAEMU region crosswalk

Maps the region codes of the EHCVM welfare files of the eight WAEMU
countries to the 103 monitoring regions of the companion article.

## Usage

``` r
waemu_crosswalk
```

## Format

A data frame with 106 rows and 6 columns:

- country:

  ISO3 country code.

- code:

  EHCVM `region` code.

- region:

  Monitoring region name: the legacy `NAME_2` (GADM 3.6 spelling of the
  level-2 name for Côte d'Ivoire, level-1 name elsewhere). Only names
  are used; no GADM geometry is distributed.

- admin1:

  First-level administrative region (legacy GADM 3.6 spelling).

- region_id:

  Legacy region index 1 to 103 (`region_2`).

- note:

  Description of merges.

## Source

Derived from the legacy analysis data (no household records).

## Examples

``` r
head(waemu_crosswalk)
#>   country code           region             admin1 region_id note
#> 1     CIV    1          Abidjan            Abidjan         1     
#> 2     CIV    2   Haut-Sassandra Sassandra-Marahoué         2     
#> 3     CIV    3             Poro            Savanes         3     
#> 4     CIV    4            Gbeke  Vallée du Bandama         4     
#> 5     CIV    5 Indénié-Djuablin              Comoé         5     
#> 6     CIV    6           Tonkpi          Montagnes         6     
waemu_crosswalk[waemu_crosswalk$note != "", ]
#>     country code   region   admin1 region_id
#> 74      MLI   10 Timbuktu Timbuktu        73
#> 76      MLI   11      Gao      Gao        74
#> 102     TGO    6 Maritime Maritime        99
#>                                                                   note
#> 74    Taoudenit (10) merged into Timbuktu (6), as in the legacy script
#> 76            Menaka (11) merged into Gao (7), as in the legacy script
#> 102 Lome commune (6) merged into Maritime (1), as in the legacy script
```
