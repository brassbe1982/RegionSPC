# The WAEMU bloc specification

Built-in
[`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
for the eight member countries of the West African Economic and Monetary
Union, as used in the companion article. Côte d'Ivoire is monitored at
the second administrative level (33 regions) and the other seven
countries at the first level, giving 103 monitoring regions indexed 1 to
103 (`region_id`, the legacy `region_2`). The region crosswalk contains
the merges of the legacy script: Ménaka (Mali code 11) into Gao,
Taoudénit (Mali code 10) into Timbuktu, and Lomé commune (Togo code 6)
into Maritime. The poverty lines are the EHCVM `zref` values of each
country and survey year. The `legacy` element records the Burkina Faso
lines that the published analysis applied to every country (194,628.8 in
2018 and 247,806 in 2021; audit finding A1).

## Usage

``` r
bloc_waemu()
```

## Value

A `bloc_spec` object.

## See also

[waemu_crosswalk](https://brassbe1982.github.io/RegionSPC/reference/waemu_crosswalk.md),
[waemu_poverty_lines](https://brassbe1982.github.io/RegionSPC/reference/waemu_poverty_lines.md),
[waemu_regions](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md)

## Examples

``` r
spec <- bloc_waemu()
spec
#> <bloc_spec> WAEMU: 8 countries, 103 monitoring regions, currency XOF
#>   region merges: 3 region(s) combine several codes
#>   poverty lines for year(s): 2018, 2021
#>   regions per country: BEN=12 BFA=13 CIV=33 GNB=9 MLI=9 NER=8 SEN=14
#>       TGO=5
#>   legacy settings: yes
head(spec$regions)
#>   country code           region             admin1 region_id note
#> 1     CIV    1          Abidjan            Abidjan         1     
#> 2     CIV    2   Haut-Sassandra Sassandra-Marahoué         2     
#> 3     CIV    3             Poro            Savanes         3     
#> 4     CIV    4            Gbeke  Vallée du Bandama         4     
#> 5     CIV    5 Indénié-Djuablin              Comoé         5     
#> 6     CIV    6           Tonkpi          Montagnes         6     
spec$poverty_lines
#>    country year poverty_line
#> 1      BEN 2018     246541.5
#> 2      BEN 2021     287187.3
#> 3      BFA 2018     194628.8
#> 4      BFA 2021     247861.5
#> 5      CIV 2018     345520.3
#> 6      CIV 2021     369516.4
#> 7      GNB 2018     271071.8
#> 8      GNB 2021     298083.5
#> 9      MLI 2018     269485.2
#> 10     MLI 2021     277172.8
#> 11     NER 2018     181781.6
#> 12     NER 2021     195807.4
#> 13     SEN 2018     333440.5
#> 14     SEN 2021     369665.5
#> 15     TGO 2018     273618.5
#> 16     TGO 2021     295182.1
```
