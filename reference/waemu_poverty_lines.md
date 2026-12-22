# WAEMU poverty lines

National poverty lines (`zref`, CFA francs per person per year) of the
EHCVM welfare files, one per country and survey year.

## Usage

``` r
waemu_poverty_lines
```

## Format

A data frame with 16 rows and columns `country`, `year` and
`poverty_line`.

## Source

EHCVM 2018/19 and 2021/22 welfare files.

## Examples

``` r
waemu_poverty_lines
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
