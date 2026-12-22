# Synthetic WAEMU households

Simulated household welfare records with the column layout of the EHCVM
welfare files and the regions and poverty lines of Burkina Faso, Côte
d'Ivoire and Togo, for 2018 and 2021. They are not survey data; they
serve the examples and tests.

## Usage

``` r
waemu_synthetic
```

## Format

A data frame with 2,448 rows and 23 columns (`country`, `year`, `hhid`,
`grappe`, `menage`, `vague`, `region`, `milieu`, `hhweight`, `hhsize`,
`eqadu1`, `eqadu2`, `hgender`, `hage`, `heduc`, `hdiploma`, `dali`,
`dnal`, `dtot`, `pcexp`, `zref`, `def_spa`, `def_temp`).

## Source

Simulated by `data-raw/make_data.R`.

## Examples

``` r
head(waemu_synthetic)
#>   country year  hhid grappe menage vague region milieu hhweight hhsize eqadu1
#> 1     BFA 2018 10101    101      1     2      1      1  289.816      4  3.514
#> 2     BFA 2018 10102    101      2     2      1      1  297.014      6  4.852
#> 3     BFA 2018 10103    101      3     2      1      1  269.141      5  3.866
#> 4     BFA 2018 10104    101      4     2      1      1  285.291      6  4.653
#> 5     BFA 2018 10105    101      5     2      1      1  281.177      5  4.352
#> 6     BFA 2018 10106    101      6     2      1      1  295.838      4  3.382
#>   eqadu2 hgender hage heduc hdiploma      dali      dnal      dtot     pcexp
#> 1  2.865       1   69     1        1  615289.2  227151.7  842440.9  206409.4
#> 2  4.315       1   36     1        0 1349749.7 1323255.4 2673005.1  436615.0
#> 3  3.307       1   66     4        0 5330771.5 2436192.6 7766964.1 1522409.1
#> 4  4.438       1   30     4        0 2021373.1 1127583.5 3148956.7  514358.0
#> 5  3.351       1   71     6        0  591314.7  616123.4 1207438.1  236670.9
#> 6  2.830       1   59     3        0  450794.3  225147.0  675941.4  165614.8
#>       zref def_spa def_temp
#> 1 194628.8  1.0463   0.9752
#> 2 194628.8  1.0463   0.9752
#> 3 194628.8  1.0463   0.9752
#> 4 194628.8  1.0463   0.9752
#> 5 194628.8  1.0463   0.9752
#> 6 194628.8  1.0463   0.9752
```
