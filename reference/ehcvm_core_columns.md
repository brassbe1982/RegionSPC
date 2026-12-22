# Columns of the harmonised EHCVM welfare schema

The core columns that
[`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)
guarantees in its output (in this order); missing ones are added as
`NA`.

## Usage

``` r
ehcvm_core_columns()
```

## Value

A character vector.

## Examples

``` r
ehcvm_core_columns()
#>  [1] "country"   "year"      "hhid"      "grappe"    "menage"    "vague"    
#>  [7] "zae"       "region"    "milieu"    "hhweight"  "hhsize"    "eqadu1"   
#> [13] "eqadu2"    "hgender"   "hage"      "hmstat"    "hreligion" "hnation"  
#> [19] "halfab"    "heduc"     "hdiploma"  "hhandig"   "hactiv7j"  "hactiv12m"
#> [25] "hbranch"   "hsectins"  "hcsp"      "dali"      "dnal"      "dtot"     
#> [31] "pcexp"     "zref"      "def_spa"   "def_temp" 
```
