# EHCVM code book

The explicit code-to-label tables used by
[`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md):
one row per (variable, code) with the label of the EHCVM data dictionary
and the grouped label used in the companion article. The grouping is
assigned code by code, so it does not depend on which codes occur in the
data (unlike the positional `levels<-` recodes of the legacy script;
audit finding A7).

## Usage

``` r
ehcvm_codebook()
```

## Value

A data frame with columns `variable`, `code`, `label` and `group`.

## Examples

``` r
cb <- ehcvm_codebook()
cb[cb$variable == "hdiploma", ]
#>    variable code           label                  group
#> 45 hdiploma    0           Aucun                   None
#> 46 hdiploma    1            CEPE AtMostElemt Sch. Cert.
#> 47 hdiploma    2            BEPC   AtMostMid Sch. Cert.
#> 48 hdiploma    3             CAP   AtMostMid Sch. Cert.
#> 49 hdiploma    4              BT   AtMostMid Sch. Cert.
#> 50 hdiploma    5             BAC  AtMostHigh Sch. Cert.
#> 51 hdiploma    6  DEUG, DUT, BTS AtLeastU Diploma Cert.
#> 52 hdiploma    7         Licence AtLeastU Diploma Cert.
#> 53 hdiploma    8        Maitrise AtLeastU Diploma Cert.
#> 54 hdiploma    9 Master/DEA/DESS AtLeastU Diploma Cert.
#> 55 hdiploma   10    Doctorat/Phd AtLeastU Diploma Cert.
```
