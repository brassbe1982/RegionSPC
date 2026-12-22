# Reproduce the legacy recodes exactly

Rebuilds the recoded factors of the legacy script (`hdiploma2`,
`hsectinsEmp`, `hcsp2`, `hSectEconAct`, `hmstat2`, `hmstat4`, `heduc2`,
`hreligion2`, `hnation2`, `hOccupStat7D5/4/3`, `hOccupStat12M`,
`Residency`, `hgender2`, `LiteracyStat`, `hhandig2`), including their
errors (audit finding A7), so that the published models can be refitted.
The legacy script assigned labels by position in the sorted set of codes
of the full WAEMU data; here that position-to-label map is stored as an
explicit code-to-label table, so the same (erroneous) label is given to
a code whatever subset of the data is recoded. The legacy missing-value
fills are applied (`hmstat` to 2, `heduc` to 1, `hbranch`, `hsectins`
and `hcsp` to `"NotActiv"`).

## Usage

``` r
recode_legacy(data, factors = FALSE)
```

## Arguments

- data:

  A data frame with raw EHCVM codes.

- factors:

  Return factors with the legacy reference levels (`TRUE`) or character
  vectors.

## Value

`data` with the legacy columns added (overwriting existing ones). Codes
outside the legacy level sets (on which the legacy code would have
failed) are `NA`, with a warning.

## See also

[`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md),
[`recode_audit()`](https://brassbe1982.github.io/RegionSPC/reference/recode_audit.md)

## Examples

``` r
d <- data.frame(hdiploma = c(0, 1, 5), hsectins = c(1, 3, NA))
recode_legacy(d)[, c("hdiploma", "hdiploma2", "hsectins", "hsectinsEmp")]
#>   hdiploma              hdiploma2 hsectins     hsectinsEmp
#> 1        0                   None        1     Others Ent.
#> 2        1  AtMostHigh Sch. Cert.        3 PublicSect Ent.
#> 3        5 AtMostElemt Sch. Cert.       NA     Others Ent.
```
