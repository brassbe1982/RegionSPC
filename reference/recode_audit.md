# Audit of legacy versus corrected recodes

Cross-tabulates every raw code of the selected variables against the
label given by the legacy script
([`recode_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/recode_legacy.md))
and the corrected, dictionary-driven label
([`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md)):
audit finding A7.

## Usage

``` r
recode_audit(data, vars = NULL)
```

## Arguments

- data:

  A data frame with raw EHCVM codes.

- vars:

  Raw variables to audit; default `hdiploma`, `hsectins`, `hcsp`,
  `hbranch`, `heduc`, `hmstat`, `hreligion`, `hnation`, `hactiv7j` and
  `hactiv12m` (those present in `data`).

## Value

A data frame with one row per (variable, raw code): `variable`,
`legacy_variable`, `code`, `n`, `dictionary_label`, `legacy_label`,
`corrected_label` and `changed` (legacy and corrected labels differ).

## Examples

``` r
d <- data.frame(hdiploma = c(0, 1, 1, 5, 7), hsectins = c(1, 3, 3, NA, 6))
recode_audit(d)
#>   variable legacy_variable code n                   dictionary_label
#> 1 hdiploma       hdiploma2    0 1                              Aucun
#> 2 hdiploma       hdiploma2    1 2                               CEPE
#> 3 hdiploma       hdiploma2    5 1                                BAC
#> 4 hdiploma       hdiploma2    7 1                            Licence
#> 5 hsectins     hsectinsEmp    1 1         Etat/Collectivités locales
#> 6 hsectins     hsectinsEmp    3 2                  Entreprise Privée
#> 7 hsectins     hsectinsEmp    6 1 Organisme international /Ambassade
#> 8 hsectins     hsectinsEmp <NA> 1                           NotActiv
#>             legacy_label        corrected_label changed
#> 1                   None                   None   FALSE
#> 2  AtMostHigh Sch. Cert. AtMostElemt Sch. Cert.    TRUE
#> 3 AtMostElemt Sch. Cert.  AtMostHigh Sch. Cert.    TRUE
#> 4 AtLeastU Diploma Cert. AtLeastU Diploma Cert.   FALSE
#> 5            Others Ent.        PublicSect Ent.    TRUE
#> 6        PublicSect Ent.       PrivateSect Ent.    TRUE
#> 7               NotActiv            Others Ent.    TRUE
#> 8            Others Ent.               NotActiv    TRUE
```
