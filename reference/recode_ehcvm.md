# Recode EHCVM household-head variables with explicit lookup tables

Replaces the positional `levels<-` recodes of the legacy script by
lookups in
[`ehcvm_codebook()`](https://brassbe1982.github.io/RegionSPC/reference/ehcvm_codebook.md).
For each variable two columns are added: `<var>_lab` (the dictionary
label) and `<var>_grp` (the grouped label of the companion article: e.g.
`hdiploma` CEPE = elementary, BEPC/CAP/BT = middle school, BAC = high
school, DEUG and above = university). Missing `hbranch`, `hsectins` and
`hcsp` (heads who do not work) become `"NotActiv"`, as do the strings
`"NotActiv"` already present in the legacy data. Codes that are not in
the dictionary become `other` (or `NA`), with a warning that gives their
counts; they are never folded silently into another category.

## Usage

``` r
recode_ehcvm(
  data,
  vars = NULL,
  other = "Other",
  legacy_names = FALSE,
  warn = TRUE
)
```

## Arguments

- data:

  A data frame or
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object with raw EHCVM codes.

- vars:

  Variables to recode; default all those of
  [`ehcvm_codebook()`](https://brassbe1982.github.io/RegionSPC/reference/ehcvm_codebook.md)
  present in `data`.

- other:

  Label given to out-of-dictionary codes (`NA` to set them missing).

- legacy_names:

  If `TRUE`, the grouped labels are also written into the variable names
  of the legacy script (`hdiploma2`, `hsectinsEmp`, `hcsp2`,
  `hSectEconAct`, ...) as factors, so that legacy model formulas can be
  refitted with corrected recodes. Existing columns of these names are
  overwritten.

- warn:

  Emit a warning about out-of-dictionary codes.

## Value

`data` with the added columns. The attribute `out_of_dictionary` is a
data frame (`variable`, `code`, `n`) of the codes not found in the
dictionary.

## See also

[`recode_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/recode_legacy.md),
[`recode_audit()`](https://brassbe1982.github.io/RegionSPC/reference/recode_audit.md)

## Examples

``` r
d <- data.frame(hdiploma = c(0, 1, 5, 7), hbranch = c(1, NA, 6, 930))
r <- recode_ehcvm(d)
#> Warning: 1 value(s) with out-of-dictionary codes set to 'Other': hbranch=930 (n=1)
r
#>   hdiploma hbranch hdiploma_lab           hdiploma_grp hbranch_lab hbranch_grp
#> 1        0       1        Aucun                   None Agriculture     Primary
#> 2        1      NA         CEPE AtMostElemt Sch. Cert.    NotActiv    NotActiv
#> 3        5       6          BAC  AtMostHigh Sch. Cert.    Commerce    Commerce
#> 4        7     930      Licence AtLeastU Diploma Cert.       Other       Other
attr(r, "out_of_dictionary")
#>   variable code n
#> 1  hbranch  930 1
```
