# Read an EHCVM household welfare file

Reads the household welfare file (`ehcvm_welfare_*`) of an EHCVM wave in
CSV, Stata (`.dta`) or SPSS (`.sav`) format and harmonises it across
waves:

- `halfa` (2021/22) is renamed `halfab` (2018/19 name);

- `hhweight2021` (2021/22) is renamed `hhweight`; the panel weight
  `hhweight_panel` is kept;

- country codes are upper-cased (`"bfa"` becomes `"BFA"`);

- `zae`, `eqadu1`, `eqadu2`, `def_spa` and `def_temp`, absent from some
  files, are added as `NA` when missing;

- columns that exist in only some waves (e.g. `hethnie`, `halfa2`,
  `dtet`, `zaemil`, `p0`, `p1`, `p2` in 2021/22) are kept after the core
  columns and listed in the `extra_columns` attribute;

- value labels of Stata and SPSS files are dropped (codes are kept; use
  [`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md)
  for labels).

## Usage

``` r
read_ehcvm_welfare(path, format = NULL, country = NULL, year = NULL)
```

## Arguments

- path:

  Path to the file.

- format:

  One of `"csv"`, `"dta"`, `"sav"`; by default taken from the file
  extension.

- country:

  Optional country code to use when the file has no `country` column.

- year:

  Optional survey year to use when the file has no `year` column.

## Value

A data frame with the columns of
[`ehcvm_core_columns()`](https://brassbe1982.github.io/RegionSPC/reference/ehcvm_core_columns.md)
followed by any extra columns, with attributes `source`, `renamed` and
`extra_columns`.

## See also

[`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)

## Examples

``` r
f <- file.path(tempdir(), "ehcvm_welfare_toy.csv")
toy <- head(waemu_synthetic, 20)
names(toy)[names(toy) == "hhweight"] <- "hhweight2021"
toy$country <- tolower(toy$country)
utils::write.csv(toy, f, row.names = FALSE)
w <- read_ehcvm_welfare(f)
attr(w, "renamed")
#> hhweight2021 
#>   "hhweight" 
head(w[, 1:8])
#>   country year  hhid grappe menage vague zae region
#> 1     BFA 2018 10101    101      1     2  NA      1
#> 2     BFA 2018 10102    101      2     2  NA      1
#> 3     BFA 2018 10103    101      3     2  NA      1
#> 4     BFA 2018 10104    101      4     2  NA      1
#> 5     BFA 2018 10105    101      5     2  NA      1
#> 6     BFA 2018 10106    101      6     2  NA      1
```
