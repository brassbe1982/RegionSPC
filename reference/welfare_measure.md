# Household welfare measures

Adds a welfare column to a profile. The default is the measure of the
companion article, kept as the default of the corrected mode: nominal
annual consumption per capita, `total / hhsize` (the legacy
`CapSpendg`). Because the official lines `zref` were built for the real
aggregate `pcexp`, headcounts on the nominal measure are not the
official poverty rates (on the WAEMU data they are a few points higher).
Alternatives:

## Usage

``` r
welfare_measure(
  profile,
  concept = c("nominal", "pcexp"),
  component = c("total", "food", "nonfood"),
  scale = c("per_capita", "adult_equivalent"),
  deflate = c("none", "spatial", "temporal", "both"),
  eqadu = c("eqadu1", "eqadu2"),
  price_table = NULL,
  spec = NULL,
  name = "welfare"
)
```

## Arguments

- profile:

  An
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  object.

- concept:

  `"nominal"` (default) or `"pcexp"`.

- component:

  `"total"` (default), `"food"` or `"nonfood"`.

- scale:

  `"per_capita"` (default) or `"adult_equivalent"`.

- deflate:

  `"none"` (default), `"spatial"`, `"temporal"` or `"both"`.

- eqadu:

  Adult-equivalent column, `"eqadu1"` or `"eqadu2"`.

- price_table:

  Optional data frame with columns `country`, `year` and `deflator`;
  `TRUE` uses the `deflators` of `spec`.

- spec:

  A
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md),
  used when `price_table = TRUE`.

- name:

  Name of the new column.

## Value

`profile` with the new column `name` (and `<name>_line` when a price
table is used). The attribute `welfare` describes the measure.

## Details

- `component`: total, food or non-food consumption;

- `scale = "adult_equivalent"`: divide by `eqadu1` (FAO scale) or
  `eqadu2` instead of household size, when present;

- `deflate`: divide by the EHCVM spatial (`def_spa`) and/or temporal
  (`def_temp`) deflators, when present;

- `concept = "pcexp"`: the World Bank's official EHCVM welfare
  aggregate, real consumption per capita `pcexp` (already deflated
  spatially and temporally), optionally per adult equivalent. The
  official poverty lines `zref` are defined for this aggregate, so with
  person weights (the
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  default) it reproduces the official national headcount rates of the
  EHCVM. Use it as the official-measure robustness check of results
  obtained with the default nominal measure;

- `price_table`: a table of cross-country (e.g. purchasing power) price
  indices by country and year. Welfare and poverty line are both divided
  by the index, and the adjusted line is stored in `<name>_line`, which
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  uses automatically.

## Examples

``` r
p <- as_profile(waemu_synthetic)
p <- welfare_measure(p)                       # nominal per capita
p <- welfare_measure(p, component = "food", name = "food_pc")
p <- welfare_measure(p, scale = "adult_equivalent", name = "total_ae")
p <- welfare_measure(p, deflate = "both", name = "total_defl")
p <- welfare_measure(p, concept = "pcexp", name = "real_pc")
# official-measure robustness check: indices on the official aggregate
spc_indices(p, by = "country", welfare = "real_pc", indices = "fgt0")
#> <spc_index_table> 1 index x 3 groups x 2 years
#>   by: country; unit: person; welfare: real_pc
#>   growth: simple (2018 -> 2021); se: linearization
#>  country fgt0_2018 fgt0_2021 fgt0_change fgt0_se_2018 fgt0_se_2021 n_2018
#>      BFA    0.1784    0.1455     -18.400      0.04611      0.03027    312
#>      CIV    0.2332    0.2239      -3.996      0.02350      0.02205    792
#>      TGO    0.1642    0.2470      50.430      0.03542      0.07019    120
#>  n_2021
#>     312
#>     792
#>     120
pt <- data.frame(country = c("BFA", "CIV", "TGO"), year = 2021,
                 deflator = c(1, 1.12, 1.05))
pt <- rbind(pt, transform(pt, year = 2018, deflator = 1))
p <- welfare_measure(p, price_table = pt, name = "total_ppp")
summary(p[, c("welfare", "food_pc", "total_ae", "real_pc", "total_ppp")])
#>     welfare           food_pc           total_ae          real_pc       
#>  Min.   :  32976   Min.   :  20103   Min.   :  38750   Min.   :  34220  
#>  1st Qu.: 334870   1st Qu.: 189613   1st Qu.: 414509   1st Qu.: 333731  
#>  Median : 530811   Median : 291527   Median : 673234   Median : 534541  
#>  Mean   : 659828   Mean   : 378910   Mean   : 830269   Mean   : 660390  
#>  3rd Qu.: 829947   3rd Qu.: 476358   3rd Qu.:1053657   3rd Qu.: 819042  
#>  Max.   :5607392   Max.   :3189649   Max.   :7953748   Max.   :5666652  
#>    total_ppp      
#>  Min.   :  32976  
#>  1st Qu.: 321031  
#>  Median : 512999  
#>  Mean   : 632591  
#>  3rd Qu.: 783347  
#>  Max.   :5607392  
```
