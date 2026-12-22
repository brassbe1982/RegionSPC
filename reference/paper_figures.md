# Regenerate the Phase I figures of the article (Figures 5 to 20)

Draws the regional and national geo-spatial control charts of the
companion article (levels in 2018 and 2021 and growth rates of the
Atkinson, Gini, Watts, Sen and Foster indices) with
[`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md),
with S2/S3 flags outlined, and writes them as PNG files. Legacy tables
use the published index columns (`foster0`, `foster1`); corrected tables
use `fgt0` (headcount) for Figures 13/18 and `fgt1` (poverty gap) for
Figures 14/19, since the published "Foster alpha = 1" column was the
headcount (audit finding A2).

## Usage

``` r
paper_figures(
  indices_legacy = NULL,
  indices_corrected = NULL,
  out_dir,
  width = 9,
  height = 5,
  dpi = 150,
  figures = 5:20
)
```

## Arguments

- indices_legacy, indices_corrected:

  `NULL` or a list with elements `region` and `country`, each an
  `spc_index_table` from
  [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  (`legacy = TRUE` for the first). An element may be missing; its
  figures are skipped.

- out_dir:

  Output directory; the figures go to the sub-directories
  `phase1_legacy` and `phase1_corrected`.

- width, height, dpi:

  Size (inches) and resolution of the PNG files.

- figures:

  Figure numbers to draw (default `5:20`).

## Value

Invisibly, a data frame with `mode`, `figure`, `file` and `caption` of
the written files.

## See also

[`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md)

## Examples

``` r
# \donttest{
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
ix <- c("atkinson", "gini", "watts", "sen", "fgt0", "fgt1")
cor <- list(region = spc_indices(p, indices = ix),
            country = spc_indices(p, by = "country", indices = ix))
out <- paper_figures(indices_corrected = cor, out_dir = tempdir(),
                     figures = c(5, 15))
out
#>        mode figure
#> 1 corrected      5
#> 2 corrected     15
#>                                                                           file
#> 1            /tmp/RtmpL4DuZW/phase1_corrected/fig05_region_atkinson_levels.png
#> 2 /tmp/RtmpL4DuZW/phase1_corrected/fig15_region_watts-sen-fgt0-fgt1_change.png
#>                                           caption
#> 1                   Regional inequality, Atkinson
#> 2 Regional poverty growth (%), Watts, Sen, Foster
# }
```
