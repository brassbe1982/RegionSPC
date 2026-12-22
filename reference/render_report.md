# Render a monitoring report

Renders one of the Quarto report templates shipped in
`system.file("quarto", package = "RegionSPC")` from a results bundle
([`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)),
in English or French, to html, pdf or docx:

## Usage

``` r
render_report(
  bundle,
  type = c("bloc", "national", "regional_brief", "errata", "technical"),
  lang = c("en", "fr"),
  format = c("html", "pdf", "docx"),
  output_dir = ".",
  params = list(),
  legacy_bundle = NULL,
  output_file = NULL,
  leaflet = FALSE,
  quiet = TRUE
)
```

## Arguments

- bundle:

  An
  [`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)
  or the path of one saved with
  [`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md).
  For `type = "errata"`, the corrected bundle.

- type:

  Report type (see Description).

- lang:

  `"en"` or `"fr"`.

- format:

  `"html"`, `"pdf"` or `"docx"`.

- output_dir:

  Folder of the rendered file (created if needed).

- params:

  List of template parameters: `country` (ISO3 code or name, for
  `"national"`; optional for `"regional_brief"`) and `region` (for
  `"regional_brief"`).

- legacy_bundle:

  For `type = "errata"`: the legacy bundle (object or path).

- output_file:

  File name of the output; default
  `<type>[_<country or region>]_<lang>.<ext>`.

- leaflet:

  Add an interactive leaflet map to html reports.

- quiet:

  Suppress the Quarto log.

## Value

The path of the rendered file, invisibly, with attribute `seconds`
(rendering time).

## Details

- `"bloc"`: the regional executive report (maps, control charts, the
  register of flagged regions, cross-national tests, the Phase I / Phase
  II link of Table 8 and the policy map of Table 10);

- `"national"`: one country (`params$country`): its regions, its
  national indices against the bloc, its charts and the instruments that
  the policy map associates with its flagged regions;

- `"regional_brief"`: a two-page brief for one region (`params$region`,
  with `params$country` when the name is not unique): its indices, its
  signals, its Phase II effects and the instruments associated with its
  signals;

- `"errata"`: legacy against corrected results, from
  [`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
  (give the legacy bundle in `legacy_bundle`);

- `"technical"`: the methods appendix (index definitions, design-based
  standard errors, signal rules, the Monte Carlo summary of
  `inst/montecarlo/results`, the Phase II model and the limitations).

The template folder is copied to a temporary directory, the bundle is
saved there as an rds file whose path is passed to the template as a
parameter, and
[`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html)
is called; the output is then copied to `output_dir`. Figures are static
ggplot2 images in every format; with `leaflet = TRUE`, html reports add
an interactive leaflet map (bundles whose geometry has a geographic
CRS).

**Finding Quarto.** The quarto R package looks for the Quarto
command-line tool in the environment variable `QUARTO_PATH`, then on the
`PATH`. When neither is set, `render_report()` also tries the copy of
Quarto bundled with RStudio (e.g.
`C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe` on
Windows) and sets `QUARTO_PATH` for the call. pdf output needs a LaTeX
installation (TinyTeX or MiKTeX).

**Development copies.** When RegionSPC is loaded with
[`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
/ `devtools::load_all()`, the environment variable `REGIONSPC_SRC` is
set to the source folder for the call, and the template loads the same
source; otherwise it calls
[`library(RegionSPC)`](https://github.com/brassbe1982/RegionSPC).

## See also

[`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md),
[`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)

## Examples

``` r
if (FALSE) { # \dontrun{
b <- run_monitoring(bloc_waemu(), profile, mplpms_fit = "extract.rds")
render_report(b, "bloc", lang = "fr", format = "docx",
              output_dir = "reports")
render_report(b, "regional_brief", lang = "fr", output_dir = "reports",
              params = list(country = "BFA", region = "Sahel"))
} # }
```
