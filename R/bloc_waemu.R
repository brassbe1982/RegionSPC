#' The WAEMU bloc specification
#'
#' Built-in [bloc_spec()] for the eight member countries of the West African
#' Economic and Monetary Union, as used in the companion article. Côte
#' d'Ivoire is monitored at the second administrative level (33 regions) and
#' the other seven countries at the first level, giving 103 monitoring regions indexed 1 to 103
#' (`region_id`, the legacy `region_2`). The region crosswalk contains the
#' merges of the legacy script: Ménaka (Mali code 11) into Gao, Taoudénit
#' (Mali code 10) into Timbuktu, and Lomé commune (Togo code 6) into
#' Maritime. The poverty lines are the EHCVM `zref` values of each country
#' and survey year. The `legacy` element records the Burkina Faso lines that
#' the published analysis applied to every country (194,628.8 in 2018 and
#' 247,806 in 2021; audit finding A1).
#'
#' @return A `bloc_spec` object.
#' @seealso [waemu_crosswalk], [waemu_poverty_lines], [waemu_regions]
#' @export
#' @examples
#' spec <- bloc_waemu()
#' spec
#' head(spec$regions)
#' spec$poverty_lines
bloc_waemu <- function() {
  cw <- RegionSPC::waemu_crosswalk
  countries <- data.frame(
    country = c("BEN", "BFA", "CIV", "GNB", "MLI", "NER", "SEN", "TGO"),
    name = c("Benin", "Burkina Faso", "C\u00f4te d'Ivoire", "Guinea-Bissau",
             "Mali", "Niger", "Senegal", "Togo"),
    admin_level = c(1L, 1L, 2L, 1L, 1L, 1L, 1L, 1L),
    stringsAsFactors = FALSE)
  bloc_spec(
    name = "WAEMU", countries = countries, regions = cw,
    poverty_lines = RegionSPC::waemu_poverty_lines, currency = "XOF",
    legacy = list(
      poverty_lines = data.frame(year = c(2018L, 2021L),
                                 poverty_line = c(194628.8, 247806)),
      unit = "household", weights = "none", welfare = "dtot/hhsize",
      growth = "midpoint",
      note = paste("Published Phase I indices: unweighted, per household,",
                   "Burkina Faso poverty lines for all countries.")),
    notes = c("Survey: EHCVM 2018/19 and 2021/22 (World Bank Microdata Library).",
              paste("Region names follow the legacy analysis (GADM 3.6",
                    "naming); CIV at level 2, others at level 1."),
              paste("Geometry: waemu_regions, from geoBoundaries and Natural",
                    "Earth (see inst/COPYRIGHTS).")))
}

#' WAEMU region crosswalk
#'
#' Maps the region codes of the EHCVM welfare files of the eight WAEMU
#' countries to the 103 monitoring regions of the companion article.
#'
#' @format A data frame with 106 rows and 6 columns:
#' \describe{
#'   \item{country}{ISO3 country code.}
#'   \item{code}{EHCVM `region` code.}
#'   \item{region}{Monitoring region name: the legacy `NAME_2` (GADM 3.6
#'     spelling of the level-2 name for Côte d'Ivoire, level-1 name
#'     elsewhere). Only names are used; no GADM geometry is distributed.}
#'   \item{admin1}{First-level administrative region (legacy GADM 3.6
#'     spelling).}
#'   \item{region_id}{Legacy region index 1 to 103 (`region_2`).}
#'   \item{note}{Description of merges.}
#' }
#' @source Derived from the legacy analysis data (no household records).
#' @examples
#' head(waemu_crosswalk)
#' waemu_crosswalk[waemu_crosswalk$note != "", ]
"waemu_crosswalk"

#' WAEMU poverty lines
#'
#' National poverty lines (`zref`, CFA francs per person per year) of the
#' EHCVM welfare files, one per country and survey year.
#'
#' @format A data frame with 16 rows and columns `country`, `year` and
#'   `poverty_line`.
#' @source EHCVM 2018/19 and 2021/22 welfare files.
#' @examples
#' waemu_poverty_lines
"waemu_poverty_lines"

#' WAEMU monitoring regions
#'
#' Simplified polygons of the 103 WAEMU monitoring regions, built from openly
#' licensed boundaries by `data-raw/waemu_regions_open.R`:
#'
#' * geoBoundaries gbOpen (Runfola et al. 2020) first-level units of Benin
#'   (public domain), Burkina Faso and Mali (CC BY 4.0), Guinea-Bissau and
#'   Togo (ODbL 1.0, OpenStreetMap contributors) and Senegal (CC BY 3.0 IGO),
#'   and second-level units of Côte d'Ivoire (CC BY 4.0);
#' * Natural Earth 1:10m admin-1 units of Niger (public domain), because the
#'   geoBoundaries Niger layer merges Tahoua with Agadez and Zinder with
#'   Diffa.
#'
#' Each source feature is matched to a monitoring region through an explicit
#' name crosswalk (for example `Atlanique` to Atlantique, `Koulikouro` to
#' Koulikoro, `Tombouctou` to Timbuktu, `Me` to La Mé, `Maritime Region`
#' to Maritime). The Mali layer has the eight regions and Bamako that predate
#' Ménaka and Taoudénit, and the Togo layer includes Lomé in Maritime, so
#' the merges of the survey (Ménaka into Gao, Taoudénit into Timbuktu,
#' Lomé commune into Maritime) hold by construction. Because neighbouring
#' countries come from different sources, gaps and overlaps along their
#' common borders were removed (closing of the outline, then mapshaper's
#' `-clean`), and the layer was simplified with
#' `rmapshaper::ms_simplify(keep = 0.25, keep_shapes = TRUE)`, which keeps
#' shared borders. Queen contiguity gives 234 links; every region has a
#' neighbour, and the 11 national borders shared by member countries are
#' all crossed.
#'
#' Attribution and licence terms of each source are in
#' `system.file("COPYRIGHTS", package = "RegionSPC")`. The Guinea-Bissau
#' and Togo polygons are derived from OpenStreetMap data, (c) OpenStreetMap
#' contributors, available under the Open Database License (ODbL 1.0); a
#' database adapted from them must be shared under the ODbL.
#'
#' The geometry of the published analysis (GADM 3.6) is not distributed,
#' because the GADM licence forbids redistribution; it can be rebuilt from
#' the user's copy of the legacy data with
#' `bloc_geometry(polys = WAEMU.polys, source = "legacy_polys")`.
#'
#' @format An `sf` data frame with 103 rows and columns `region_id`,
#'   `region`, `admin1`, `country`, `country_name` and `geometry`
#'   (multipolygons, WGS 84). The names are those of [waemu_crosswalk].
#' @source geoBoundaries (<https://www.geoboundaries.org>), simplified gbOpen
#'   layers BEN-ADM1-11314189, BFA-ADM1-92566538, CIV-ADM2-98640826,
#'   GNB-ADM1-76643164, MLI-ADM1-92416918, SEN-ADM1-71046170 and
#'   TGO-ADM1-44829518; Natural Earth 1:10m Admin 1 - States, Provinces
#'   (<https://www.naturalearthdata.com>).
#' @references Runfola, D. et al. (2020). geoBoundaries: A global database
#'   of political administrative boundaries. *PLOS ONE* 15(4): e0231866.
#'   \doi{10.1371/journal.pone.0231866}
#' @seealso [bloc_geometry()]
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   print(waemu_regions[1:3, ])
#' }
"waemu_regions"

#' Synthetic WAEMU households
#'
#' Simulated household welfare records with the column layout of the EHCVM
#' welfare files and the regions and poverty lines of Burkina Faso, Côte
#' d'Ivoire and Togo, for 2018 and 2021. They are not survey data; they
#' serve the examples and tests.
#'
#' @format A data frame with 2,448 rows and 23 columns (`country`, `year`,
#'   `hhid`, `grappe`, `menage`, `vague`, `region`, `milieu`, `hhweight`,
#'   `hhsize`, `eqadu1`, `eqadu2`, `hgender`, `hage`, `heduc`, `hdiploma`,
#'   `dali`, `dnal`, `dtot`, `pcexp`, `zref`, `def_spa`, `def_temp`).
#' @source Simulated by `data-raw/make_data.R`.
#' @examples
#' head(waemu_synthetic)
"waemu_synthetic"
