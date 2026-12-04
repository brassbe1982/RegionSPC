#' Household welfare measures
#'
#' Adds a welfare column to a profile. The default is the measure of the
#' companion article, kept as the default of the corrected mode: nominal
#' annual consumption per capita, `total / hhsize` (the legacy
#' `CapSpendg`). Because the official lines `zref` were built for the real
#' aggregate `pcexp`, headcounts on the nominal measure are not the official
#' poverty rates (on the WAEMU data they are a few points higher).
#' Alternatives:
#'
#' * `component`: total, food or non-food consumption;
#' * `scale = "adult_equivalent"`: divide by `eqadu1` (FAO scale) or
#'   `eqadu2` instead of household size, when present;
#' * `deflate`: divide by the EHCVM spatial (`def_spa`) and/or temporal
#'   (`def_temp`) deflators, when present;
#' * `concept = "pcexp"`: the World Bank's official EHCVM welfare
#'   aggregate, real consumption per capita `pcexp` (already deflated
#'   spatially and temporally), optionally per adult equivalent. The
#'   official poverty lines `zref` are defined for this aggregate, so with
#'   person weights (the [spc_indices()] default) it reproduces the official
#'   national headcount rates of the EHCVM. Use it as the official-measure
#'   robustness check of results obtained with the default nominal measure;
#' * `price_table`: a table of cross-country (e.g. purchasing power) price
#'   indices by country and year. Welfare and poverty line are both divided by
#'   the index, and the adjusted line is stored in `<name>_line`, which
#'   [spc_indices()] uses automatically.
#'
#' @param profile An [as_profile()] object.
#' @param concept `"nominal"` (default) or `"pcexp"`.
#' @param component `"total"` (default), `"food"` or `"nonfood"`.
#' @param scale `"per_capita"` (default) or `"adult_equivalent"`.
#' @param deflate `"none"` (default), `"spatial"`, `"temporal"` or `"both"`.
#' @param eqadu Adult-equivalent column, `"eqadu1"` or `"eqadu2"`.
#' @param price_table Optional data frame with columns `country`, `year` and
#'   `deflator`; `TRUE` uses the `deflators` of `spec`.
#' @param spec A [bloc_spec()], used when `price_table = TRUE`.
#' @param name Name of the new column.
#' @return `profile` with the new column `name` (and `<name>_line` when a
#'   price table is used). The attribute `welfare` describes the measure.
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' p <- welfare_measure(p)                       # nominal per capita
#' p <- welfare_measure(p, component = "food", name = "food_pc")
#' p <- welfare_measure(p, scale = "adult_equivalent", name = "total_ae")
#' p <- welfare_measure(p, deflate = "both", name = "total_defl")
#' p <- welfare_measure(p, concept = "pcexp", name = "real_pc")
#' # official-measure robustness check: indices on the official aggregate
#' spc_indices(p, by = "country", welfare = "real_pc", indices = "fgt0")
#' pt <- data.frame(country = c("BFA", "CIV", "TGO"), year = 2021,
#'                  deflator = c(1, 1.12, 1.05))
#' pt <- rbind(pt, transform(pt, year = 2018, deflator = 1))
#' p <- welfare_measure(p, price_table = pt, name = "total_ppp")
#' summary(p[, c("welfare", "food_pc", "total_ae", "real_pc", "total_ppp")])
welfare_measure <- function(profile, concept = c("nominal", "pcexp"),
                            component = c("total", "food", "nonfood"),
                            scale = c("per_capita", "adult_equivalent"),
                            deflate = c("none", "spatial", "temporal", "both"),
                            eqadu = c("eqadu1", "eqadu2"),
                            price_table = NULL, spec = NULL,
                            name = "welfare") {
  stopifnot(is.data.frame(profile))
  concept <- match.arg(concept)
  component <- match.arg(component)
  scale <- match.arg(scale)
  deflate <- match.arg(deflate)
  eqadu <- match.arg(eqadu)
  has <- function(v) v %in% names(profile) && !all(is.na(profile[[v]]))
  den <- profile$hhsize
  if (scale == "adult_equivalent") {
    if (!has(eqadu)) stop("Column '", eqadu, "' is not available.",
                          call. = FALSE)
    den <- profile[[eqadu]]
  }
  if (concept == "pcexp") {
    if (!has("pcexp")) stop("Column 'pcexp' is not available.", call. = FALSE)
    if (component != "total")
      stop("'pcexp' is total consumption; use concept = 'nominal' for ",
           "food or non-food.", call. = FALSE)
    y <- profile$pcexp * profile$hhsize / den
  } else {
    y <- profile[[component]] / den
    if (deflate %in% c("spatial", "both")) {
      if (has("def_spa")) y <- y / profile$def_spa
      else warning("No 'def_spa' column: spatial deflation skipped.",
                   call. = FALSE)
    }
    if (deflate %in% c("temporal", "both")) {
      if (has("def_temp")) y <- y / profile$def_temp
      else warning("No 'def_temp' column: temporal deflation skipped.",
                   call. = FALSE)
    }
  }
  if (isTRUE(price_table)) {
    if (is.null(spec) || is.null(spec$deflators))
      stop("'spec' with deflators is needed when price_table = TRUE.",
           call. = FALSE)
    price_table <- spec$deflators
  }
  if (!is.null(price_table)) {
    pt <- as.data.frame(price_table)
    .check_cols(pt, c("country", "year", "deflator"), "price_table")
    i <- match(paste(profile$country, profile$year),
               paste(toupper(pt$country), as.integer(pt$year)))
    if (anyNA(i)) stop("price_table lacks some (country, year) pairs.",
                       call. = FALSE)
    y <- y / pt$deflator[i]
    profile[[paste0(name, "_line")]] <- profile$poverty_line / pt$deflator[i]
  }
  profile[[name]] <- y
  attr(profile, "welfare") <- c(attr(profile, "welfare"), stats::setNames(
    list(list(concept = concept, component = component, scale = scale,
              deflate = deflate, price_adjusted = !is.null(price_table))),
    name))
  profile
}
