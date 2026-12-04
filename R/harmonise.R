#' Household profile: the generic schema of RegionSPC
#'
#' `as_profile()` turns any household-level data frame into an
#' `spc_profile`, the schema used by every analysis function of the package
#' whatever the bloc. The arguments name the source columns; the profile
#' uses the standard names below.
#'
#' | Profile column | Meaning |
#' |---|---|
#' | `country` | country code (upper case) |
#' | `region` | monitoring region name |
#' | `region_id` | integer region index (optional) |
#' | `year` | survey year (the monitoring period) |
#' | `wave` | data-collection wave within the survey (optional) |
#' | `weight` | household sampling weight |
#' | `cluster` | primary sampling unit, made unique within country and year |
#' | `strata` | sampling stratum |
#' | `milieu` | urban (1) / rural (2) (optional) |
#' | `food`, `nonfood`, `total` | annual household consumption |
#' | `hhsize` | household size |
#' | `poverty_line` | poverty line per person and year |
#' | `pcexp`, `eqadu1`, `eqadu2`, `def_spa`, `def_temp` | optional |
#'
#' When `strata` is `NULL` the strata are built as country x year x region x
#' milieu (EHCVM has no stratum variable; the sample is stratified by region
#' and milieu within each country and survey). All other columns of `data`
#' are kept as covariates after the schema columns.
#'
#' @param data A data frame with one row per household.
#' @param country,region,year,weight,cluster,hhsize,poverty_line Names of the
#'   required source columns.
#' @param food,nonfood,total Names of the consumption columns. `total` may be
#'   `NULL`, in which case it is `food + nonfood`.
#' @param wave,strata,milieu,region_id Names of optional source columns
#'   (`NULL` if absent).
#' @param pcexp,eqadu1,eqadu2,def_spa,def_temp Names of optional columns; a
#'   name that is not in `data` is ignored.
#' @param nest_cluster If `TRUE` (default) cluster identifiers are prefixed
#'   by country and year so that they are unique across surveys.
#' @param keep Keep the other columns of `data` as covariates.
#' @param bloc Optional bloc name stored as an attribute.
#'
#' @return A data frame of class `c("spc_profile", "data.frame")`.
#' @seealso [harmonise_profiles()], [legacy_profile()], [welfare_measure()]
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' p
#' head(p[, 1:10])
as_profile <- function(data, country = "country", region = "region",
                       year = "year", weight = "hhweight", cluster = "grappe",
                       hhsize = "hhsize", poverty_line = "zref",
                       food = "dali", nonfood = "dnal", total = "dtot",
                       wave = "vague", strata = NULL, milieu = "milieu",
                       region_id = NULL, pcexp = "pcexp", eqadu1 = "eqadu1",
                       eqadu2 = "eqadu2", def_spa = "def_spa",
                       def_temp = "def_temp", nest_cluster = TRUE,
                       keep = TRUE, bloc = NA_character_) {
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  req <- c(country = country, region = region, year = year, weight = weight,
           cluster = cluster, hhsize = hhsize, poverty_line = poverty_line,
           food = food, nonfood = nonfood)
  miss <- req[!req %in% names(data)]
  if (length(miss))
    stop("Column(s) not found in 'data': ",
         paste0(names(miss), " = '", miss, "'", collapse = ", "),
         call. = FALSE)
  opt <- c(total = total, wave = wave, strata = strata, milieu = milieu,
           region_id = region_id, pcexp = pcexp, eqadu1 = eqadu1,
           eqadu2 = eqadu2, def_spa = def_spa, def_temp = def_temp)
  opt <- opt[!is.null(opt) & opt %in% names(data)]
  if (!is.null(strata) && !strata %in% names(data))
    stop("Strata column '", strata, "' not found.", call. = FALSE)

  p <- data.frame(country = toupper(as.character(data[[country]])),
                  region = as.character(data[[region]]),
                  stringsAsFactors = FALSE)
  p$region_id <- if ("region_id" %in% names(opt))
    as.integer(.as_num(data[[opt[["region_id"]]]])) else NA_integer_
  p$year <- as.integer(.as_num(data[[year]]))
  p$wave <- if ("wave" %in% names(opt)) .as_num(data[[opt[["wave"]]]]) else NA_real_
  p$weight <- .as_num(data[[weight]])
  cl <- as.character(data[[cluster]])
  p$cluster <- if (nest_cluster) paste(p$country, p$year, cl, sep = ":") else cl
  p$milieu <- if ("milieu" %in% names(opt)) .as_num(data[[opt[["milieu"]]]]) else NA_real_
  p$strata <- if ("strata" %in% names(opt)) as.character(data[[opt[["strata"]]]])
    else paste(p$country, p$year, p$region,
               ifelse(is.na(p$milieu), "0", p$milieu), sep = ":")
  p$food <- .as_num(data[[food]])
  p$nonfood <- .as_num(data[[nonfood]])
  p$total <- if ("total" %in% names(opt)) .as_num(data[[opt[["total"]]]])
    else p$food + p$nonfood
  p$hhsize <- .as_num(data[[hhsize]])
  p$poverty_line <- .as_num(data[[poverty_line]])
  for (nm in c("pcexp", "eqadu1", "eqadu2", "def_spa", "def_temp"))
    p[[nm]] <- if (nm %in% names(opt)) .as_num(data[[opt[[nm]]]]) else NA_real_
  if (keep) {
    used <- unique(c(req, opt))
    rest <- setdiff(names(data), c(used, names(p)))
    if (length(rest)) p <- cbind(p, data[, rest, drop = FALSE])
  }
  rownames(p) <- NULL
  .validate_profile(p)
  structure(p, class = c("spc_profile", "data.frame"), bloc = bloc)
}

.profile_cols <- c("country", "region", "region_id", "year", "wave",
                   "weight", "cluster", "milieu", "strata", "food",
                   "nonfood", "total", "hhsize", "poverty_line", "pcexp",
                   "eqadu1", "eqadu2", "def_spa", "def_temp")

.validate_profile <- function(p) {
  bad <- function(msg) stop("Invalid profile: ", msg, call. = FALSE)
  if (anyNA(p$country) || anyNA(p$region)) bad("missing country or region.")
  if (anyNA(p$year)) bad("missing year.")
  if (any(!is.finite(p$weight)) || any(p$weight < 0))
    bad("weights must be finite and non-negative.")
  if (any(!is.finite(p$hhsize)) || any(p$hhsize <= 0))
    bad("household size must be positive.")
  if (any(!is.finite(p$poverty_line)) || any(p$poverty_line <= 0))
    bad("poverty lines must be positive.")
  if (any(!is.finite(p$total))) bad("total consumption has missing values.")
  invisible(TRUE)
}

#' @export
print.spc_profile <- function(x, ...) {
  b <- attr(x, "bloc")
  .catw("<spc_profile> ",
        if (!is.null(b) && !is.na(b)) paste0("bloc ", b, ": "),
        .nn(nrow(x), "household"), ", ",
        .nn(length(unique(x$country)), "country", "countries"), ", ",
        .nn(length(unique(paste(x$country, x$region))), "region"), "\n")
  yt <- table(x$year)
  .catw("  years: ", paste0(names(yt), " (n=",
                            format(as.integer(yt), big.mark = ",",
                                   trim = TRUE), ")", collapse = ", "),
        "\n")
  .catw("  clusters: ", format(length(unique(x$cluster)), big.mark = ","),
        "  strata: ", format(length(unique(x$strata)), big.mark = ","), "\n")
  opt <- c("pcexp", "eqadu1", "eqadu2", "def_spa", "def_temp")
  have <- opt[vapply(opt, function(o) !all(is.na(x[[o]])), logical(1))]
  .catw("  optional columns present: ",
        if (length(have)) paste(have, collapse = ", ") else "none", "\n")
  cov <- setdiff(names(x), .profile_cols)
  if (length(cov))
    .catw("  covariates (", length(cov), "): ",
          paste(utils::head(cov, 12), collapse = ", "),
          if (length(cov) > 12) ", ...", "\n")
  invisible(x)
}

#' @export
`[.spc_profile` <- function(x, i, j, ..., drop = FALSE) {
  b <- attr(x, "bloc")
  out <- NextMethod()
  if (is.data.frame(out) && all(.profile_cols %in% names(out))) {
    class(out) <- c("spc_profile", "data.frame")
    attr(out, "bloc") <- b
  } else if (is.data.frame(out)) {
    class(out) <- "data.frame"
  }
  out
}

#' Harmonise EHCVM welfare files into one profile
#'
#' Stacks EHCVM welfare data frames (as returned by [read_ehcvm_welfare()]),
#' maps survey region codes to monitoring regions with the crosswalk of a
#' bloc specification (applying merges such as Ménaka into Gao), fills
#' missing poverty lines from the specification, and returns an
#' [as_profile()] object. Columns present in only some inputs are kept, with
#' `NA` elsewhere.
#'
#' @param ... Data frames from [read_ehcvm_welfare()], or a single list of
#'   them.
#' @param spec A [bloc_spec()]; default [bloc_waemu()].
#' @param use_spec_lines If `TRUE`, the poverty line of every household is
#'   taken from `spec` (by country and year) instead of the file's `zref`
#'   when the specification has one. When `FALSE` (default) a warning names
#'   the country-years whose file `zref` differs from the specification
#'   (e.g. Burkina Faso 2021: 247,806 in the `_2b_` file, 247,861.5 in the
#'   full welfare file).
#' @return An `spc_profile` with `region` holding the monitoring region name
#'   and `region_id` its index, plus the original region code in
#'   `region_code`. The strata are country x year x survey region code x
#'   milieu.
#' @export
#' @examples
#' a <- read_ehcvm_welfare_df(subset(waemu_synthetic, year == 2018))
#' b <- read_ehcvm_welfare_df(subset(waemu_synthetic, year == 2021))
#' p <- harmonise_profiles(a, b)
#' p
harmonise_profiles <- function(..., spec = bloc_waemu(),
                               use_spec_lines = FALSE) {
  dl <- list(...)
  if (length(dl) == 1 && is.list(dl[[1]]) && !is.data.frame(dl[[1]]))
    dl <- dl[[1]]
  dl <- lapply(dl, function(d) .harmonise_welfare(as.data.frame(d)))
  allc <- unique(unlist(lapply(dl, names)))
  dl <- lapply(dl, function(d) {
    for (cl in setdiff(allc, names(d))) d[[cl]] <- NA
    d[, allc, drop = FALSE]
  })
  d <- do.call(rbind, dl)
  cw <- spec$regions
  i <- match(paste(d$country, d$region), paste(cw$country, cw$code))
  if (anyNA(i)) {
    bad <- unique(paste(d$country, d$region)[is.na(i)])
    stop("Region code(s) not in the crosswalk of bloc '", spec$name, "': ",
         paste(utils::head(bad, 10), collapse = ", "), call. = FALSE)
  }
  d$region_code <- d$region
  d$region <- cw$region[i]
  d$region_id <- cw$region_id[i]
  zs <- poverty_line(spec, d$country, d$year)
  dz <- !is.na(zs) & !is.na(d$zref) & abs(d$zref / zs - 1) > 1e-4
  if (!use_spec_lines && any(dz)) {
    cy <- unique(paste(d$country, d$year)[dz])
    warning("The file poverty line (zref) differs from the line of bloc '",
            spec$name, "' for ", paste(cy, collapse = ", "),
            "; the file's zref is used (set use_spec_lines = TRUE to use ",
            "the specification).", call. = FALSE)
  }
  if (use_spec_lines) d$zref[!is.na(zs)] <- zs[!is.na(zs)]
  d$zref[is.na(d$zref)] <- zs[is.na(d$zref)]
  d$.strata <- .survey_strata(d$country, d$year, d$region_code, d$milieu)
  as_profile(d, region_id = "region_id", strata = ".strata", bloc = spec$name)
}

#' @describeIn harmonise_profiles Harmonise a data frame already in memory
#'   (same rules as [read_ehcvm_welfare()]).
#' @param data A data frame with EHCVM welfare columns.
#' @export
read_ehcvm_welfare_df <- function(data) {
  .harmonise_welfare(as.data.frame(data), source = "data frame")
}

#' Profile from the legacy WAEMU analysis data
#'
#' Converts the household table of the legacy analysis (`WAEMUDatPanl`,
#' without its geometry column) into an [as_profile()] object. The legacy
#' monitoring region (`NAME_2`) becomes `region`, `GID_0` becomes `country`
#' and `region_2` becomes `region_id`; every other column, including the raw
#' EHCVM codes and the legacy recodes, is kept as a covariate. The strata
#' are country x year x survey region code (`region`, kept as
#' `region_code`) x milieu, so that regions merged for monitoring (Ménaka
#' into Gao, Taoudénit into Timbuktu, Lomé commune into Maritime) keep their
#' own sampling strata.
#'
#' @param data The legacy household data frame (e.g. the derived file
#'   `waemu_households_legacy.rds`, or the `profile` element of
#'   [import_legacy_rdata()]).
#' @return An `spc_profile`.
#' @export
#' @examples
#' # a toy table with the legacy column names
#' toy <- data.frame(NAME_2 = "Centre", GID_0 = "BFA", region_2 = "65",
#'   year = 2018, hhweight = 100, grappe = 1:4, milieu = 1, vague = 1,
#'   dali = 5e5, dnal = 4e5, dtot = 9e5, hhsize = 3, zref = 194628.8,
#'   pcexp = 3e5)
#' legacy_profile(toy)
legacy_profile <- function(data) {
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  if ("geometry" %in% names(data)) data$geometry <- NULL
  if ("region" %in% names(data)) data$region_code <- data$region
  data[] <- lapply(data, function(x) if (is.factor(x)) as.character(x) else x)
  st <- NULL
  if (all(c("region_code", "milieu") %in% names(data))) {
    data$.strata <- .survey_strata(data$GID_0, data$year, data$region_code,
                                   data$milieu)
    st <- ".strata"
  }
  as_profile(data, country = "GID_0", region = "NAME_2",
             region_id = "region_2", strata = st, bloc = "WAEMU")
}

# sampling strata: country x year x survey region code x milieu
.survey_strata <- function(country, year, region_code, milieu) {
  paste(toupper(as.character(country)), as.integer(.as_num(year)),
        region_code, ifelse(is.na(milieu), "0", .as_num(milieu)), sep = ":")
}
