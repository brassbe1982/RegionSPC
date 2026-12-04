#' Bloc specification
#'
#' A bloc specification holds everything that is country-specific in a
#' regional monitoring exercise: the member countries and the administrative
#' level at which each one is monitored, the crosswalk from survey region
#' codes to monitoring regions (including merges), the poverty line of each
#' country and year, the currency, optional deflators and the settings of the
#' legacy (published) analysis. All other functions of the package take the
#' specification as an argument, so a new bloc only needs a new
#' specification.
#'
#' @param name Short name of the bloc, e.g. `"WAEMU"`.
#' @param countries Data frame with columns `country` (ISO3 code), `name`
#'   and `admin_level` (the GADM level of the monitoring regions).
#' @param regions Data frame (the region crosswalk) with columns `country`,
#'   `code` (the region code used in the survey files), `region` (monitoring
#'   region name) and `region_id` (an integer index of the monitoring region,
#'   used by spatial smoothers). Several codes may map to the same region
#'   (a merge). Optional columns such as `admin1` and `note` are kept.
#' @param poverty_lines Data frame with columns `country`, `year` and
#'   `poverty_line` (one row per country and year).
#' @param currency Currency code, e.g. `"XOF"`.
#' @param deflators Optional data frame with columns `country`, `year` and
#'   `deflator`, used for cross-country price adjustment by
#'   [welfare_measure()].
#' @param legacy Optional list with settings of the published analysis, e.g.
#'   `list(poverty_lines = data.frame(year = c(2018, 2021),
#'   poverty_line = c(194628.8, 247806)))`.
#' @param notes Optional character vector of free-text notes.
#'
#' @return An object of class `bloc_spec` (a named list).
#' @seealso [bloc_waemu()], [read_bloc_spec()], [write_bloc_spec()]
#' @export
#' @examples
#' spec <- bloc_spec(
#'   name = "Toy",
#'   countries = data.frame(country = c("AAA", "BBB"), name = c("A", "B"),
#'                          admin_level = 1),
#'   regions = data.frame(country = c("AAA", "AAA", "BBB"), code = c(1, 2, 1),
#'                        region = c("North", "South", "Capital"),
#'                        region_id = 1:3),
#'   poverty_lines = data.frame(country = c("AAA", "BBB"), year = 2020,
#'                              poverty_line = c(100, 150)),
#'   currency = "XOF")
#' spec
bloc_spec <- function(name, countries, regions, poverty_lines,
                      currency = NA_character_, deflators = NULL,
                      legacy = NULL, notes = NULL) {
  countries <- as.data.frame(countries, stringsAsFactors = FALSE)
  regions <- as.data.frame(regions, stringsAsFactors = FALSE)
  poverty_lines <- as.data.frame(poverty_lines, stringsAsFactors = FALSE)
  .check_cols(countries, c("country", "name", "admin_level"), "countries")
  .check_cols(regions, c("country", "code", "region", "region_id"), "regions")
  .check_cols(poverty_lines, c("country", "year", "poverty_line"),
              "poverty_lines")
  countries$country <- toupper(as.character(countries$country))
  regions$country <- toupper(as.character(regions$country))
  poverty_lines$country <- toupper(as.character(poverty_lines$country))
  regions$code <- .as_num(regions$code)
  regions$region_id <- as.integer(regions$region_id)
  poverty_lines$year <- as.integer(poverty_lines$year)
  poverty_lines$poverty_line <- as.numeric(poverty_lines$poverty_line)

  if (anyDuplicated(countries$country))
    stop("Duplicated country codes in 'countries'.", call. = FALSE)
  if (anyDuplicated(regions[, c("country", "code")]))
    stop("Duplicated (country, code) pairs in 'regions'.", call. = FALSE)
  if (!all(regions$country %in% countries$country))
    stop("Every region must belong to a country listed in 'countries'.",
         call. = FALSE)
  # one id per region name within a country, and vice versa
  key <- unique(regions[, c("country", "region", "region_id")])
  if (anyDuplicated(key$region_id) ||
      anyDuplicated(key[, c("country", "region")]))
    stop("Each monitoring region must have exactly one 'region_id'.",
         call. = FALSE)
  if (anyDuplicated(poverty_lines[, c("country", "year")]))
    stop("Duplicated (country, year) pairs in 'poverty_lines'.",
         call. = FALSE)
  if (any(!is.finite(poverty_lines$poverty_line) |
          poverty_lines$poverty_line <= 0))
    stop("Poverty lines must be positive numbers.", call. = FALSE)
  if (!is.null(deflators)) {
    deflators <- as.data.frame(deflators, stringsAsFactors = FALSE)
    .check_cols(deflators, c("country", "year", "deflator"), "deflators")
    deflators$country <- toupper(as.character(deflators$country))
  }
  structure(list(name = as.character(name), countries = countries,
                 regions = regions, poverty_lines = poverty_lines,
                 currency = as.character(currency), deflators = deflators,
                 legacy = legacy, notes = notes),
            class = "bloc_spec")
}

.check_cols <- function(df, cols, what) {
  miss <- setdiff(cols, names(df))
  if (length(miss))
    stop("'", what, "' lacks column(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  invisible(TRUE)
}

#' @export
print.bloc_spec <- function(x, ...) {
  nreg <- length(unique(x$regions$region_id))
  .catw("<bloc_spec> ", x$name, ": ",
        .nn(nrow(x$countries), "country", "countries"), ", ",
        .nn(nreg, "monitoring region"),
        if (!is.na(x$currency)) paste0(", currency ", x$currency), "\n")
  merges <- table(x$regions$region_id)
  if (any(merges > 1))
    .catw("  region merges: ", sum(merges > 1),
          " region(s) combine several codes\n")
  yrs <- sort(unique(x$poverty_lines$year))
  .catw("  poverty lines for year(s): ", paste(yrs, collapse = ", "), "\n")
  cc <- table(x$regions$country[!duplicated(x$regions$region_id)])
  .catw("  regions per country: ",
        paste(paste0(names(cc), "=", as.integer(cc)), collapse = " "), "\n")
  if (!is.null(x$legacy)) .catw("  legacy settings: yes\n")
  invisible(x)
}

#' Poverty line lookup
#'
#' Returns the poverty line of each (country, year) pair from a bloc
#' specification.
#'
#' @param spec A [bloc_spec()] object.
#' @param country Character vector of country codes.
#' @param year Vector of survey years (same length as `country`).
#' @return A numeric vector of poverty lines (`NA` where none is defined).
#' @export
#' @examples
#' spec <- bloc_waemu()
#' poverty_line(spec, c("BFA", "CIV"), c(2018, 2018))
poverty_line <- function(spec, country, year) {
  stopifnot(inherits(spec, "bloc_spec"))
  pl <- spec$poverty_lines
  i <- match(paste(toupper(country), as.integer(year)),
             paste(pl$country, pl$year))
  pl$poverty_line[i]
}

#' Write and read a bloc specification as YAML
#'
#' `write_bloc_spec()` stores a [bloc_spec()] object as a YAML file that can
#' be edited by hand; `read_bloc_spec()` reads it back and validates it.
#'
#' @param spec A [bloc_spec()] object.
#' @param file Path of the YAML file.
#' @return `write_bloc_spec()` returns `file` invisibly; `read_bloc_spec()`
#'   returns a `bloc_spec` object.
#' @export
#' @examples
#' if (requireNamespace("yaml", quietly = TRUE)) {
#'   f <- file.path(tempdir(), "waemu.yml")
#'   write_bloc_spec(bloc_waemu(), f)
#'   spec <- read_bloc_spec(f)
#'   spec
#' }
write_bloc_spec <- function(spec, file) {
  stopifnot(inherits(spec, "bloc_spec"))
  .need("yaml", "to write YAML bloc specifications")
  rec <- function(df) if (is.null(df)) NULL else
    lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
  leg <- spec$legacy
  if (!is.null(leg$poverty_lines)) leg$poverty_lines <- rec(leg$poverty_lines)
  out <- list(name = spec$name, currency = spec$currency,
              countries = rec(spec$countries), regions = rec(spec$regions),
              poverty_lines = rec(spec$poverty_lines),
              deflators = rec(spec$deflators), legacy = leg,
              notes = spec$notes)
  yaml::write_yaml(out, file, fileEncoding = "UTF-8")
  invisible(file)
}

#' @rdname write_bloc_spec
#' @export
read_bloc_spec <- function(file) {
  .need("yaml", "to read YAML bloc specifications")
  y <- yaml::read_yaml(file, fileEncoding = "UTF-8")
  df <- function(x) {
    if (is.null(x) || !length(x)) return(NULL)
    cols <- unique(unlist(lapply(x, names)))
    as.data.frame(lapply(stats::setNames(cols, cols), function(cl)
      unlist(lapply(x, function(r) if (is.null(r[[cl]])) NA else r[[cl]]))),
      stringsAsFactors = FALSE)
  }
  leg <- y$legacy
  if (!is.null(leg$poverty_lines)) leg$poverty_lines <- df(leg$poverty_lines)
  bloc_spec(name = y$name, countries = df(y$countries),
            regions = df(y$regions), poverty_lines = df(y$poverty_lines),
            currency = y$currency %||% NA_character_,
            deflators = df(y$deflators), legacy = leg, notes = y$notes)
}
