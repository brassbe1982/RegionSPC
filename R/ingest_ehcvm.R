#' Columns of the harmonised EHCVM welfare schema
#'
#' The core columns that [read_ehcvm_welfare()] guarantees in its output (in
#' this order); missing ones are added as `NA`.
#'
#' @return A character vector.
#' @export
#' @examples
#' ehcvm_core_columns()
ehcvm_core_columns <- function() {
  c("country", "year", "hhid", "grappe", "menage", "vague", "zae", "region",
    "milieu", "hhweight", "hhsize", "eqadu1", "eqadu2", "hgender", "hage",
    "hmstat", "hreligion", "hnation", "halfab", "heduc", "hdiploma",
    "hhandig", "hactiv7j", "hactiv12m", "hbranch", "hsectins", "hcsp",
    "dali", "dnal", "dtot", "pcexp", "zref", "def_spa", "def_temp")
}

#' Read an EHCVM household welfare file
#'
#' Reads the household welfare file (`ehcvm_welfare_*`) of an EHCVM wave in
#' CSV, Stata (`.dta`) or SPSS (`.sav`) format and harmonises it across
#' waves:
#' * `halfa` (2021/22) is renamed `halfab` (2018/19 name);
#' * `hhweight2021` (2021/22) is renamed `hhweight`; the panel weight
#'   `hhweight_panel` is kept;
#' * country codes are upper-cased (`"bfa"` becomes `"BFA"`);
#' * `zae`, `eqadu1`, `eqadu2`, `def_spa` and `def_temp`, absent from some
#'   files, are added as `NA` when missing;
#' * columns that exist in only some waves (e.g. `hethnie`, `halfa2`, `dtet`,
#'   `zaemil`, `p0`, `p1`, `p2` in 2021/22) are kept after the core columns
#'   and listed in the `extra_columns` attribute;
#' * value labels of Stata and SPSS files are dropped (codes are kept; use
#'   [recode_ehcvm()] for labels).
#'
#' @param path Path to the file.
#' @param format One of `"csv"`, `"dta"`, `"sav"`; by default taken from the
#'   file extension.
#' @param country Optional country code to use when the file has no
#'   `country` column.
#' @param year Optional survey year to use when the file has no `year`
#'   column.
#' @return A data frame with the columns of [ehcvm_core_columns()] followed
#'   by any extra columns, with attributes `source`, `renamed` and
#'   `extra_columns`.
#' @seealso [harmonise_profiles()]
#' @export
#' @examples
#' f <- file.path(tempdir(), "ehcvm_welfare_toy.csv")
#' toy <- head(waemu_synthetic, 20)
#' names(toy)[names(toy) == "hhweight"] <- "hhweight2021"
#' toy$country <- tolower(toy$country)
#' utils::write.csv(toy, f, row.names = FALSE)
#' w <- read_ehcvm_welfare(f)
#' attr(w, "renamed")
#' head(w[, 1:8])
read_ehcvm_welfare <- function(path, format = NULL, country = NULL,
                               year = NULL) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  format <- format %||% tolower(tools::file_ext(path))
  format <- match.arg(format, c("csv", "dta", "sav"))
  d <- switch(format,
    csv = utils::read.csv(path, stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8-BOM", check.names = FALSE),
    dta = { .need("haven", "to read Stata files")
            as.data.frame(haven::read_dta(path)) },
    sav = { .need("haven", "to read SPSS files")
            as.data.frame(haven::read_sav(path)) })
  d[] <- lapply(d, .strip_attrs)
  .harmonise_welfare(d, source = basename(path), country = country,
                     year = year)
}

.harmonise_welfare <- function(d, source = NA_character_, country = NULL,
                               year = NULL) {
  names(d) <- tolower(names(d))
  renamed <- character()
  ren <- function(from, to) {
    if (from %in% names(d) && !(to %in% names(d))) {
      names(d)[names(d) == from] <<- to
      renamed[from] <<- to
    }
  }
  ren("halfa", "halfab")
  ren("hhweight2021", "hhweight")
  ren("hhweight2018", "hhweight")
  if (!"country" %in% names(d)) {
    if (is.null(country)) stop("No 'country' column; supply 'country'.",
                               call. = FALSE)
    d$country <- country
  }
  if (!"year" %in% names(d)) {
    if (is.null(year)) stop("No 'year' column; supply 'year'.", call. = FALSE)
    d$year <- year
  }
  d$country <- toupper(trimws(as.character(d$country)))
  d$year <- as.integer(.as_num(d$year))
  core <- ehcvm_core_columns()
  for (cl in setdiff(core, names(d))) d[[cl]] <- NA_real_
  num <- setdiff(core, "country")
  for (cl in num) d[[cl]] <- .as_num(d[[cl]])
  extra <- setdiff(names(d), core)
  d <- d[, c(core, extra), drop = FALSE]
  rownames(d) <- NULL
  attr(d, "source") <- source
  attr(d, "renamed") <- renamed
  attr(d, "extra_columns") <- extra
  d
}
