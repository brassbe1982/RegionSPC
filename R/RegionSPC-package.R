#' @keywords internal
#' @importFrom stats aggregate ave binomial complete.cases glm median
#'   na.omit predict quantile setNames weighted.mean
#' @importFrom utils head read.csv tail
#' @importFrom sf st_sf st_geometry
#' @importFrom survey svydesign
"_PACKAGE"

# Internal helpers ---------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

.need <- function(pkg, why = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is required",
         if (!is.null(why)) paste0(" ", why) else "",
         ". Install it with install.packages(\"", pkg, "\").", call. = FALSE)
  }
  invisible(TRUE)
}

.as_num <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) suppressWarnings(as.numeric(x)) else as.numeric(x)
}

.strip_attrs <- function(x) {
  # Drop haven labels and similar attributes, keeping the underlying values.
  if (inherits(x, "haven_labelled")) x <- unclass(x)
  attr(x, "labels") <- NULL
  attr(x, "label") <- NULL
  attr(x, "format.stata") <- NULL
  attr(x, "format.spss") <- NULL
  attr(x, "display_width") <- NULL
  x
}
