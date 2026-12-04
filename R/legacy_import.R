#' Import the legacy WAEMU analysis data
#'
#' Loads the RData file of the legacy analysis (`WAEMUDatPanl_comb_1821.RData`),
#' whose household table stores a full region polygon in every row (audit
#' finding A5), drops that per-row geometry, and returns a geometry-free
#' profile together with the region layer built once (one polygon per
#' region). Loading the full legacy file needs about 9 GB of memory.
#'
#' @param path Path to the RData file.
#' @param households Name of the household table in the file.
#' @param polys Name of the mgcv polygon list in the file (`NULL` to skip).
#' @param crs Coordinate reference system given to the region layer when the
#'   stored geometry has none.
#' @return A list with elements
#'   * `households`: the household table without geometry, factors converted
#'     to character;
#'   * `profile`: [legacy_profile()] of `households`;
#'   * `regions`: an `sf` data frame with one row per region (`region`,
#'     `country`, `region_id`, geometry);
#'   * `polys`: the stored polygon list (or `NULL`).
#' @seealso [legacy_profile()], [region_adjacency()]
#' @export
#' @examples
#' # a two-region toy file with the legacy layout
#' sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0),
#'   c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
#' WAEMUDatPanl <- data.frame(NAME_2 = rep(c("A", "B"), each = 3),
#'   GID_0 = "BFA", region_2 = rep(c("1", "2"), each = 3), year = 2018,
#'   hhweight = 1, grappe = 1:6, milieu = 1, vague = 1, dali = 2e5,
#'   dnal = 1e5, dtot = 3e5, hhsize = 2, zref = 194628.8, pcexp = 1.4e5)
#' WAEMUDatPanl$geometry <- sf::st_sfc(rep(list(sq(0), sq(1)), each = 3))
#' f <- file.path(tempdir(), "legacy_toy.RData")
#' save(WAEMUDatPanl, file = f)
#' imp <- import_legacy_rdata(f, polys = NULL)
#' imp$profile
#' imp$regions
import_legacy_rdata <- function(path, households = "WAEMUDatPanl",
                                polys = "WAEMU.polys", crs = 4326) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  env <- new.env(parent = emptyenv())
  load(path, envir = env)
  if (!exists(households, envir = env, inherits = FALSE))
    stop("Object '", households, "' not found in ", path, call. = FALSE)
  d <- get(households, envir = env)
  pl <- if (!is.null(polys) && exists(polys, envir = env, inherits = FALSE))
    get(polys, envir = env) else NULL
  rm(list = ls(env), envir = env)
  res <- legacy_split_geometry(d, crs = crs)
  rm(d)
  res$profile <- legacy_profile(res$households)
  res$polys <- pl
  res
}

#' @describeIn import_legacy_rdata Split an in-memory legacy table into a
#'   geometry-free table and a region layer.
#' @param data A legacy household table with a per-row `geometry` column.
#' @export
legacy_split_geometry <- function(data, crs = 4326) {
  if (inherits(data, "sf")) {
    geom <- sf::st_geometry(data)
    data <- sf::st_drop_geometry(data)
  } else {
    geom <- data$geometry
    data$geometry <- NULL
    data <- as.data.frame(data, stringsAsFactors = FALSE)
  }
  data[] <- lapply(data, function(x) if (is.factor(x)) as.character(x) else x)
  regions <- NULL
  if (!is.null(geom)) {
    first <- !duplicated(data$NAME_2)
    g <- geom[first]
    if (!inherits(g, "sfc")) g <- sf::st_sfc(g)
    if (is.na(sf::st_crs(g))) sf::st_crs(g) <- crs
    regions <- sf::st_sf(
      region = data$NAME_2[first],
      country = if ("GID_0" %in% names(data)) data$GID_0[first] else NA,
      region_id = if ("region_2" %in% names(data))
        as.integer(as.character(data$region_2[first])) else NA_integer_,
      geometry = g)
    regions <- regions[order(regions$region_id, regions$region), ]
    rownames(regions) <- NULL
  }
  list(households = data, regions = regions)
}
