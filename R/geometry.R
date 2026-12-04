#' Region geometry of a bloc
#'
#' Returns one `sf` row per monitoring region of a bloc, with the
#' `region_id`, `region` and `country` columns used by the rest of the
#' package. Three sources are available:
#'
#' * `"open"` (WAEMU only): the bundled layer [waemu_regions], built from
#'   openly licensed boundaries (geoBoundaries and Natural Earth; see
#'   `system.file("COPYRIGHTS", package = "RegionSPC")`);
#' * `"legacy_polys"`: the exact polygons of the published analysis, rebuilt
#'   from the legacy mgcv list `WAEMU.polys` that the user supplies in
#'   `polys` (e.g. `import_legacy_rdata(path)$polys`). That list is derived
#'   from GADM 3.6, whose licence forbids redistribution, so it is not
#'   shipped with the package. Its names follow the GADM file order, not the
#'   region index (audit finding A9); with `relabel = TRUE` each polygon is
#'   given the identifier of the region of the reference layer (by default
#'   [waemu_regions]) that contains a point of its surface, which must be a
#'   one-to-one match;
#' * `"user"`: any `sf` layer supplied in `regions` (matched to the
#'   specification by the names in `region_col`, or by a `region_id`
#'   column), or an mgcv polygon list supplied in `polys` and used with its
#'   names as they are (with a warning when, as in `WAEMU.polys`, the names
#'   do not match the regions drawn).
#'
#' By default the source is `"user"` when `regions` or `polys` is supplied
#' and `"open"` otherwise.
#'
#' @param spec A [bloc_spec()]; default [bloc_waemu()].
#' @param regions Optional `sf` data frame of regions (source `"user"`), or
#'   the reference layer used to relabel `polys` (source `"legacy_polys"`).
#' @param region_col Name of the region-name column of `regions`.
#' @param polys Optional mgcv-style polygon list (named by `region_id`),
#'   converted with [sf_from_polys()]. For WAEMU the labels are checked
#'   against [waemu_regions] with [polys_audit()].
#' @param check If `TRUE`, check that the regions match those of `spec`.
#' @param source One of `"open"`, `"legacy_polys"` or `"user"`; `NULL`
#'   chooses from the arguments supplied.
#' @param relabel For `source = "legacy_polys"`: relabel the polygons by
#'   location (`TRUE`, the default) or keep the names of the list.
#' @return An `sf` data frame with columns `region_id`, `region`, `country`
#'   and `geometry`, ordered by `region_id`.
#' @seealso [waemu_regions], [polys_audit()], [import_legacy_rdata()]
#' @export
#' @examples
#' g <- bloc_geometry()
#' nrow(g)
#' head(sf::st_drop_geometry(g))
#' # a user-supplied layer, here a copy of three bundled regions
#' u <- bloc_geometry(regions = waemu_regions[1:3, ], check = FALSE)
#' u
#' # the legacy polygons are rebuilt from a user-supplied mgcv list; a
#' # mislabelled toy list is relabelled by location
#' pl <- polys_from_sf(g[1:4, ])
#' names(pl) <- rev(names(pl))
#' bloc_geometry(polys = pl, source = "legacy_polys", check = FALSE)
bloc_geometry <- function(spec = bloc_waemu(), regions = NULL,
                          region_col = "region", polys = NULL,
                          check = TRUE, source = NULL, relabel = TRUE) {
  stopifnot(inherits(spec, "bloc_spec"))
  waemu <- identical(spec$name, "WAEMU")
  if (is.null(source)) {
    source <- if (!is.null(regions) || !is.null(polys)) "user" else "open"
  }
  source <- match.arg(source, c("open", "legacy_polys", "user"))
  key <- spec$regions[!duplicated(spec$regions$region_id),
                      c("region_id", "region", "country")]
  if (source == "open") {
    if (!waemu)
      stop("The bundled open layer covers WAEMU only; supply 'regions' or ",
           "'polys' for bloc '", spec$name, "'.", call. = FALSE)
    g <- RegionSPC::waemu_regions[, c("region_id", "region", "country")]
  } else if (source == "legacy_polys") {
    if (is.null(polys))
      stop("source = \"legacy_polys\" needs the legacy polygon list in ",
           "'polys' (e.g. import_legacy_rdata(path)$polys); it is derived ",
           "from GADM and is not distributed with the package.",
           call. = FALSE)
    g <- sf_from_polys(polys)
    ref <- regions %||% (if (waemu) RegionSPC::waemu_regions)
    if (relabel && !is.null(ref)) {
      au <- polys_audit(polys, ref)
      bad <- is.na(au$id_found) | duplicated(au$id_found) |
        duplicated(au$id_found, fromLast = TRUE)
      if (any(bad))
        stop("Polygons of 'polys' do not match the reference regions one to ",
             "one (e.g. '", au$name[bad][1], "'); use relabel = FALSE.",
             call. = FALSE)
      g$region_id <- as.integer(au$id_found)
    } else {
      if (waemu) .warn_polys_labels(polys, RegionSPC::waemu_regions)
      g$region_id <- as.integer(g$id)
    }
    g <- .key_regions(g, key)
  } else if (!is.null(polys)) {
    if (waemu)
      .warn_polys_labels(polys, RegionSPC::waemu_regions)
    g <- sf_from_polys(polys)
    g$region_id <- as.integer(g$id)
    g <- .key_regions(g, key)
  } else {
    if (is.null(regions))
      stop("source = \"user\" needs 'regions' (an sf layer) or 'polys'.",
           call. = FALSE)
    stopifnot(inherits(regions, "sf"))
    if (region_col %in% names(regions)) {
      nm <- as.character(regions[[region_col]])
      i <- match(nm, key$region)
      g <- sf::st_sf(region_id = key$region_id[i], region = nm,
                     country = key$country[i],
                     geometry = sf::st_geometry(regions))
    } else if ("region_id" %in% names(regions)) {
      g <- sf::st_sf(region_id = as.integer(regions$region_id),
                     geometry = sf::st_geometry(regions))
      g <- .key_regions(g, key)
    } else {
      stop("Column '", region_col, "' not in 'regions' (and no 'region_id' ",
           "column).", call. = FALSE)
    }
  }
  if (check) {
    if (anyNA(g$region_id))
      stop("Some regions are not in the bloc specification: ",
           paste(utils::head(g$region[is.na(g$region_id)]), collapse = ", "),
           call. = FALSE)
    miss <- setdiff(key$region_id, g$region_id)
    if (length(miss))
      warning(length(miss), " region(s) of the specification have no geometry.",
              call. = FALSE)
  }
  g <- g[order(g$region_id), ]
  rownames(g) <- NULL
  g
}

# Attach the names and countries of the specification to an sf layer with a
# region_id column; keep region_id, region, country and geometry.
.key_regions <- function(g, key) {
  i <- match(g$region_id, key$region_id)
  g$region <- key$region[i]
  g$country <- key$country[i]
  g[, c("region_id", "region", "country")]
}

#' Convert between sf polygons and mgcv polygon lists
#'
#' mgcv's Markov random field smoother (`s(region, bs = "mrf", xt =
#' list(polys = ...))`) takes a named list of two-column coordinate matrices
#' in which `NA` rows separate the rings of a region. `polys_from_sf()`
#' builds such a list from an `sf` layer (as the legacy script did with
#' `polys.setup()`), and `sf_from_polys()` converts it back.
#'
#' @param x An `sf` data frame of polygons.
#' @param id Name of the column giving the list names (default
#'   `"region_id"`).
#' @param polys A named list of coordinate matrices.
#' @param crs Coordinate reference system of the result.
#' @return `polys_from_sf()` returns a named list of matrices;
#'   `sf_from_polys()` returns an `sf` data frame with column `id`.
#' @export
#' @examples
#' g <- bloc_geometry()[1:3, ]
#' pl <- polys_from_sf(g)
#' str(pl[[1]])
#' sf_from_polys(pl)
polys_from_sf <- function(x, id = "region_id") {
  stopifnot(inherits(x, "sf"))
  geo <- sf::st_geometry(x)
  out <- lapply(seq_along(geo), function(i) {
    cc <- sf::st_coordinates(geo[i])
    ring <- if ("L3" %in% colnames(cc))
      paste(cc[, "L1"], cc[, "L2"], cc[, "L3"]) else if ("L2" %in% colnames(cc))
      paste(cc[, "L1"], cc[, "L2"]) else cc[, "L1"]
    parts <- split(seq_len(nrow(cc)), factor(ring, levels = unique(ring)))
    m <- do.call(rbind, lapply(seq_along(parts), function(j) {
      r <- cc[parts[[j]], c("X", "Y"), drop = FALSE]
      if (j < length(parts)) rbind(r, c(NA, NA)) else r
    }))
    dimnames(m) <- list(NULL, c("long", "lat"))
    m
  })
  names(out) <- as.character(x[[id]])
  out
}

#' @rdname polys_from_sf
#' @export
sf_from_polys <- function(polys, crs = 4326) {
  geoms <- lapply(polys, function(m) {
    m <- as.matrix(m)
    br <- which(is.na(m[, 1]))
    grp <- cumsum(seq_len(nrow(m)) %in% br)
    rings <- split(seq_len(nrow(m)), grp)
    rings <- lapply(rings, function(ix) {
      r <- m[ix, , drop = FALSE]
      r <- r[!is.na(r[, 1]), , drop = FALSE]
      if (nrow(r) && any(r[1, ] != r[nrow(r), ])) r <- rbind(r, r[1, ])
      unname(r)
    })
    rings <- rings[vapply(rings, nrow, 1L) >= 4]
    .rings_to_multipolygon(rings)
  })
  sf::st_sf(id = names(polys), geometry = sf::st_sfc(geoms, crs = crs))
}

# mgcv polygon lists mark holes only by nesting (mgcv's in.out() uses the
# even-odd rule): a ring inside an odd number of other rings of the same
# region is a hole, e.g. Bamako inside Koulikoro in the legacy WAEMU.polys.
.rings_to_multipolygon <- function(rings) {
  flat <- function() sf::st_multipolygon(lapply(rings, function(r) list(r)))
  if (length(rings) < 2) return(flat())
  P <- sf::st_sfc(lapply(rings, function(r) sf::st_polygon(list(r))))
  inside <- tryCatch(sf::st_within(P, P), error = function(e) NULL)
  if (is.null(inside)) return(flat())
  inside <- lapply(seq_along(inside), function(i) setdiff(inside[[i]], i))
  depth <- lengths(inside)
  if (all(depth == 0)) return(flat())
  area <- as.numeric(sf::st_area(P))
  shell <- which(depth %% 2 == 0)
  parent <- rep(NA_integer_, length(rings))
  for (h in which(depth %% 2 == 1)) {
    cand <- inside[[h]][depth[inside[[h]]] == depth[h] - 1]
    if (length(cand)) parent[h] <- cand[which.min(area[cand])]
  }
  sf::st_multipolygon(lapply(shell, function(s)
    c(list(rings[[s]]), rings[which(parent == s)])))
}

#' Check that an mgcv polygon list is labelled with the right regions
#'
#' mgcv matches the names of `xt$polys` to the levels of the smoothed
#' factor, so each polygon must carry the identifier of the region it
#' draws. `polys_audit()` locates a point inside each polygon and reports
#' the region of a reference layer that contains it. Applied to the legacy
#' `WAEMU.polys` list against [waemu_regions], it shows whether the legacy
#' MRF smoother used the intended neighbourhoods.
#'
#' @param polys A named mgcv polygon list.
#' @param x Reference `sf` layer with `region_id` and `region` columns
#'   (default [bloc_geometry()]).
#' @return A data frame with one row per polygon: `name`, `region_named`
#'   (the region whose id is the polygon's name), `region_found` and
#'   `id_found` (the region containing the polygon), and `match`.
#' @export
#' @examples
#' g <- bloc_geometry()
#' pl <- polys_from_sf(g[1:5, ])
#' polys_audit(pl, g)
#' names(pl) <- rev(names(pl))   # mislabelled list
#' polys_audit(pl, g)
polys_audit <- function(polys, x = bloc_geometry()) {
  gp <- sf_from_polys(polys, crs = sf::st_crs(x))
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  pts <- suppressMessages(suppressWarnings(sf::st_point_on_surface(gp)))
  hit <- suppressMessages(sf::st_intersects(pts, x))
  k <- vapply(hit, function(v) if (length(v)) v[1] else NA_integer_, 1L)
  id <- as.integer(x$region_id)
  out <- data.frame(name = names(polys),
                    region_named = x$region[match(names(polys), id)],
                    region_found = x$region[k], id_found = id[k],
                    stringsAsFactors = FALSE)
  out$match <- !is.na(out$id_found) & as.character(out$id_found) == out$name
  out
}

# Warn when polygons of an mgcv list lie in a region other than the one
# their name identifies (audit finding A9: the legacy WAEMU.polys list).
.warn_polys_labels <- function(polys, ref) {
  au <- tryCatch(polys_audit(polys, ref), error = function(e) NULL)
  if (is.null(au)) return(invisible(NULL))
  bad <- !au$match & !is.na(au$id_found)
  if (any(bad))
    warning(sum(bad), " of ", nrow(au), " polygons in 'polys' lie in a ",
            "region other than the one their name identifies (e.g. polygon '",
            au$name[bad][1], "' is ", au$region_found[bad][1], "); mgcv ",
            "matches polygons to factor levels by name, so neighbourhoods ",
            "and maps built from this list are scrambled. See polys_audit().",
            call. = FALSE)
  invisible(au)
}
