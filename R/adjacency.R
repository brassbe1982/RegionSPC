#' Region adjacency for spatial smoothers
#'
#' Builds the neighbourhood structure of the monitoring regions, returned
#' both as an `spdep`-style `nb` list and as the `xt` argument of mgcv's
#' Markov random field smoother (`s(region_id, bs = "mrf", xt = xt)`).
#'
#' * `"queen"`: regions sharing at least one boundary point;
#' * `"rook"`: regions sharing a boundary segment;
#' * `"within_country"`: queen contiguity restricted to regions of the same
#'   country;
#' * `"distance"`: regions whose representative points are within `d`
#'   kilometres (by default the smallest distance that gives every region a
#'   neighbour);
#' * `"knn"`: the `k` nearest regions (made symmetric);
#' * `"polys"`: the legacy route, `xt = list(polys = polys)`, with which
#'   mgcv computes the neighbours itself (this reproduces the published
#'   models; `nb` is mgcv's own neighbour list when available). mgcv
#'   matches polygons to regions by the names of the list, so a supplied
#'   list is checked with [polys_audit()] against `x`, with a warning when
#'   polygons carry the identifier of another region: in the legacy
#'   `WAEMU.polys` list only 5 of 103 names match the region drawn, and the
#'   resulting graph shares 31 of its 231 links with the true contiguity.
#'   The default `"queen"` graph is the correct contiguity.
#'
#' Contiguity is computed with `sf` (GEOS), so `spdep` is not required.
#'
#' @param x An `sf` layer from [bloc_geometry()].
#' @param type One of `"queen"`, `"rook"`, `"within_country"`,
#'   `"distance"`, `"knn"`, `"polys"`.
#' @param id Column of `x` that identifies regions (the factor levels of the
#'   smoother).
#' @param d Distance threshold in km for `type = "distance"`.
#' @param k Number of neighbours for `type = "knn"`.
#' @param polys mgcv polygon list for `type = "polys"`; by default built from
#'   `x` with [polys_from_sf()].
#' @return An object of class `spc_adjacency`: a list with `nb` (class
#'   `"nb"`, with `region.id` attribute), `xt` (for mgcv), `type`, `ids` and
#'   `islands` (ids with no neighbour).
#' @export
#' @examples
#' g <- bloc_geometry()
#' a <- region_adjacency(g, "queen")
#' a
#' a3 <- region_adjacency(g, "knn", k = 3)
#' summary(lengths(a3$nb))
region_adjacency <- function(x = bloc_geometry(),
                             type = c("queen", "rook", "within_country",
                                      "distance", "knn", "polys"),
                             id = "region_id", d = NULL, k = 4,
                             polys = NULL) {
  type <- match.arg(type)
  stopifnot(inherits(x, "sf"))
  ids <- as.character(x[[id]])
  n <- length(ids)
  nbl <- NULL
  xt <- NULL
  if (type %in% c("queen", "rook", "within_country")) {
    pat <- if (type == "rook") "F***1****" else "F***T****"
    rel <- suppressMessages(sf::st_relate(sf::st_geometry(x), pattern = pat))
    nbl <- lapply(seq_len(n), function(i) setdiff(as.integer(rel[[i]]), i))
    if (type == "within_country") {
      cc <- as.character(x$country)
      nbl <- lapply(seq_len(n), function(i) nbl[[i]][cc[nbl[[i]]] == cc[i]])
    }
  } else if (type %in% c("distance", "knn")) {
    pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(x)))
    D <- matrix(as.numeric(sf::st_distance(pts)), n, n) / 1000
    diag(D) <- Inf
    if (type == "distance") {
      d <- d %||% max(apply(D, 1, min))
      nbl <- lapply(seq_len(n), function(i) which(D[i, ] <= d))
    } else {
      k <- min(k, n - 1)
      nbl <- lapply(seq_len(n), function(i) order(D[i, ])[seq_len(k)])
      for (i in seq_len(n)) for (j in nbl[[i]])
        if (!i %in% nbl[[j]]) nbl[[j]] <- c(nbl[[j]], i)
    }
  } else {
    if (is.null(polys)) {
      polys <- polys_from_sf(x, id = id)
    } else if (id == "region_id" && all(c("region_id", "region") %in% names(x))) {
      .warn_polys_labels(polys, x)
    }
    if (!all(ids %in% names(polys)))
      stop("Names of 'polys' must cover the region ids.", call. = FALSE)
    polys <- polys[ids]
    xt <- list(polys = polys)
    pol2nb <- tryCatch(utils::getFromNamespace("pol2nb", "mgcv"),
                       error = function(e) NULL)
    if (!is.null(pol2nb)) {
      nb0 <- pol2nb(polys)$nb
      nbl <- lapply(nb0, as.integer)
    } else {
      g2 <- sf_from_polys(polys)
      rel <- suppressMessages(sf::st_relate(sf::st_geometry(g2),
                                            pattern = "F***T****"))
      nbl <- lapply(seq_len(n), function(i) setdiff(as.integer(rel[[i]]), i))
    }
  }
  nbl <- lapply(nbl, function(v) sort(unique(as.integer(v))))
  names(nbl) <- ids
  if (is.null(xt)) xt <- list(nb = nbl)
  nb <- lapply(nbl, function(v) if (length(v)) v else 0L)
  names(nb) <- NULL
  attr(nb, "region.id") <- ids
  attr(nb, "type") <- type
  attr(nb, "sym") <- TRUE
  class(nb) <- "nb"
  structure(list(nb = nb, xt = xt, type = type, ids = ids,
                 islands = ids[lengths(nbl) == 0]),
            class = "spc_adjacency")
}

#' @export
print.spc_adjacency <- function(x, ...) {
  links <- sum(lengths(lapply(x$nb, function(v) v[v > 0])))
  .catw("<spc_adjacency> type '", x$type, "': ",
        .nn(length(x$ids), "region"), ", ", .nn(links / 2, "link"),
        ", mean ", round(links / length(x$ids), 2), " neighbours",
        if (length(x$islands))
          paste0(", ", length(x$islands), " without neighbours (",
                 paste(utils::head(x$islands, 5), collapse = ", "), ")"),
        "\n", "  mgcv xt element: ", paste(names(x$xt), collapse = " "),
        "\n")
  invisible(x)
}
