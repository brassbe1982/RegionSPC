#' National geometry of a bloc
#'
#' Dissolves the region geometry of a bloc into one polygon per country with
#' `sf::st_union()`.
#'
#' @param spec A [bloc_spec()]; default [bloc_waemu()].
#' @param geometry Optional region geometry (`sf` with a `country` column);
#'   default [bloc_geometry()] of `spec`.
#' @return An `sf` data frame with columns `country`, `name` (when the
#'   specification gives country names) and `geometry`, one row per country.
#' @export
#' @examples
#' nat <- bloc_geometry_national()
#' nat
bloc_geometry_national <- function(spec = bloc_waemu(), geometry = NULL) {
  default <- is.null(geometry) && identical(spec$name, "WAEMU")
  if (default && !is.null(.p3_cache$national)) return(.p3_cache$national)
  g <- geometry %||% bloc_geometry(spec)
  stopifnot(inherits(g, "sf"), "country" %in% names(g))
  g <- sf::st_make_valid(g)
  cc <- sort(unique(as.character(g$country)))
  geo <- lapply(cc, function(k)
    sf::st_union(sf::st_geometry(g)[as.character(g$country) == k]))
  geo <- do.call(c, geo)
  out <- sf::st_sf(country = cc, geometry = geo)
  if (!is.null(spec$countries$name))
    out$name <- spec$countries$name[match(cc, spec$countries$country)]
  out <- out[, intersect(c("country", "name", "geometry"), names(out))]
  if (default) .p3_cache$national <- out
  out
}

.p3_cache <- new.env(parent = emptyenv())

#' Geo-spatial control chart (choropleth map)
#'
#' Maps the regional (or national) values of Phase I indices, or their
#' growth rates, as the geo-spatial control charts of Figures 5 to 20 of the
#' companion article. The centre line of each panel is given in the
#' subtitle; units flagged by the S2 rule (levels) or the S3 rule (growth)
#' can be outlined, with a solid outline when the probabilistic flag
#' (S2*/S3*) also holds.
#'
#' Levels use the colourblind-safe viridis scale; growth rates use a
#' diverging blue-white-red scale centred on 0 (red: the index rose).
#'
#' @param x An `spc_index_table` from [spc_indices()] or an [spc_signals()]
#'   object.
#' @param index Index name(s); several indices are drawn as panels.
#' @param profile Year(s) (e.g. `2018`, `c(2018, 2021)`) or `"change"` for
#'   growth rates; several profiles are drawn as panels. Levels and
#'   `"change"` cannot be mixed.
#' @param level `"region"` or `"country"`; default the grouping of `x`.
#' @param signals `NULL` or `FALSE` (no outline), `TRUE` (flags computed by
#'   [spc_signals()] from `x`), or an [spc_signals()] object.
#' @param interactive If `TRUE`, return a `leaflet` map (one index and
#'   profile) with popups giving the value, its 95% confidence interval and
#'   the flags. Needs the leaflet package.
#' @param geometry Optional `sf` geometry with `country` and (for regions)
#'   `region` columns; default [bloc_geometry()] or
#'   [bloc_geometry_national()].
#' @param labels Add unit labels.
#' @param centre Centre line used when flags are computed from `x`.
#' @param title Plot title; default built from the index and level.
#' @return A `ggplot` object, or a `leaflet` htmlwidget when
#'   `interactive = TRUE`.
#' @seealso [plot_control_chart()], [paper_figures()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, indices = c("gini", "fgt0"))
#' plot_spc_map(tab, "gini", profile = c(2018, 2021), signals = TRUE)
#' plot_spc_map(tab, "fgt0", profile = "change", signals = TRUE)
#' nat <- spc_indices(p, by = "country", indices = "fgt0")
#' plot_spc_map(nat, "fgt0", profile = 2021, labels = TRUE)
#' if (requireNamespace("leaflet", quietly = TRUE))
#'   plot_spc_map(tab, "fgt0", profile = 2021, interactive = TRUE)
plot_spc_map <- function(x, index, profile = "change",
                         level = c("region", "country"), signals = NULL,
                         interactive = FALSE, geometry = NULL,
                         labels = FALSE, centre = "mean", title = NULL) {
  sig <- .as_signals(x, signals, centre)
  a <- attributes(sig)
  if (!missing(level)) {
    level <- match.arg(level)
    if (level != a$level)
      stop("'x' is at the ", a$level, " level.", call. = FALSE)
  }
  level <- a$level
  overlay <- !is.null(signals) && !isFALSE(signals)
  is_chg <- as.character(profile) == "change"
  if (any(is_chg) && !all(is_chg))
    stop("Levels and 'change' cannot be mixed in one map.", call. = FALSE)
  change <- all(is_chg)
  if (!change && !all(as.character(profile) %in% as.character(a$years)))
    stop("'profile' must be among ", paste(a$years, collapse = ", "),
         " or \"change\".", call. = FALSE)
  d <- .map_data(sig, index, profile)
  g <- geometry %||% (if (level == "country") bloc_geometry_national() else
    bloc_geometry())
  gd <- .join_geometry(d, g, level)

  if (interactive) return(.leaflet_map(gd, index, profile, change, level))

  nu <- length(unique(.unit_key(d, a$group_cols)))
  sub <- .centre_subtitle(sig, index, profile, change, nu, level)
  ttl <- title %||% paste0(if (level == "country") "National" else
    "Regional", " ", if (change) "growth rates (%) of " else "",
    paste(.index_label(index), collapse = ", "),
    if (isTRUE(a$legacy)) " (legacy computation)" else "")
  pl <- ggplot2::ggplot(gd) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$value), colour = "grey35",
                     linewidth = 0.1)
  if (change) {
    lim <- max(abs(gd$value), na.rm = TRUE)
    if (!is.finite(lim) || lim == 0) lim <- 1
    pl <- pl + ggplot2::scale_fill_gradient2(
      low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0,
      limits = c(-lim, lim), na.value = "grey80", name = "Growth (%)")
  } else {
    pl <- pl + ggplot2::scale_fill_viridis_c(option = "viridis",
                                             direction = -1,
                                             na.value = "grey80",
                                             name = "Index")
  }
  if (overlay) {
    fl <- gd[!is.na(gd$flag) & gd$flag != "none", ]
    if (nrow(fl)) {
      flv <- if (isTRUE(a$calibrated)) c("rule", "rule + calibrated") else "rule"
      fl$flag <- factor(as.character(fl$flag), levels = flv)
      pl <- pl + ggplot2::geom_sf(data = fl, fill = NA, colour = "black",
                                  ggplot2::aes(linetype = .data$flag,
                                               linewidth = .data$flag)) +
        ggplot2::scale_linetype_manual(
          values = c("rule" = "22", "rule + calibrated" = "solid"),
          limits = flv, name = if (change) "S3 flag" else "S2 flag") +
        ggplot2::scale_linewidth_manual(
          values = c("rule" = 0.35, "rule + calibrated" = 0.8),
          limits = flv, name = if (change) "S3 flag" else "S2 flag")
    }
  }
  if (labels) {
    pts <- suppressWarnings(sf::st_point_on_surface(
      sf::st_geometry(gd[!duplicated(.unit_key(gd, a$group_cols)), ])))
    cc <- sf::st_coordinates(pts)
    lb <- sf::st_drop_geometry(gd[!duplicated(.unit_key(gd, a$group_cols)), ])
    ld <- data.frame(X = cc[, 1], Y = cc[, 2],
                     label = if (level == "country") lb$country else lb$region)
    pl <- pl + ggplot2::geom_text(data = ld, ggplot2::aes(x = .data$X,
                                                          y = .data$Y,
                                                          label = .data$label),
                                  size = 2.2, colour = "black",
                                  inherit.aes = FALSE)
  }
  if (length(unique(gd$panel)) > 1)
    pl <- pl + ggplot2::facet_wrap(~panel, ncol = 2)
  pl + ggplot2::labs(title = ttl, subtitle = sub, x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text = ggplot2::element_blank(),
                   legend.position = "right")
}

# signals object from x / signals arguments
.as_signals <- function(x, signals = NULL, centre = "mean") {
  if (inherits(signals, "spc_signals")) return(signals)
  if (inherits(x, "spc_signals")) return(x)
  if (!inherits(x, "spc_index_table"))
    stop("'x' must be an spc_index_table or spc_signals object.",
         call. = FALSE)
  has_se <- any(is.finite(attr(x, "long")$se))
  spc_signals(x, centre = centre, calibrated = has_se)
}

# long data of one or more indices / profiles, with flags
.map_data <- function(sig, index, profile) {
  a <- attributes(sig)
  d <- as.data.frame(sig)
  bad <- setdiff(index, unique(d$index))
  if (length(bad)) stop("Index(es) not available: ",
                        paste(bad, collapse = ", "), call. = FALSE)
  cal <- isTRUE(a$calibrated)
  out <- list()
  for (i in index) for (pr in as.character(profile)) {
    di <- d[d$index == i, , drop = FALSE]
    r <- di[, a$group_cols, drop = FALSE]
    r$index <- i
    r$profile <- pr
    if (pr == "change") {
      r$value <- di$growth
      r$se <- di$growth_se
      r$df <- if (identical(a$quantile, "t")) di$change_df %||% Inf else Inf
      r$rule <- di$S3 %in% TRUE
      r$cal <- if (cal) di$S3cal %in% TRUE else FALSE
      r$centre <- 0
    } else {
      r$value <- di[[paste0("value_", pr)]]
      r$se <- di[[paste0("se_", pr)]]
      r$df <- if (identical(a$quantile, "t")) di[[paste0("df_", pr)]] %||% Inf else Inf
      r$rule <- di[[paste0("S2_", pr)]] %in% TRUE
      r$cal <- if (cal) di[[paste0("S2cal_", pr)]] %in% TRUE else FALSE
      r$centre <- di[[paste0("centre_", pr)]]
    }
    r$S2 <- if (pr == "change") NA else r$rule
    r$S3 <- di$S3
    r$flag <- factor(ifelse(r$rule & r$cal, "rule + calibrated",
                            ifelse(r$rule, "rule", "none")),
                     levels = c("rule", "rule + calibrated", "none"))
    r$panel <- paste(.index_label(i),
                     if (pr == "change") "growth (%)" else pr)
    out[[length(out) + 1]] <- r
  }
  out <- do.call(rbind, out)
  out$panel <- factor(out$panel, levels = unique(out$panel))
  out
}

.join_geometry <- function(d, g, level) {
  stopifnot(inherits(g, "sf"))
  if (level == "country") {
    key_d <- as.character(d$country)
    key_g <- as.character(g$country)
  } else {
    if (!"region" %in% names(g))
      stop("'geometry' needs a 'region' column.", call. = FALSE)
    key_d <- paste(d$country, d$region, sep = "\r")
    key_g <- paste(g$country, g$region, sep = "\r")
    if (!any(key_d %in% key_g)) {
      # country codes differ (or are absent): join on the region name
      # alone, which is safe only when names are unique within each side
      dn <- unique(d[, c("country", "region")])$region
      gn <- if ("country" %in% names(g))
        unique(sf::st_drop_geometry(g)[, c("country", "region")])$region else
          unique(g$region)
      dup <- unique(c(dn[duplicated(dn)], gn[duplicated(gn)]))
      if (length(dup))
        stop("Region name(s) shared by several countries (",
             paste(utils::head(unique(dup)), collapse = ", "), "): the ",
             "geometry needs 'country' codes matching those of 'x'.",
             call. = FALSE)
      key_d <- as.character(d$region)
      key_g <- as.character(g$region)
    }
  }
  miss <- unique(key_d[!key_d %in% key_g])
  if (length(miss))
    warning(length(miss), " unit(s) without geometry: ",
            paste(utils::head(gsub("\r", " / ", miss)), collapse = ", "),
            call. = FALSE)
  # every geometry appears in every panel (missing values in grey)
  pans <- unique(d[, c("index", "profile", "panel")])
  gg <- g[rep(seq_len(nrow(g)), nrow(pans)), ]
  gg$.k <- rep(key_g, nrow(pans))
  gg$index <- rep(pans$index, each = nrow(g))
  gg$profile <- rep(pans$profile, each = nrow(g))
  gg$panel <- factor(rep(as.character(pans$panel), each = nrow(g)),
                     levels = levels(d$panel))
  m <- match(paste(gg$.k, gg$index, gg$profile),
             paste(key_d, d$index, d$profile))
  keep <- setdiff(names(d), c(names(g), "index", "profile", "panel"))
  for (k in keep) gg[[k]] <- d[[k]][m]
  if (level == "region" && "country" %in% names(d) && !"country" %in% names(g))
    gg$country <- d$country[m]
  gg$.k <- NULL
  gg
}

.centre_subtitle <- function(sig, index, profile, change, nu, level) {
  if (change) return("Reference value: 0 (no change between profiles)")
  ct <- attr(sig, "centre_table")
  what <- switch(attr(sig, "centre"),
                 mean = paste0("mean of the ", nu, " ", .plural(level)),
                 weighted = paste0("population-weighted mean of the ", nu, " ",
                                   .plural(level)),
                 median = paste0("median of the ", nu, " ", .plural(level)),
                 baseline = paste0("baseline-profile mean of the ", nu, " ",
                                   .plural(level)))
  vals <- vapply(index, function(i) {
    v <- vapply(as.character(profile), function(pr)
      paste0(pr, " = ", formatC(ct$centre[ct$index == i &
                                            as.character(ct$year) == pr],
                                digits = 4, format = "fg")), "")
    paste0(.index_label(i), " ", paste(v, collapse = ", "))
  }, "")
  paste0("Centre line (", what, "): ", paste(vals, collapse = "; "))
}

.leaflet_map <- function(gd, index, profile, change, level) {
  if (!requireNamespace("leaflet", quietly = TRUE))
    stop("Package 'leaflet' is needed for interactive = TRUE.", call. = FALSE)
  if (length(index) > 1 || length(profile) > 1)
    stop("Interactive maps take one index and one profile.", call. = FALSE)
  gd <- sf::st_transform(gd, 4326)
  v <- gd$value
  pal <- if (change) {
    lim <- max(abs(v), na.rm = TRUE)
    if (!is.finite(lim) || lim == 0) lim <- 1
    leaflet::colorNumeric(c("#2166AC", "#F7F7F7", "#B2182B"),
                          domain = c(-lim, lim), na.color = "#CCCCCC")
  } else leaflet::colorNumeric("viridis", domain = range(v, na.rm = TRUE),
                               reverse = TRUE, na.color = "#CCCCCC")
  f <- function(z) formatC(z, digits = 4, format = "fg")
  nm <- if (level == "country") gd$country else
    paste0(gd$region, " (", gd$country, ")")
  q975 <- .tq(0.975, gd$df %||% Inf)
  ci <- ifelse(is.finite(gd$se), paste0("[", f(gd$value - q975 * gd$se),
                                        ", ", f(gd$value + q975 * gd$se),
                                        "]"), "n/a")
  pop <- paste0("<b>", htmlesc(nm), "</b><br/>",
                .index_label(index), if (change) " growth (%)" else
                  paste0(" ", profile), ": ", f(v), "<br/>95% CI: ", ci,
                "<br/>", if (change) "S3" else "S2", " flag: ",
                as.character(gd$flag),
                if (!change) paste0("<br/>Centre line: ", f(gd$centre)) else "")
  m <- leaflet::leaflet(gd)
  m <- leaflet::addProviderTiles(m, "CartoDB.Positron")
  m <- leaflet::addPolygons(m, fillColor = pal(v), fillOpacity = 0.8,
                            color = ifelse(gd$flag %in% "rule + calibrated",
                                           "#000000", "#555555"),
                            weight = ifelse(gd$flag %in% c(
                              "rule", "rule + calibrated"), 2.5, 0.5),
                            dashArray = ifelse(gd$flag %in% "rule", "4",
                                               NA),
                            popup = pop, label = nm)
  leaflet::addLegend(m, pal = pal, values = v, title = if (change)
    "Growth (%)" else .index_label(index), opacity = 0.8)
}

htmlesc <- function(s) {
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  gsub(">", "&gt;", s, fixed = TRUE)
}
