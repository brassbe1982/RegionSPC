#' Weighted Lorenz curves
#'
#' Lorenz curves of per-capita welfare by group (survey year by default),
#' with survey weights.
#'
#' @param profile An [as_profile()] object.
#' @param by Grouping column(s) of the profile, e.g. `"year"` (default) or
#'   `"country"`; several columns are combined.
#' @param weights Use survey weights (`weight`, times `hhsize` when
#'   `unit = "person"`); `FALSE` gives unweighted curves.
#' @param welfare Welfare column; `NULL` uses `total / hhsize`.
#' @param unit `"person"` or `"household"`.
#' @param n_points Number of points kept per curve.
#' @return A `ggplot` object; the curve data (with the Gini of each group)
#'   are in its `data`.
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' plot_lorenz(p)
#' plot_lorenz(p, by = "country")
plot_lorenz <- function(profile, by = "year", weights = TRUE, welfare = NULL,
                        unit = c("person", "household"), n_points = 200) {
  unit <- match.arg(unit)
  p <- as.data.frame(profile)
  if (!all(by %in% names(p)))
    stop("Column(s) not in the profile: ",
         paste(setdiff(by, names(p)), collapse = ", "), call. = FALSE)
  x <- if (is.null(welfare)) p$total / p$hhsize else as.numeric(p[[welfare]])
  w <- if (weights) p$weight else rep(1, nrow(p))
  if (unit == "person") w <- w * p$hhsize
  grp <- do.call(paste, c(lapply(by, function(b) as.character(p[[b]])),
                          sep = " / "))
  ok <- is.finite(x) & is.finite(w) & w > 0
  pr <- seq(0, 1, length.out = n_points)
  d <- do.call(rbind, lapply(sort(unique(grp[ok])), function(gk) {
    s <- ok & grp == gk
    o <- order(x[s])
    xx <- x[s][o]; ww <- w[s][o]
    cp <- c(0, cumsum(ww) / sum(ww))
    cl <- c(0, cumsum(ww * xx) / sum(ww * xx))
    gi <- gini_index(xx, ww)
    data.frame(group = gk, p = pr,
               L = stats::approx(cp, cl, xout = pr, ties = "ordered")$y,
               gini = gi, stringsAsFactors = FALSE)
  }))
  d$label <- paste0(d$group, " (Gini ", formatC(d$gini, digits = 3,
                                                format = "f"), ")")
  ggplot2::ggplot(d, ggplot2::aes(x = .data$p, y = .data$L,
                                  colour = .data$label)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, colour = "grey50",
                         linetype = "dashed") +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::scale_colour_viridis_d(end = 0.9, name = NULL) +
    ggplot2::coord_equal() +
    ggplot2::labs(title = "Lorenz curves of per-capita consumption",
                  subtitle = paste0(if (weights) "Weighted" else "Unweighted",
                                    ", by ", paste(by, collapse = " x "),
                                    " (", unit, "s)"),
                  x = "Cumulative population share",
                  y = "Cumulative consumption share") +
    ggplot2::theme_minimal(base_size = 9)
}

#' Histograms of household per-capita expenditure (Figure 3)
#'
#' Histograms of per-capita food and non-food expenditure, in levels and,
#' with `log = TRUE`, in logs, as in Figure 3 of the companion article.
#'
#' @param profile An [as_profile()] object.
#' @param vars Expenditure columns of the profile; default `"food"` and
#'   `"nonfood"`.
#' @param log Add the panels of the logged values (non-positive values are
#'   left out of the log panels).
#' @param per_capita Divide by household size.
#' @param bins Number of histogram bins.
#' @param weights Weight the histograms by the survey weights.
#' @return A `ggplot` object.
#' @export
#' @examples
#' plot_profile_hist(as_profile(waemu_synthetic))
plot_profile_hist <- function(profile, vars = c("food", "nonfood"),
                              log = TRUE, per_capita = TRUE, bins = 50,
                              weights = FALSE) {
  p <- as.data.frame(profile)
  if (!all(vars %in% names(p)))
    stop("Column(s) not in the profile: ",
         paste(setdiff(vars, names(p)), collapse = ", "), call. = FALSE)
  lab <- c(food = "Food", nonfood = "Non-food", total = "Total")
  d <- do.call(rbind, lapply(vars, function(v) {
    x <- as.numeric(p[[v]])
    if (per_capita) x <- x / p$hhsize
    w <- if (weights) p$weight else rep(1, nrow(p))
    nm <- if (v %in% names(lab)) lab[[v]] else v
    out <- data.frame(var = nm, scale = "level", x = x, w = w)
    if (log) out <- rbind(out, data.frame(var = nm, scale = "log",
                                          x = ifelse(x > 0, base::log(
                                            pmax(x, 1e-300)), NA_real_),
                                          w = w))
    out
  }))
  d <- d[is.finite(d$x) & is.finite(d$w), , drop = FALSE]
  d$panel <- factor(paste0(d$var, if (per_capita) " per capita" else "",
                           ifelse(d$scale == "log", " (log)", "")),
                    levels = unique(paste0(d$var, if (per_capita)
                      " per capita" else "",
                      ifelse(d$scale == "log", " (log)", ""))))
  ggplot2::ggplot(d, ggplot2::aes(x = .data$x, weight = .data$w)) +
    ggplot2::geom_histogram(bins = bins, fill = "#21908C", colour = "white",
                            linewidth = 0.1) +
    ggplot2::facet_wrap(~panel, scales = "free", ncol = length(vars)) +
    ggplot2::labs(title = "Household expenditure distributions",
                  subtitle = paste0(if (weights) "Weighted" else "Unweighted",
                                    "; CFA francs", if (log)
                                      " (levels and logs)" else ""),
                  x = NULL, y = "Count") +
    ggplot2::theme_minimal(base_size = 9)
}
