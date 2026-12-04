#' @importFrom ggplot2 .data
NULL

#' Dot and limit control chart of regional indices
#'
#' Draws the units of an [spc_signals()] object as a dot chart, sorted by
#' value within country: the centre line, 95% confidence bars from the
#' design-based standard errors (t quantile on the design degrees of freedom
#' of each unit, as [confint.spc_index_table()]), the probabilistic upper
#' limit of each unit
#' (centre line plus the one-sided margin of the S2* rule, before the
#' Benjamini-Hochberg adjustment) and colours for the flags. With
#' `profile = "change"` the growth rates are drawn against 0, with
#' delta-method confidence bars, S3/S3* flags and, as the probabilistic
#' limit, the one-sided margin of the S3* rule (on the change) expressed on
#' the growth scale of each unit.
#'
#' @param signals An [spc_signals()] object.
#' @param index Index name.
#' @param profile A year of `signals`, or `"change"`.
#' @return A `ggplot` object.
#' @seealso [spc_signals()], [plot_spc_map()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' sig <- spc_signals(spc_indices(p, indices = c("gini", "fgt0")))
#' plot_control_chart(sig, "fgt0", 2021)
#' plot_control_chart(sig, "gini", "change")
plot_control_chart <- function(signals, index, profile = NULL) {
  if (!inherits(signals, "spc_signals"))
    stop("'signals' must be an spc_signals object.", call. = FALSE)
  a <- attributes(signals)
  profile <- profile %||% a$years[length(a$years)]
  if (length(index) != 1 || length(profile) != 1)
    stop("Give one index and one profile.", call. = FALSE)
  d <- .map_data(signals, index, profile)
  change <- identical(as.character(profile), "change")
  di <- as.data.frame(signals)
  di <- di[di$index == index, , drop = FALSE]
  d$ucl <- if (!isTRUE(a$calibrated)) NA_real_ else if (change) {
    # the S3* margin z * SE(I_2 - I_1) on the growth scale of each unit, so
    # that a point lies above its tick exactly when p_S3 < alpha
    y <- a$years
    v1 <- di[[paste0("value_", y[1])]]
    v2 <- di[[paste0("value_", y[length(y)])]]
    den <- if (identical(a$growth, "midpoint")) (v1 + v2) / 200 else v1 / 100
    zq <- .tq(1 - a$alpha, di$change_df %||% Inf)
    ifelse(is.finite(den) & den > 0, zq * di$change_se / den, NA_real_)
  } else di[[paste0("ucl_", profile)]]
  # 95% intervals: t quantile on the design degrees of freedom of each unit
  # (normal when the table has none; see confint.spc_index_table())
  q975 <- .tq(0.975, d$df)
  d$lo <- d$value - q975 * d$se
  d$hi <- d$value + q975 * d$se
  rl <- if (change) "S3" else "S2"
  d$status <- factor(ifelse(d$flag == "rule + calibrated",
                            paste0(rl, " and ", rl, "*"),
                            ifelse(d$flag == "rule", paste0(rl, " only"),
                                   "no signal")),
                     levels = c("no signal", paste0(rl, " only"),
                                paste0(rl, " and ", rl, "*")))
  lab <- if (a$level == "country") d$country else d$region
  d$unit <- lab
  ord <- order(if ("country" %in% names(d) && a$level != "country")
    d$country else rep("", nrow(d)), d$value)
  d$unit <- factor(paste(d$country, lab, sep = "\r"),
                   levels = unique(paste(d$country, lab, sep = "\r")[ord]))
  d <- d[is.finite(d$value), , drop = FALSE]
  cl <- if (change) 0 else d$centre[1]
  pl <- ggplot2::ggplot(d, ggplot2::aes(x = .data$unit, y = .data$value)) +
    ggplot2::geom_hline(yintercept = cl, colour = "grey30")
  if (any(is.finite(d$se)))
    pl <- pl + ggplot2::geom_errorbar(
      data = d[is.finite(d$se), , drop = FALSE],
      ggplot2::aes(ymin = .data$lo, ymax = .data$hi), width = 0,
      colour = "grey55", linewidth = 0.3)
  if (any(is.finite(d$ucl)))
    pl <- pl + ggplot2::geom_point(
      data = d[is.finite(d$ucl), , drop = FALSE],
      ggplot2::aes(y = .data$ucl), shape = 95, size = 3, colour = "#B2182B")
  pl <- pl + ggplot2::geom_point(ggplot2::aes(colour = .data$status),
                                 size = 1.6) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c("grey45", "#E69F00", "#D55E00"),
                               levels(d$status)),
      drop = FALSE, name = NULL) +
    ggplot2::scale_x_discrete(labels = function(z) sub("^.*\r", "", z)) +
    ggplot2::labs(
      title = paste0(.index_label(index), if (change) " growth (%)" else
        paste0(", ", profile), ": control chart"),
      subtitle = paste0(if (change) "Reference 0" else
        paste0("Centre line ", formatC(cl, digits = 4, format = "fg")),
        "; bars: 95% CI; red ticks: probabilistic limit (alpha = ",
        a$alpha, ")"),
      x = NULL, y = if (change) "Growth (%)" else .index_label(index)) +
    ggplot2::theme_minimal(base_size = 8) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90,
                                                        hjust = 1,
                                                        vjust = 0.5),
                   legend.position = "bottom",
                   panel.grid.major.x = ggplot2::element_blank())
  if (a$level != "country" && "country" %in% names(d))
    pl <- pl + ggplot2::facet_grid(~country, scales = "free_x",
                                   space = "free_x")
  pl
}

#' Funnel plot
#'
#' Draws the units of a [spc_limits_funnel()] result against their effective
#' sample size, with the funnel limits of each multiplier and the centre
#' line.
#'
#' @param x An `spc_funnel` from [spc_limits_funnel()], or an
#'   `spc_index_table` / [spc_signals()] object (then `index` and
#'   `profile` are passed to [spc_limits_funnel()]).
#' @param index,profile Index and profile when `x` is not an `spc_funnel`.
#' @param labels Label the units outside the widest funnel.
#' @param ... Further arguments to [spc_limits_funnel()].
#' @return A `ggplot` object.
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, indices = "fgt0")
#' plot_funnel(tab, "fgt0", 2021)
plot_funnel <- function(x, index = NULL, profile = NULL, labels = TRUE,
                        ...) {
  f <- if (inherits(x, "spc_funnel")) x else
    spc_limits_funnel(x, index, profile, ...)
  a <- attributes(f)
  d <- as.data.frame(f)
  d <- d[is.finite(d$value) & is.finite(d$n_eff), , drop = FALSE]
  cv <- a$curve
  cv$limit <- factor(paste0("z = ", cv$z), levels = paste0("z = ", a$z))
  d$outside <- factor(d$outside, levels = c("within", "high", "low"))
  pl <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = a$centre, colour = "grey30") +
    ggplot2::geom_line(data = cv, ggplot2::aes(x = .data$n_eff,
                                               y = .data$upper,
                                               linetype = .data$limit),
                       colour = "#B2182B") +
    ggplot2::geom_line(data = cv, ggplot2::aes(x = .data$n_eff,
                                               y = .data$lower,
                                               linetype = .data$limit),
                       colour = "#2166AC") +
    ggplot2::geom_point(data = d, ggplot2::aes(x = .data$n_eff,
                                               y = .data$value,
                                               colour = .data$outside),
                        size = 1.6) +
    ggplot2::scale_colour_manual(values = c(within = "grey45",
                                            high = "#D55E00",
                                            low = "#0072B2"),
                                 drop = FALSE, name = NULL) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(title = paste0(.index_label(a$index), ", ", a$profile,
                                 ": funnel plot"),
                  subtitle = paste0("Centre line ",
                                    formatC(a$centre, digits = 4,
                                            format = "fg"),
                                    if (isTRUE(a$has_se))
                                      "; design-based standard errors" else
                                        "; dispersion from the units"),
                  x = "Effective sample size (log scale)",
                  y = .index_label(a$index), linetype = "Limits") +
    ggplot2::theme_minimal(base_size = 9)
  if (labels) {
    lo <- d[d$outside %in% c("high", "low"), , drop = FALSE]
    if (nrow(lo)) {
      lo$label <- if ("region" %in% names(lo)) lo$region else lo$country
      pl <- pl + ggplot2::geom_text(data = lo,
                                    ggplot2::aes(x = .data$n_eff,
                                                 y = .data$value,
                                                 label = .data$label),
                                    size = 2.2, vjust = -0.7)
    }
  }
  pl
}

#' Plot a register of flagged regions
#'
#' Tile chart of an [spc_register()]: one row per flagged unit (ordered by
#' priority), one column per chart (index and rule), coloured by rule, with
#' the within-chart rank printed in each tile.
#'
#' @param register An [spc_register()] object.
#' @return A `ggplot` object.
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
#' plot_register(spc_register(sig, top_n = 3))
plot_register <- function(register) {
  if (!inherits(register, "spc_register"))
    stop("'register' must be an spc_register object.", call. = FALSE)
  a <- attributes(register)
  e <- a$entries
  r <- as.data.frame(register)
  key_r <- .unit_key(r, a$group_cols)
  key_e <- .unit_key(e, a$group_cols)
  lab <- function(d) if ("region" %in% names(d))
    paste0(d$region, " (", d$country, ")") else d$country
  e$unit <- factor(lab(e), levels = rev(unique(lab(r))))
  e$priority <- r$priority[match(key_e, key_r)]
  e$chart <- paste0(.index_label(e$index), "\n",
                    ifelse(e$rule == "S2", paste("S2", e$profile), "S3"))
  e$chart <- factor(e$chart, levels = unique(e$chart[order(
    match(e$index, unique(e$index)), e$rule, e$profile)]))
  e$rule_type <- paste(e$rule, e$type)
  ggplot2::ggplot(e, ggplot2::aes(x = .data$chart, y = .data$unit)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$rule_type),
                       colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data$rank), size = 2.2) +
    ggplot2::scale_fill_manual(values = c("S2 inequality" = "#56B4E9",
                                          "S3 inequality" = "#0072B2",
                                          "S2 poverty" = "#E69F00",
                                          "S3 poverty" = "#D55E00"),
                               name = "Rule") +
    ggplot2::labs(title = paste0("Register of flagged ", .plural(a$level),
                                 if (isTRUE(a$legacy)) " (legacy)" else ""),
                  subtitle = "Ordered by priority; numbers: rank within chart",
                  x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 8) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45,
                                                        hjust = 1))
}
