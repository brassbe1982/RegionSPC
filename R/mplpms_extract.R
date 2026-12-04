# Extractors for fitted MPLPMS models: regional effects, regional
# parameters, percentage effects, smooth functions and maps.

.gjrm_of <- function(fit) {
  if (inherits(fit, "mplpms")) fit$fit else fit
}

# names of the equations of a gjrm fit, in GJRM's order: mu1, mu2, the
# scale equations, the shape equations of three-parameter margins (nu1,
# nu2), then the copula dependence (theta) last
.eq_params <- function(f) {
  ne <- length(f$formula)
  if (!ne) ne <- sum(vapply(1:9, function(k)
    !is.null(f[[paste0("X", k, ".d2")]]), logical(1)))
  nu <- f$margins[1:2] %in% f$VC$m3
  lab <- c("mu1", "mu2", "sigma1", "sigma2", if (nu[1]) "nu1",
           if (nu[2]) "nu2", "theta")
  if (length(lab) != ne)
    lab <- c("mu1", "mu2", if (ne > 3) paste0("eq", 3:(ne - 1)), "theta")
  lab[seq_len(ne)]
}

# column offsets of the equations in the full coefficient vector
.eq_offsets <- function(f) {
  pa <- .eq_params(f)
  d2 <- vapply(seq_along(pa), function(k)
    as.numeric(f[[paste0("X", k, ".d2")]] %||% 0), numeric(1))
  stats::setNames(c(0, cumsum(d2))[seq_along(pa)], pa)
}

.eq_gam <- function(f, k) f[[paste0("gam", k)]]

# find a smooth by its variable name (never by position: finding A9)
.find_smooth <- function(g, var) {
  if (is.null(g)) return(NULL)
  for (s in g$smooth) if (identical(s$term, var) && s$dim == 1) return(s)
  NULL
}

.smooth_levels <- function(sm) {
  if (!is.null(sm$knots) && is.factor(sm$knots)) return(levels(sm$knots))
  if (!is.null(sm$xt$nb)) return(names(sm$xt$nb))
  NULL
}

# estimate and SE of a smooth at newdata (rows of L %*% beta)
.smooth_at <- function(f, k, sm, newdata) {
  off <- .eq_offsets(f)[k]
  L <- mgcv::PredictMat(sm, newdata)
  idx <- off + sm$first.para:sm$last.para
  b <- f$coefficients[idx]
  V <- f$Vb[idx, idx, drop = FALSE]
  est <- as.numeric(L %*% b)
  se <- sqrt(pmax(rowSums((L %*% V) * L), 0))
  data.frame(estimate = est, se = se)
}

#' Regional results of the MPLPMS
#'
#' Extracts the region-level results of a fitted [mplpms()] model:
#'
#' * `effects`: the spatial (MRF, or region random) effect of every region
#'   in each equation that has one (`mu1`, `mu2`, `sigma1`, `sigma2`,
#'   `theta`; with three-parameter margins also `nu1`, `nu2`, the
#'   dependence equation being the last one, as in GJRM), with standard
#'   errors and intervals (Figs 22 to 26 of the
#'   companion article). Effects are on the scale of the linear predictor:
#'   log mean consumption for `mu1`/`mu2`, log scale for `sigma1`/`sigma2`
#'   and the copula link (atanh for the Gaussian copula) for `theta`. Each
#'   region's effect is computed from the smooth term found **by name**
#'   (`s(region_id)`) and evaluated at the region **by name**, never by
#'   position, so a permuted factor or neighbour list cannot mislabel the
#'   map (the lesson of audit finding A9).
#' * `totals`: the **identified** regional quantities of each equation
#'   with a region effect: `total`, the regional total (country random
#'   effect + MRF effect, i.e. the region's full departure from the
#'   parametric part), and `within`, the within-country MRF contrast (the
#'   region's MRF effect minus the unweighted mean MRF effect of the
#'   regions of its country), each with standard error and interval from
#'   the joint posterior covariance. With normalised weights the split
#'   between the country random effect and the MRF is only weakly
#'   identified (the two terms trade off against each other), so the raw
#'   MRF effects in `effects` can move a lot while `total` and `within`
#'   do not; [plot_mplpms_map()] therefore maps `total` by default. When
#'   the equation has no country random effect, `total` equals the MRF
#'   effect.
#' * `parameters`: the survey-weighted average of the fitted household
#'   parameters in each region: `mu1`, `mu2` (linear predictors),
#'   `sigma1`, `sigma2`, `theta` and Kendall's `tau` (Figs 27 to 29). The
#'   column `sigma1_legacy` (`sqrt(pi^2 sigma / 3)`) is the transform shown
#'   in the published maps.
#' * `percent`: parametric coefficients of the two mean equations
#'   (`estimate`, `se`, `z`, `p_value`) and, for every term but the
#'   intercept, the percentage effect `100 (exp(b) - 1)` with its interval
#'   (the "% higher" statements of Table 8). The intercept is a log level,
#'   not a contrast, so its `percent`, `percent_lower` and `percent_upper`
#'   are `NA`; the print method says so.
#'
#' @param fit An `mplpms` object.
#' @param geometry Optional `sf` layer with a column matching the region
#'   identifier (default [bloc_geometry()] for WAEMU fits); stored for
#'   [plot_mplpms_map()].
#' @param by `"region"` or `c("region", "year")` for the averaged
#'   parameters.
#' @param level Interval level.
#' @return An object of class `mplpms_regional`: a list with `effects`
#'   (raw MRF effects), `totals` (regional totals and within-country
#'   contrasts), `parameters`, `percent`, `geometry`, `region` (identifier column) and
#'   `settings`.
#' @seealso [plot_mplpms_map()], [mplpms_smooths()], [mplpms_probs()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
#'   f <- mplpms_formula(sim$data, mean_covariates = "x1",
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   fit <- mplpms(sim$data, formula = f)
#'   reg <- mplpms_regional(fit, geometry = sim$geometry)
#'   reg
#'   head(reg$effects)
#'   head(reg$totals)
#'   reg$parameters[, c("region_id", "sigma1", "sigma2", "tau")]
#' }
#' }
mplpms_regional <- function(fit, geometry = NULL, by = "region",
                            level = 0.95) {
  .need_gjrm()
  stopifnot(inherits(fit, "mplpms"))
  f <- fit$fit
  reg <- fit$settings$region
  z <- stats::qnorm(1 - (1 - level) / 2)
  # 1. MRF effects by name
  pa <- .eq_params(f)
  eff <- list()
  for (k in seq_along(pa)) {
    g <- .eq_gam(f, k)
    sm <- .find_smooth(g, reg)
    if (is.null(sm)) next
    lev <- .smooth_levels(sm) %||% levels(g$model[[reg]])
    nd <- data.frame(factor(lev, levels = lev))
    names(nd) <- reg
    e <- .smooth_at(f, k, sm, nd)
    eff[[k]] <- data.frame(parameter = pa[k], region_id = lev,
                           e, lower = e$estimate - z * e$se,
                           upper = e$estimate + z * e$se,
                           stringsAsFactors = FALSE)
  }
  eff <- do.call(rbind, eff)
  fr <- fit$frame
  names_map <- NULL
  if ("region" %in% names(fr) && reg != "region") {
    names_map <- unique(data.frame(region_id = as.character(fr[[reg]]),
                                   region_name = fr$region,
                                   stringsAsFactors = FALSE))
    names_map <- names_map[!duplicated(names_map$region_id), ]
  }
  if (!is.null(eff) && !is.null(names_map))
    eff$region_name <- names_map$region_name[match(eff$region_id,
                                                   names_map$region_id)]
  # 2. weighted regional averages of the fitted parameters
  hh <- data.frame(region_id = as.character(fr[[reg]]), w = fr$weight,
                   mu1 = as.numeric(f$eta1), mu2 = as.numeric(f$eta2),
                   sigma1 = as.numeric(f$sigma1 %||% f$sigma21),
                   sigma2 = as.numeric(f$sigma2 %||% f$sigma22),
                   theta = as.numeric(f$theta), stringsAsFactors = FALSE)
  if (length(hh$sigma1) != nrow(hh)) hh$sigma1 <- rep(hh$sigma1, nrow(hh))
  if (length(hh$sigma2) != nrow(hh)) hh$sigma2 <- rep(hh$sigma2, nrow(hh))
  hh$tau <- .tau_of(f, hh$theta)
  keys <- "region_id"
  if ("year" %in% by && "year" %in% names(fr)) {
    hh$year <- fr$year
    keys <- c(keys, "year")
  }
  grp <- interaction(hh[keys], drop = TRUE, lex.order = TRUE)
  vals <- c("mu1", "mu2", "sigma1", "sigma2", "theta", "tau")
  par <- do.call(rbind, lapply(split(seq_len(nrow(hh)), grp), function(i) {
    w <- hh$w[i]
    out <- hh[i[1], keys, drop = FALSE]
    out$n <- length(i)
    out$weight <- sum(w)
    for (v in vals) out[[v]] <- sum(hh[[v]][i] * w) / sum(w)
    out
  }))
  par$sigma1_legacy <- sqrt(pi^2 * par$sigma1 / 3)
  par$sigma2_legacy <- sqrt(pi^2 * par$sigma2 / 3)
  if (!is.null(names_map))
    par$region_name <- names_map$region_name[match(par$region_id,
                                                   names_map$region_id)]
  rownames(par) <- NULL
  # 3. identified regional quantities: total (country + MRF) and the
  # within-country MRF contrast
  tot <- .regional_totals(fit, z)
  if (!is.null(tot) && !is.null(names_map))
    tot$region_name <- names_map$region_name[match(tot$region_id,
                                                   names_map$region_id)]
  # 4. percentage effects of the parametric terms of the mean equations
  pct <- .percent_effects(f, z)
  if (is.null(geometry) && isTRUE(fit$settings$adjacency %in% c("nb", "polys"))
      && setequal(eff$region_id, as.character(bloc_geometry()$region_id)))
    geometry <- bloc_geometry()
  structure(list(effects = eff, totals = tot, parameters = par,
                 percent = pct, geometry = geometry, region = reg,
                 settings = fit$settings),
            class = "mplpms_regional")
}

# Regional total (country random effect + MRF effect) and within-country
# MRF contrast (MRF effect minus the unweighted mean MRF effect of the
# regions of the same country), with standard errors from the joint
# posterior covariance of the two smooths. Both are identified even when
# the split between the country effect and the MRF is not.
.regional_totals <- function(fit, z = stats::qnorm(0.975)) {
  f <- fit$fit
  reg <- fit$settings$region
  cty <- fit$settings$country %||% "country"
  fr <- fit$frame
  pa <- .eq_params(f)
  off <- .eq_offsets(f)
  rc <- NULL
  if (!is.null(fr) && all(c(reg, cty) %in% names(fr))) {
    rc <- unique(data.frame(region_id = as.character(fr[[reg]]),
                            country = as.character(fr[[cty]]),
                            stringsAsFactors = FALSE))
    rc <- rc[!duplicated(rc$region_id), ]
  }
  out <- list()
  for (k in seq_along(pa)) {
    g <- .eq_gam(f, k)
    sm <- .find_smooth(g, reg)
    if (is.null(sm)) next
    lev <- .smooth_levels(sm) %||% levels(g$model[[reg]])
    nd <- data.frame(factor(lev, levels = lev))
    names(nd) <- reg
    Lr <- mgcv::PredictMat(sm, nd)
    ir <- off[k] + sm$first.para:sm$last.para
    cc <- if (is.null(rc)) rep(NA_character_, length(lev)) else
      rc$country[match(lev, rc$region_id)]
    # total: add the country random effect when the equation has one
    smc <- .find_smooth(g, cty)
    A <- matrix(0, length(lev), length(f$coefficients))
    A[, ir] <- Lr
    if (!is.null(smc)) {
      clev <- if (is.factor(g$model[[cty]])) levels(g$model[[cty]]) else
        sort(unique(as.character(g$model[[cty]])))
      ok <- !is.na(cc) & cc %in% clev
      if (any(ok)) {
        ndc <- data.frame(factor(cc[ok], levels = clev))
        names(ndc) <- cty
        ic <- off[k] + smc$first.para:smc$last.para
        A[ok, ic] <- mgcv::PredictMat(smc, ndc)
      }
      A[!ok, ] <- NA
    }
    # within-country contrast of the MRF effect
    W <- matrix(0, length(lev), length(f$coefficients))
    W[, ir] <- Lr
    for (cn in unique(cc[!is.na(cc)])) {
      j <- which(cc %in% cn)
      W[j, ir] <- sweep(Lr[j, , drop = FALSE], 2,
                        colMeans(Lr[j, , drop = FALSE]))
    }
    if (any(is.na(cc))) W[is.na(cc), ] <- NA
    est_se <- function(M) {
      ok <- stats::complete.cases(M)
      e <- s <- rep(NA_real_, nrow(M))
      if (any(ok)) {
        Mo <- M[ok, , drop = FALSE]
        e[ok] <- as.numeric(Mo %*% f$coefficients)
        s[ok] <- sqrt(pmax(rowSums((Mo %*% f$Vb) * Mo), 0))
      }
      list(e = e, s = s)
    }
    t1 <- est_se(A)
    t2 <- est_se(W)
    out[[k]] <- data.frame(parameter = pa[k], region_id = lev, country = cc,
                           total = t1$e, total_se = t1$s,
                           total_lower = t1$e - z * t1$s,
                           total_upper = t1$e + z * t1$s,
                           within = t2$e, within_se = t2$s,
                           within_lower = t2$e - z * t2$s,
                           within_upper = t2$e + z * t2$s,
                           country_re = !is.null(smc),
                           stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, out)
  if (!is.null(out)) rownames(out) <- NULL
  out
}

.percent_effects <- function(f, z = stats::qnorm(0.975)) {
  off <- .eq_offsets(f)
  out <- list()
  for (k in 1:2) {
    g <- .eq_gam(f, k)
    if (is.null(g)) next
    np <- g$nsdf
    if (!np) next
    idx <- off[k] + seq_len(np)
    b <- f$coefficients[idx]
    se <- sqrt(diag(f$Vb)[idx])
    tm <- names(g$coefficients)[seq_len(np)]
    # 100 (exp(b) - 1) is a percentage effect only for a contrast: the
    # intercept is a log level (about 13 for consumption in CFA francs,
    # i.e. "4e7 %"), so its percentages are NA
    pct <- function(v) ifelse(.is_intercept(tm), NA_real_, 100 * (exp(v) - 1))
    out[[k]] <- data.frame(parameter = names(off)[k],
                           term = tm,
                           estimate = as.numeric(b), se = se,
                           z = as.numeric(b) / se,
                           p_value = 2 * stats::pnorm(-abs(as.numeric(b) / se)),
                           percent = pct(as.numeric(b)),
                           percent_lower = pct(as.numeric(b) - z * se),
                           percent_upper = pct(as.numeric(b) + z * se),
                           stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' @export
print.mplpms_regional <- function(x, ...) {
  rng <- function(v) paste(signif(range(v, na.rm = TRUE), 3),
                           collapse = " to ")
  .catw("<mplpms_regional> ", .nn(length(unique(x$effects$region_id)),
                                  "region"), "\n",
        "  effects for ", paste(unique(x$effects$parameter),
                                collapse = ", "), "\n")
  p <- x$parameters
  if (!is.null(p))
    .catw("  regional tau: ", rng(p$tau), "\n",
          "  regional sigma1: ", rng(p$sigma1), "; sigma2: ",
          rng(p$sigma2), "\n")
  pc <- x$percent
  if (is.data.frame(pc) && nrow(pc) && any(.is_intercept(pc$term)) &&
      all(is.na(pc$percent[.is_intercept(pc$term)])))
    .catw("  percent effects: intercepts are NA (not a percentage effect)\n")
  invisible(x)
}

.is_intercept <- function(term) term %in% "(Intercept)"

#' Smooth functions of the MPLPMS: age and country effects
#'
#' Returns the estimated smooth of household-head age in the two mean
#' equations and the country random effects of all five equations, with
#' pointwise intervals, as data and as `ggplot2` figures (Fig 21 of the
#' companion article). Terms are found by name.
#'
#' @param fit An `mplpms` object.
#' @param age Name of the age covariate.
#' @param country Name of the country column.
#' @param n_grid Number of age values.
#' @param level Interval level.
#' @return A list of class `mplpms_smooths` with data frames `age` and
#'   `country` and, when `ggplot2` is installed, the figures `age_plot` and
#'   `country_plot`.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
#'   # the simulated data have no age: smooth the covariate x1 instead
#'   f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
#'                       disp_covariates = character(), xt = sim$adjacency,
#'                       age = "x1")
#'   sm <- mplpms_smooths(mplpms(sim$data, formula = f), age = "x1")
#'   sm
#'   head(sm$country)
#' }
#' }
mplpms_smooths <- function(fit, age = "hage", country = NULL, n_grid = 100,
                           level = 0.95) {
  .need_gjrm()
  stopifnot(inherits(fit, "mplpms"))
  f <- fit$fit
  country <- country %||% fit$settings$country
  z <- stats::qnorm(1 - (1 - level) / 2)
  ag <- list()
  for (k in 1:2) {
    sm <- .find_smooth(.eq_gam(f, k), age)
    if (is.null(sm)) next
    x <- .eq_gam(f, k)$model[[age]]
    grid <- seq(min(x), max(x), length.out = n_grid)
    nd <- stats::setNames(data.frame(grid), age)
    e <- .smooth_at(f, k, sm, nd)
    ag[[k]] <- data.frame(parameter = .eq_params(f)[k], age = grid, e,
                          lower = e$estimate - z * e$se,
                          upper = e$estimate + z * e$se)
  }
  ag <- do.call(rbind, ag)
  ce <- list()
  pa <- .eq_params(f)
  for (k in seq_along(pa)) {
    sm <- .find_smooth(.eq_gam(f, k), country)
    if (is.null(sm)) next
    lev <- levels(.eq_gam(f, k)$model[[country]])
    nd <- stats::setNames(data.frame(factor(lev, levels = lev)), country)
    e <- .smooth_at(f, k, sm, nd)
    ce[[k]] <- data.frame(parameter = pa[k], country = lev, e,
                          lower = e$estimate - z * e$se,
                          upper = e$estimate + z * e$se,
                          stringsAsFactors = FALSE)
  }
  ce <- do.call(rbind, ce)
  out <- list(age = ag, country = ce)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    if (!is.null(ag))
      out$age_plot <- ggplot2::ggplot(ag, ggplot2::aes(
        x = .data$age, y = .data$estimate)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lower,
                                          ymax = .data$upper),
                             fill = "grey80") +
        ggplot2::geom_line() +
        ggplot2::facet_wrap(~ parameter, scales = "free_y",
                            labeller = ggplot2::as_labeller(
                              c(mu1 = "log food (mu1)",
                                mu2 = "log non-food (mu2)"))) +
        ggplot2::labs(x = "Age of household head", y = "s(age)") +
        ggplot2::theme_minimal()
    if (!is.null(ce))
      out$country_plot <- ggplot2::ggplot(ce, ggplot2::aes(
        x = .data$country, y = .data$estimate)) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
        ggplot2::geom_pointrange(ggplot2::aes(ymin = .data$lower,
                                              ymax = .data$upper)) +
        ggplot2::facet_wrap(~ parameter, scales = "free_y") +
        ggplot2::labs(x = NULL, y = "Country random effect") +
        ggplot2::theme_minimal()
  }
  class(out) <- "mplpms_smooths"
  out
}

#' @export
print.mplpms_smooths <- function(x, ...) {
  .catw("<mplpms_smooths>\n",
        "  age smooth in ",
        if (is.null(x$age)) "no equation" else
          paste(unique(x$age$parameter), collapse = ", "), "\n",
        "  country effects in ",
        if (is.null(x$country)) "no equation" else
          paste(unique(x$country$parameter), collapse = ", "), "\n")
  invisible(x)
}

#' Map regional MPLPMS results
#'
#' Choropleth (ggplot2) of a regional MPLPMS quantity: a fitted parameter
#' averaged by region (`"tau"`, `"theta"`, `"sigma1"`, `"sigma2"`,
#' `"mu1"`, `"mu2"`, `"sigma1_legacy"`, `"sigma2_legacy"`), a spatial
#' effect (`"effect_mu1"`, ..., `"effect_theta"`), or, for an
#' [mplpms_probs()] result, `"p_joint"`, `"p_indep"` or `"ratio"`.
#' Regions are joined to the geometry by identifier.
#'
#' For a spatial effect, `effect` chooses what is mapped: `"total"`
#' (default; country random effect + MRF effect), `"within"` (the MRF
#' effect relative to the mean of the regions of the same country) or
#' `"mrf"` (the raw MRF term). The first two are identified; the raw MRF
#' term is not well identified separately from the country effect when the
#' model has both (see [mplpms_regional()]). Objects saved before the
#' `totals` element existed fall back to the raw MRF term with a message.
#'
#' @param regional An `mplpms_regional` or `mplpms_probs` object.
#' @param param Quantity to map.
#' @param geometry `sf` layer (default: the one stored in `regional`, else
#'   [bloc_geometry()]).
#' @param id Identifier column of `geometry`.
#' @param year For results by region and year, the year to map.
#' @param effect For `param = "effect_*"`: `"total"` (default),
#'   `"within"` or `"mrf"`.
#' @param title Plot title.
#' @param palette A `ggplot2::scale_fill_viridis_c()` option.
#' @return A `ggplot` object.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
#'   f <- mplpms_formula(sim$data, mean_covariates = "x1",
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   fit <- mplpms(sim$data, formula = f)
#'   reg <- mplpms_regional(fit, geometry = sim$geometry)
#'   plot_mplpms_map(reg, "tau")
#'   plot_mplpms_map(reg, "effect_mu1")              # regional total
#'   plot_mplpms_map(reg, "effect_mu1", effect = "mrf")
#'   plot_mplpms_map(mplpms_probs(fit), "p_joint", geometry = sim$geometry)
#' }
#' }
plot_mplpms_map <- function(regional, param = "tau", geometry = NULL,
                            id = "region_id", year = NULL,
                            effect = c("total", "within", "mrf"),
                            title = NULL, palette = "viridis") {
  effect <- match.arg(effect)
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Package 'ggplot2' is needed for plot_mplpms_map().", call. = FALSE)
  if (inherits(regional, "mplpms_probs")) {
    tab <- regional$regional
  } else if (inherits(regional, "mplpms_regional")) {
    if (grepl("^effect_", param)) {
      p <- sub("^effect_", "", param)
      if (effect != "mrf" && is.null(regional$totals)) {
        message("No regional totals stored (older object): mapping the raw ",
                "MRF effect.")
        effect <- "mrf"
      }
      if (effect == "mrf") {
        tab <- regional$effects[regional$effects$parameter == p, ]
        names(tab)[names(tab) == "estimate"] <- param
      } else {
        tab <- regional$totals[regional$totals$parameter == p, ]
        tab[[param]] <- tab[[effect]]
      }
    } else tab <- regional$parameters
  } else stop("'regional' must come from mplpms_regional() or ",
              "mplpms_probs().", call. = FALSE)
  if (!param %in% names(tab))
    stop("Unknown 'param': ", param, call. = FALSE)
  if (!is.null(year) && "year" %in% names(tab)) tab <- tab[tab$year == year, ]
  if ("year" %in% names(tab) && anyDuplicated(tab$region_id))
    stop("Results are by region and year: choose 'year'.", call. = FALSE)
  geometry <- geometry %||% regional$geometry %||% bloc_geometry()
  key <- as.character(geometry[[id]])
  geometry$.value <- tab[[param]][match(key, as.character(tab$region_id))]
  ggplot2::ggplot(geometry) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$.value), colour = "grey30",
                     linewidth = 0.15) +
    ggplot2::scale_fill_viridis_c(option = palette, name = param,
                                  na.value = "grey90") +
    ggplot2::labs(title = title) +
    ggplot2::theme_void()
}

utils::globalVariables(".data")
