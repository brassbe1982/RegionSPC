# Layer 9, Section 5.3 of the companion article: dependence allowed to
# change by region between profiles, and the test of whether it rose more
# where poverty rose.

.mplpms_light_mean <- c("year", "wave", "Residency", "hgender2", "hage",
                        "heduc2", "hhsize")
.mplpms_light_disp <- c("year", "wave", "Residency")

# linear predictor of equation k for the rows of L (a list of named
# coefficient weights: parametric names or smooth contributions)
.lp_contrast <- function(f, k, param = NULL, smooths = list()) {
  off <- .eq_offsets(f)[k]
  g <- .eq_gam(f, k)
  L <- numeric(length(f$coefficients))
  if (length(param)) {
    nm <- names(g$coefficients)[seq_len(g$nsdf)]
    for (p in names(param)) {
      j <- match(p, nm)
      if (is.na(j)) stop("Coefficient '", p, "' not found in equation ", k,
                         ".", call. = FALSE)
      L[off + j] <- L[off + j] + param[[p]]
    }
  }
  for (s in smooths) {
    sm <- .find_smooth(g, s$var)
    if (is.null(sm)) stop("Smooth of '", s$var, "' not found in equation ",
                          k, ".", call. = FALSE)
    lev <- .smooth_levels(sm) %||% levels(g$model[[s$var]])
    nd <- stats::setNames(data.frame(factor(s$level, levels = lev)), s$var)
    Lm <- mgcv::PredictMat(sm, nd)
    idx <- off + sm$first.para:sm$last.para
    L[idx] <- L[idx] + s$sign * as.numeric(Lm[1, ])
  }
  est <- sum(L * f$coefficients)
  se <- sqrt(max(as.numeric(t(L) %*% f$Vb %*% L), 0))
  c(estimate = est, se = se)
}

# Phase I changes of one index by region id
.phase1_change <- function(phase1, index, profile, region) {
  if (is.null(phase1)) return(NULL)
  d <- as.data.frame(phase1)
  if ("index" %in% names(d)) d <- d[d$index == index, , drop = FALSE]
  if (!nrow(d)) stop("Index '", index, "' not found in 'phase1'.",
                     call. = FALSE)
  if (!"change" %in% names(d))
    stop("'phase1' needs a column 'change' (an spc_signals table).",
         call. = FALSE)
  if (!region %in% names(d)) {
    if (!all(c("country", "region") %in% names(d)) ||
        !all(c("country", "region", region) %in% names(profile)))
      stop("Cannot match 'phase1' to regions: give a '", region,
           "' column or country and region names.", call. = FALSE)
    map <- unique(as.data.frame(profile)[, c("country", "region", region)])
    d[[region]] <- map[[region]][match(paste(d$country, d$region),
                                       paste(map$country, map$region))]
  }
  out <- data.frame(region_id = as.character(d[[region]]),
                    poverty_change = d$change,
                    poverty_growth = d$growth %||% NA_real_,
                    S3 = d$S3 %||% NA,
                    priority = d$priority %||% NA_real_,
                    stringsAsFactors = FALSE)
  out[!is.na(out$region_id), , drop = FALSE]
}

#' Region-specific change in food/non-food dependence
#'
#' Re-estimates the dependence equation of the MPLPMS with regional effects
#' that differ between the two profiles, and tests whether dependence
#' (Kendall's tau) rose more in the regions where poverty rose more: the
#' analysis that Section 5.3 of the companion article requires to turn the
#' joint reading of Table 8 ("co-movement was higher when poverty was
#' deeper") into a tested, region-level finding.
#'
#' * `method = "interaction"` (default): one fit whose dependence equation
#'   has, besides the year effect and the regional smoother, a random effect
#'   of the region-by-profile interaction, `s(region_year, bs = "re")`. The
#'   change of region \eqn{r} on the copula scale is
#'   \eqn{\Delta\eta_r = \beta_{y_2} + c_{r,y_2} - c_{r,y_1}}{d_eta_r =
#'   beta_y2 + c_(r,y2) - c_(r,y1)}, with its standard error from the
#'   covariance of the fit.
#' * `method = "separate"`: one fit per profile (a dependence equation with
#'   the regional smoother); \eqn{\Delta\eta_r}{d_eta_r} is the difference
#'   of the regional linear predictors (independent profiles).
#'
#' `dtau` is the change of the survey-weighted average of the fitted
#' household tau of each region. The Phase I link (`phase1`, an
#' [spc_signals()] table of the regions) gives the change of the chosen
#' poverty `index` by region; the `test` table reports the Spearman
#' correlation between `dtau` and the poverty change, the slope of a
#' regression of \eqn{\Delta\eta_r}{d_eta_r} on the poverty change weighted
#' by \eqn{1/SE^2}, a Welch test of `dtau` between regions with and
#' without the S3 signal on that index, and the Spearman correlation between
#' `dtau` and the poverty growth rate (the rates of figure 15, which the
#' article names; regions with a zero base value drop out).
#'
#' Fits are feasible on a stratified cluster subsample (`n`, see
#' [subsample_profile()]) and a reduced formula (the default
#' `mean_covariates`, `disp_covariates`); pass `iterlimsp` (through `...`)
#' to cap the smoothing-parameter iterations.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object with two
#'   survey years.
#' @param phase1 Optional [spc_signals()] object (regional) or data frame
#'   with `change` and `region_id` (or `country` and `region`) columns.
#' @param index Poverty index of `phase1` (e.g. `"watts"`, `"fgt0"`).
#' @param method `"interaction"` or `"separate"`.
#' @param n Optional subsample size.
#' @param mean_covariates,disp_covariates Covariates of the mean and scale
#'   equations (see [mplpms_formula()]); the dependence equation uses
#'   `disp_covariates` (without the year for `"separate"`).
#' @param region_smooth Regional smoother (`"mrf"` or `"re"`).
#' @param scale_region Keep the regional smoother in the two scale
#'   equations? `FALSE` (default) gives a lighter model whose regional
#'   terms are in the mean and dependence equations only.
#' @param age_smooth Enter age as a smooth (see [mplpms_formula()]).
#' @param dep_region Keep the regional smoother (main effect) in the
#'   dependence equation of the `"interaction"` model? With `FALSE` the
#'   region-by-profile random effect carries all regional variation of the
#'   dependence, a lighter model; the change between profiles is estimated
#'   in the same way.
#' @param adjacency Neighbour structure for `"mrf"` (default
#'   [mplpms_adjacency()]).
#' @param copula Copula family.
#' @param region,year Region and year columns.
#' @param keep_fit Keep the fitted model(s) in the result.
#' @param seed Seed of the subsample.
#' @param ... Further arguments for [mplpms()] (e.g. `iterlimsp`, `recode`).
#' @return An object of class `spc_dependence_shift`: a list with `regions`
#'   (per region: `n`, `tau_<y1>`, `tau_<y2>`, `dtau`, `deta`, `deta_se`,
#'   `z`, `p_value`, and the Phase I `poverty_change`, `S3`, `priority`),
#'   `test` (the tests above), `fit` (when `keep_fit`) and `settings`.
#' @seealso [mplpms()], [spc_signals()], [spc_link()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(4)
#'   sim <- mplpms_simulate(n = 1500, n_regions = 6, ncol = 3)
#'   ds <- dependence_shift(sim$data, mean_covariates = c("year", "x1"),
#'                          disp_covariates = "year", region_smooth = "re",
#'                          recode = "none")
#'   ds$regions[, c("region_id", "dtau", "deta", "deta_se")]
#' }
#' }
dependence_shift <- function(profile, phase1 = NULL, index = "watts",
                             method = c("interaction", "separate"),
                             n = NULL,
                             mean_covariates = .mplpms_light_mean,
                             disp_covariates = .mplpms_light_disp,
                             region_smooth = c("mrf", "re"),
                             scale_region = FALSE, age_smooth = TRUE,
                             dep_region = TRUE,
                             adjacency = NULL, copula = "N",
                             region = "region_id", year = "year",
                             keep_fit = TRUE, seed = 1, ...) {
  .need_gjrm()
  method <- match.arg(method)
  region_smooth <- match.arg(region_smooth)
  if (!is.null(n)) profile <- subsample_profile(profile, n, seed = seed)
  yrs <- sort(unique(profile[[year]]))
  if (length(yrs) != 2)
    stop("dependence_shift() needs exactly two profiles (years).",
         call. = FALSE)
  if (region_smooth == "mrf" && is.null(adjacency))
    adjacency <- mplpms_adjacency()
  rec <- .mplpms_recode_profile(profile, list(...)$recode %||% "auto")
  d <- rec$data
  d$region_year <- paste(d[[region]], d[[year]], sep = ":")
  dots <- list(...)
  dots$recode <- "none"
  fits <- list()
  build <- function(dat, dep, mc, dc) {
    fm <- suppressMessages(mplpms_formula(
      dat, mean_covariates = mc, disp_covariates = dc, dep_covariates = dep,
      region = region, region_smooth = region_smooth, age_smooth = age_smooth,
      factors = unique(c(year, "wave")),
      xt = if (region_smooth == "mrf") adjacency))
    if (!scale_region) fm <- .drop_terms(fm, c("sigma1", "sigma2"), region)
    fm
  }
  rows <- NULL
  lev_r <- sort(unique(as.character(d[[region]])))
  if (method == "interaction") {
    fm <- build(d, c(disp_covariates, 's(region_year, bs = "re")'),
                mean_covariates, disp_covariates)
    if (!dep_region) fm <- .drop_terms(fm, "theta", region)
    fit <- do.call(mplpms, c(list(d, formula = fm, copula = copula), dots))
    fits$interaction <- fit
    f <- fit$fit
    k <- length(.eq_params(f))
    ypar <- paste0("as.factor(", year, ")", yrs[2])
    has_year <- ypar %in% names(.eq_gam(f, k)$coefficients)
    present <- unique(fit$data$region_year)
    rows <- lapply(lev_r, function(r) {
      a <- paste(r, yrs[2], sep = ":"); b <- paste(r, yrs[1], sep = ":")
      if (!all(c(a, b) %in% present)) return(NULL)
      ct <- .lp_contrast(f, k, param = if (has_year)
        stats::setNames(list(1), ypar),
        smooths = list(list(var = "region_year", level = a, sign = 1),
                       list(var = "region_year", level = b, sign = -1)))
      data.frame(region_id = r, deta = ct[["estimate"]],
                 deta_se = ct[["se"]], stringsAsFactors = FALSE)
    })
    taus <- .region_tau(fit, region, year)
  } else {
    lp <- list()
    taus <- list()
    for (y in yrs) {
      dy <- d[d[[year]] == y, , drop = FALSE]
      dc <- setdiff(disp_covariates, year)
      fm <- build(dy, dc, setdiff(mean_covariates, year), dc)
      fit <- do.call(mplpms, c(list(dy, formula = fm, copula = copula),
                               dots))
      fits[[as.character(y)]] <- fit
      f <- fit$fit
      k <- length(.eq_params(f))
      present <- unique(as.character(fit$data[[region]]))
      lp[[as.character(y)]] <- do.call(rbind, lapply(lev_r, function(r) {
        if (!r %in% present) return(NULL)
        ct <- .lp_contrast(f, k, param = list(`(Intercept)` = 1),
                           smooths = list(list(var = region, level = r,
                                               sign = 1)))
        data.frame(region_id = r, est = ct[["estimate"]], se = ct[["se"]],
                   stringsAsFactors = FALSE)
      }))
      taus[[as.character(y)]] <- .region_tau(fit, region, year)
    }
    a <- lp[[2]]; b <- lp[[1]]
    j <- match(a$region_id, b$region_id)
    ok <- !is.na(j)
    rows <- list(data.frame(region_id = a$region_id[ok],
                            deta = a$est[ok] - b$est[j[ok]],
                            deta_se = sqrt(a$se[ok]^2 + b$se[j[ok]]^2),
                            stringsAsFactors = FALSE))
    taus <- do.call(rbind, taus)
  }
  reg <- do.call(rbind, rows)
  reg$z <- reg$deta / reg$deta_se
  reg$p_value <- 2 * stats::pnorm(-abs(reg$z))
  # regional average tau by profile
  tw <- stats::reshape(taus[, c("region_id", "year", "tau", "n")],
                       idvar = "region_id", timevar = "year",
                       direction = "wide", sep = "_")
  y1 <- paste0("tau_", yrs[1]); y2 <- paste0("tau_", yrs[2])
  tw$n <- rowSums(tw[, grep("^n_", names(tw)), drop = FALSE], na.rm = TRUE)
  tw$dtau <- tw[[y2]] - tw[[y1]]
  reg <- merge(tw[, c("region_id", "n", y1, y2, "dtau")], reg,
               by = "region_id", all.y = TRUE)
  if (all(c("region", "country") %in% names(d))) {
    nm <- unique(d[, c(region, "region", "country")])
    nm <- nm[!duplicated(nm[[region]]), ]
    j <- match(reg$region_id, as.character(nm[[region]]))
    reg$region <- nm$region[j]
    reg$country <- nm$country[j]
  }
  p1 <- .phase1_change(phase1, index, d, region)
  test <- NULL
  if (!is.null(p1)) {
    reg <- merge(reg, p1, by = "region_id", all.x = TRUE)
    test <- .shift_tests(reg)
  }
  reg <- reg[order(-reg$dtau), , drop = FALSE]
  rownames(reg) <- NULL
  structure(list(regions = reg, test = test,
                 fit = if (keep_fit) fits,
                 settings = list(method = method, years = yrs, index = index,
                                 n = nrow(d), copula = copula,
                                 subsample = attr(profile, "subsample"),
                                 region_smooth = region_smooth)),
            class = "spc_dependence_shift")
}

.region_tau <- function(fit, region, year) {
  f <- fit$fit
  fr <- fit$frame
  th <- as.numeric(f$theta)
  if (length(th) == 1) th <- rep(th, nrow(fr))
  tau <- .tau_of(f, th)
  # the frame keeps a column named "year" only; any other year column is
  # read from the model data (same rows)
  yv <- if (year %in% names(fr)) fr[[year]] else fit$data[[year]]
  if (is.null(yv)) stop("Year column '", year, "' not found in the fit.",
                        call. = FALSE)
  key <- paste(fr[[region]], yv, sep = "\r")
  w <- fr$weight
  s <- tapply(tau * w, key, sum) / tapply(w, key, sum)
  nn <- tapply(w, key, length)
  k <- strsplit(names(s), "\r", fixed = TRUE)
  data.frame(region_id = vapply(k, `[`, "", 1),
             year = vapply(k, `[`, "", 2), tau = as.numeric(s),
             n = as.numeric(nn[names(s)]), stringsAsFactors = FALSE)
}

.shift_tests <- function(reg) {
  ok <- is.finite(reg$dtau) & is.finite(reg$poverty_change)
  out <- list()
  if (sum(ok) >= 4) {
    ct <- suppressWarnings(stats::cor.test(reg$dtau[ok],
                                           reg$poverty_change[ok],
                                           method = "spearman"))
    out[[1]] <- data.frame(test = "spearman(dtau, poverty change)",
                           estimate = unname(ct$estimate), se = NA_real_,
                           statistic = unname(ct$statistic),
                           p_value = ct$p.value, n = sum(ok))
    ok2 <- ok & is.finite(reg$deta_se) & reg$deta_se > 0
    if (sum(ok2) >= 4) {
      m <- stats::lm(deta ~ poverty_change, data = reg[ok2, ],
                     weights = 1 / reg$deta_se[ok2]^2)
      cf <- summary(m)$coefficients
      out[[2]] <- data.frame(test = "WLS slope of deta on poverty change",
                             estimate = cf[2, 1], se = cf[2, 2],
                             statistic = cf[2, 3], p_value = cf[2, 4],
                             n = sum(ok2))
    }
  }
  s3 <- reg$S3 %in% TRUE
  if (sum(s3 & is.finite(reg$dtau)) >= 2 &&
      sum(!s3 & is.finite(reg$dtau)) >= 2) {
    tt <- stats::t.test(reg$dtau[s3], reg$dtau[!s3])
    out[[3]] <- data.frame(test = "Welch: dtau, S3 regions minus others",
                           estimate = unname(diff(rev(tt$estimate))),
                           se = unname(tt$stderr),
                           statistic = unname(tt$statistic),
                           p_value = tt$p.value, n = sum(is.finite(reg$dtau)))
  }
  # the growth rates of figure 15 (Sections 3.4 and 4.1.3 of the article
  # relate the change in dependence to the regional poverty growth rates);
  # regions with a zero base have no rate and drop out
  okg <- is.finite(reg$dtau) & is.finite(reg$poverty_growth %||% NA_real_)
  if (sum(okg) >= 4) {
    cg <- suppressWarnings(stats::cor.test(reg$dtau[okg],
                                           reg$poverty_growth[okg],
                                           method = "spearman"))
    out[[4]] <- data.frame(test = "spearman(dtau, poverty growth rate)",
                           estimate = unname(cg$estimate), se = NA_real_,
                           statistic = unname(cg$statistic),
                           p_value = cg$p.value, n = sum(okg))
  }
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' @export
print.spc_dependence_shift <- function(x, ...) {
  s <- x$settings
  r <- x$regions
  .catw("<spc_dependence_shift> method '", s$method, "', ",
        .nn(nrow(r), "region"), ", ", s$years[1], " -> ", s$years[2],
        "; n = ", format(s$n, big.mark = ","), "\n")
  .catw("  dtau: median ", signif(stats::median(r$dtau, na.rm = TRUE), 3),
        ", range ", paste(signif(range(r$dtau, na.rm = TRUE), 3),
                          collapse = " to "), "\n",
        "  regions with a significant change (5%): ",
        sum(r$p_value < 0.05, na.rm = TRUE), "\n")
  if (!is.null(x$test)) {
    .catw("  tests against the Phase I change of '", s$index, "':\n")
    tt <- x$test
    tt[, 2:5] <- lapply(tt[, 2:5], signif, 3)
    print(tt, row.names = FALSE)
  }
  invisible(x)
}
