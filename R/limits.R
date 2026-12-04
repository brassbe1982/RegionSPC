#' Funnel limits for regional indices
#'
#' Funnel-plot control limits (Spiegelhalter, 2005) for the regional values
#' of an index in one profile: centre line \eqn{\pm z \cdot SE(n)}, where the
#' standard error shrinks with the effective sample size \eqn{n}.
#'
#' With design-based standard errors, a pooled per-household dispersion
#' \eqn{s^2 = \mathrm{median}_r(n_r\, SE_r^2)}{s^2 = median_r(n_r SE_r^2)}
#' (which carries the typical design effect) is computed, and each unit is
#' placed at its effective sample size \eqn{n^{eff}_r = s^2 / SE_r^2}; a unit
#' lies outside the \eqn{z} funnel exactly when \eqn{|I_r - CL| > z\,SE_r}.
#' Without standard errors (legacy tables) the dispersion is estimated from
#' the spread of the units, \eqn{s^2 = \mathrm{mean}_r(n_r (I_r -
#' CL)^2)}{s^2 = mean_r(n_r (I_r - CL)^2)}, and \eqn{n^{eff}_r = n_r}
#' (households).
#'
#' @param x An `spc_index_table` from [spc_indices()] or an [spc_signals()]
#'   object.
#' @param index Index name.
#' @param profile Year of the profile; default the latest year.
#' @param centre `"mean"`, `"weighted"` or `"median"` centre line (as in
#'   [spc_signals()]).
#' @param z Multipliers of the limits; default 1.96 and 3.09 (95% and
#'   99.8%).
#' @param n_grid Number of points of the funnel curves.
#' @return An object of class `spc_funnel`: a data frame with the units,
#'   `value`, `se`, `n`, `n_eff`, `centre`, `lower_<z>`, `upper_<z>` for each
#'   multiplier and `outside` (above the upper limit of the widest funnel:
#'   `"high"`, below the lower: `"low"`, else `"within"`). Attributes:
#'   `curve` (data frame `n_eff`, `z`, `lower`, `upper`), `centre`, `s`,
#'   `index`, `profile`, `z`.
#' @seealso [plot_funnel()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, indices = "fgt0")
#' f <- spc_limits_funnel(tab, "fgt0")
#' head(f)
#' table(f$outside)
spc_limits_funnel <- function(x, index, profile = NULL,
                              centre = c("mean", "weighted", "median"),
                              z = c(1.96, 3.09), n_grid = 200) {
  centre <- match.arg(centre)
  d <- .unit_values(x, index, profile)
  profile <- attr(d, "profile")
  v <- d$value
  ok <- is.finite(v)
  if (centre == "weighted" && !any(is.finite(d$pop[ok])))
    stop("centre = \"weighted\" needs the unit populations of an ",
         "spc_index_table; 'x' has none.", call. = FALSE)
  cl <- switch(centre, mean = mean(v[ok]),
               weighted = stats::weighted.mean(v[ok], d$pop[ok]),
               median = stats::median(v[ok]))
  has_se <- any(is.finite(d$se) & d$se > 0)
  if (has_se) {
    okse <- ok & is.finite(d$se) & d$se > 0
    s2 <- stats::median(d$n[okse] * d$se[okse]^2)
    d$n_eff <- ifelse(okse, s2 / d$se^2, NA_real_)
    sdu <- d$se
  } else {
    s2 <- mean(d$n[ok] * (v[ok] - cl)^2)
    d$n_eff <- d$n
    sdu <- sqrt(s2 / d$n)
  }
  d$centre <- cl
  z <- sort(z)
  for (zz in z) {
    d[[paste0("lower_", zz)]] <- cl - zz * sdu
    d[[paste0("upper_", zz)]] <- cl + zz * sdu
  }
  zm <- max(z)
  d$outside <- ifelse(!ok, NA_character_,
                      ifelse(v > cl + zm * sdu, "high",
                             ifelse(v < cl - zm * sdu, "low", "within")))
  rng <- range(d$n_eff, na.rm = TRUE)
  ng <- exp(seq(log(max(1, rng[1] * 0.8)), log(rng[2] * 1.2),
                length.out = n_grid))
  curve <- do.call(rbind, lapply(z, function(zz)
    data.frame(n_eff = ng, z = zz, lower = cl - zz * sqrt(s2 / ng),
               upper = cl + zz * sqrt(s2 / ng))))
  structure(d, class = c("spc_funnel", "data.frame"), curve = curve,
            centre = cl, s = sqrt(s2), index = index, profile = profile,
            z = z, group_cols = attr(d, "group_cols"), has_se = has_se)
}

# unit values of one index and profile, from an index table or signals
.unit_values <- function(x, index, profile = NULL) {
  if (inherits(x, "spc_signals")) {
    a <- attributes(x)
    gcols <- a$group_cols
    profile <- profile %||% a$years[length(a$years)]
    d <- as.data.frame(x)
    d <- d[d$index == index, , drop = FALSE]
    if (!nrow(d)) stop("Index '", index, "' not in 'x'.", call. = FALSE)
    out <- d[, gcols, drop = FALSE]
    out$value <- d[[paste0("value_", profile)]]
    out$se <- d[[paste0("se_", profile)]]
    out$n <- NA_real_
    out$pop <- NA_real_
  } else if (inherits(x, "spc_index_table")) {
    a <- attributes(x)
    gcols <- a$group_cols
    long <- a$long
    profile <- profile %||% a$years[length(a$years)]
    out <- long[long$index == index & long$year == profile,
                c(gcols, "value", "se", "n", "pop"), drop = FALSE]
    if (!nrow(out)) stop("No values for index '", index, "' in ", profile,
                         ".", call. = FALSE)
  } else stop("'x' must be an spc_index_table or spc_signals object.",
              call. = FALSE)
  if (all(is.na(out$n))) out$n <- 1
  rownames(out) <- NULL
  attr(out, "profile") <- profile
  attr(out, "group_cols") <- gcols
  out
}

#' @export
as.data.frame.spc_funnel <- function(x, ...) {
  attributes(x)[c("curve", "centre", "s", "index", "profile", "z",
                  "group_cols", "has_se")] <- NULL
  class(x) <- "data.frame"
  x
}

#' Sequential control limits over three or more profiles
#'
#' Shewhart, EWMA and CUSUM charts of a regional index over successive
#' survey profiles, with in-control parameters estimated from a Phase I
#' baseline. For each unit, the baseline mean \eqn{\mu_0} is the mean of
#' the index over its \eqn{m} baseline profiles. Each profile is
#' standardised, \eqn{z_t = (I_t - \mu_0)/\sigma_t}, where \eqn{\sigma_t} is
#' the in-control standard deviation of \eqn{I_t - \mu_0}, which accounts
#' for the estimation of \eqn{\mu_0} (with \eqn{m = 2} baseline profiles,
#' ignoring it would multiply the false-alarm rate of a 3-sigma Shewhart
#' rule by about 5):
#' * with standard errors (sampling noise): \eqn{\sigma_t^2 = s_t^2 +
#'   V(\mu_0)} for a Phase II profile and \eqn{s_t^2 (1 - 2/m) + V(\mu_0)}
#'   for a baseline profile, where \eqn{V(\mu_0) = \sum_j s_j^2 / m^2} over
#'   the baseline profiles (a Phase II profile without a standard error
#'   takes the root mean square of the baseline ones);
#' * without standard errors: \eqn{\sigma_t^2 = s_p^2 (1 + 1/m)} (Phase II)
#'   or \eqn{s_p^2 (1 - 1/m)} (baseline), where \eqn{s_p} is the pooled
#'   within-unit standard deviation over the baseline profiles.
#'
#' The rules applied to \eqn{z_t} are
#' * `"shewhart"`: signal when \eqn{z_t > L} (one-sided: a higher index is
#'   worse; `two_sided = TRUE` also flags \eqn{z_t < -L});
#' * `"ewma"`: \eqn{E_t = \lambda z_t + (1-\lambda) E_{t-1}}, \eqn{E_0 =
#'   0}, limit \eqn{L \sqrt{\lambda/(2-\lambda)(1-(1-\lambda)^{2t})}};
#' * `"cusum"`: \eqn{C_t = \max(0, C_{t-1} + z_t - k)}, signal when
#'   \eqn{C_t > h}.
#'
#' The statistics run over all profiles; profiles of the baseline are
#' marked as Phase I.
#'
#' @param series An `spc_index_table` with three or more years (from
#'   [spc_indices()] on a profile with three or more survey years), or a
#'   data frame with columns `unit`, `year`, `value` and optionally `se`.
#' @param index Index name (needed for an `spc_index_table`).
#' @param method `"shewhart"`, `"ewma"` or `"cusum"`.
#' @param baseline_profiles Years forming the Phase I baseline; default all
#'   but the last profile.
#' @param L Limit multiplier (Shewhart and EWMA).
#' @param lambda EWMA smoothing constant.
#' @param k,h CUSUM reference value and decision interval (in standard
#'   deviations).
#' @param two_sided Also flag downward shifts (Shewhart and EWMA).
#' @return An object of class `spc_sequential`: a data frame with `unit`,
#'   `year`, `phase` (`"I"` or `"II"`), `value`, `mu0`, `sigma` (the
#'   standard deviation \eqn{\sigma_t} of \eqn{I_t - \mu_0}), `z`,
#'   `statistic`, `lcl`, `ucl` and `signal`, with attributes `method` and
#'   `baseline_profiles`.
#' @seealso [spc_arl()]
#' @export
#' @examples
#' set.seed(1)
#' s <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
#'                 year = rep(c(2018, 2021, 2024, 2027), 3),
#'                 value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30, 0.30,
#'                           0.50, 0.49, 0.50, 0.51),
#'                 se = 0.01)
#' spc_limits_sequential(s, method = "ewma")
#' spc_limits_sequential(s, method = "cusum", baseline_profiles = c(2018, 2021, 2024))
spc_limits_sequential <- function(series, index = NULL,
                                  method = c("shewhart", "ewma", "cusum"),
                                  baseline_profiles = NULL, L = 3,
                                  lambda = 0.2, k = 0.5, h = 5,
                                  two_sided = FALSE) {
  method <- match.arg(method)
  if (inherits(series, "spc_index_table")) {
    if (is.null(index)) stop("Give 'index'.", call. = FALSE)
    a <- attributes(series)
    long <- a$long[a$long$index == index, , drop = FALSE]
    d <- data.frame(unit = .unit_key(long, a$group_cols), year = long$year,
                    value = long$value, se = long$se,
                    stringsAsFactors = FALSE)
    d$unit <- gsub("\r", " / ", d$unit, fixed = TRUE)
  } else if (is.data.frame(series)) {
    if (!all(c("unit", "year", "value") %in% names(series)))
      stop("'series' needs columns unit, year and value.", call. = FALSE)
    d <- data.frame(unit = as.character(series$unit),
                    year = series$year, value = as.numeric(series$value),
                    se = if ("se" %in% names(series))
                      as.numeric(series$se) else NA_real_,
                    stringsAsFactors = FALSE)
  } else stop("'series' must be an spc_index_table or a data frame.",
              call. = FALSE)
  yrs <- sort(unique(d$year))
  if (length(yrs) < 3)
    stop("Sequential limits need at least 3 profiles (", length(yrs),
         " found).", call. = FALSE)
  baseline_profiles <- baseline_profiles %||% yrs[-length(yrs)]
  if (!all(baseline_profiles %in% yrs))
    stop("'baseline_profiles' must be years of 'series'.", call. = FALSE)
  d <- d[.natural_order(d$unit, d$year), , drop = FALSE]
  base <- d$year %in% baseline_profiles
  use_se <- all(is.finite(d$se[base])) && all(d$se[base] > 0)
  mu0 <- tapply(d$value[base], d$unit[base], mean)
  m <- tapply(d$value[base], d$unit[base], length)
  mu <- as.numeric(m[d$unit])
  if (use_se) {
    # sampling variance of each profile and of the baseline mean
    rms <- tapply(d$se[base], d$unit[base], function(s) sqrt(mean(s^2)))
    v_mu0 <- tapply(d$se[base], d$unit[base], function(s)
      sum(s^2) / length(s)^2)
    se_t <- ifelse(is.finite(d$se), d$se, as.numeric(rms[d$unit]))
    vm <- as.numeric(v_mu0[d$unit])
    v <- ifelse(base, se_t^2 * (1 - 2 / mu) + vm, se_t^2 + vm)
  } else {
    if (length(baseline_profiles) < 2)
      stop("Without standard errors the baseline needs at least 2 profiles.",
           call. = FALSE)
    dev <- d$value[base] - mu0[d$unit[base]]
    sp <- sqrt(sum(dev^2) / sum(m - 1))
    v <- sp^2 * ifelse(base, 1 - 1 / mu, 1 + 1 / mu)
  }
  d$phase <- ifelse(base, "I", "II")
  d$mu0 <- as.numeric(mu0[d$unit])
  # standard deviation of I_t - mu0: the baseline mean is estimated, which
  # inflates the in-control variance of a Phase II profile by its variance
  d$sigma <- sqrt(pmax(v, 0))
  d$z <- (d$value - d$mu0) / d$sigma
  d$z[is.nan(d$z)] <- 0            # one baseline profile: I_t = mu0 exactly
  d$statistic <- d$lcl <- d$ucl <- NA_real_
  for (s in split(seq_len(nrow(d)), factor(d$unit, unique(d$unit)))) {
    z <- d$z[s]
    tt <- seq_along(z)
    if (method == "shewhart") {
      st <- z
      ucl <- rep(L, length(z))
    } else if (method == "ewma") {
      st <- as.numeric(stats::filter(lambda * z, 1 - lambda,
                                     method = "recursive", init = 0))
      ucl <- L * sqrt(lambda / (2 - lambda) * (1 - (1 - lambda)^(2 * tt)))
    } else {
      st <- numeric(length(z))
      prev <- 0
      for (t in tt) { prev <- max(0, prev + z[t] - k); st[t] <- prev }
      ucl <- rep(h, length(z))
    }
    d$statistic[s] <- st
    d$ucl[s] <- ucl
    d$lcl[s] <- if (method == "cusum") 0 else if (two_sided) -ucl else NA
  }
  d$signal <- d$statistic > d$ucl |
    (two_sided & method != "cusum" & d$statistic < -d$ucl)
  rownames(d) <- NULL
  structure(d, class = c("spc_sequential", "data.frame"), method = method,
            baseline_profiles = baseline_profiles, index = index,
            sigma_source = if (use_se) "standard errors" else
              "pooled within-unit SD")
}

#' @export
print.spc_sequential <- function(x, ...) {
  .catw("<spc_sequential> ", attr(x, "method"), "; baseline: ",
        paste(attr(x, "baseline_profiles"), collapse = ", "), " (sigma from ",
        attr(x, "sigma_source"), "); ", sum(x$signal, na.rm = TRUE),
        " signal(s)\n")
  d <- x
  class(d) <- "data.frame"
  attributes(d)[c("method", "baseline_profiles", "index",
                  "sigma_source")] <- NULL
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], signif, 4)
  print(d, row.names = FALSE)
  invisible(x)
}

#' Average run length of a control rule by simulation
#'
#' Estimates the in-control (ARL0, `shift = 0`) and out-of-control (ARL1)
#' average run lengths of a Shewhart, EWMA or CUSUM rule applied to a
#' standardised index series generated by a user-supplied model. The shift
#' is added to every observation from the start (zero-state ARL). This is a
#' light helper; the full Monte Carlo study of the signal rules is in
#' `inst/montecarlo/`.
#'
#' The rules are those of [spc_limits_sequential()]: one-sided (a higher
#' index is worse) by default, two-sided with `two_sided = TRUE` (Shewhart
#' \eqn{|z_t| > L}; EWMA \eqn{|E_t|} above its limit; CUSUM: upper and
#' lower tabular CUSUMs, a signal when either exceeds `h`). For independent
#' standard normal values the textbook in-control values are: Shewhart
#' \eqn{L = 3}, 740.8 one-sided and 370.4 two-sided; CUSUM \eqn{k = 0.5},
#' \eqn{h = 5}, about 938 one-sided and 469 two-sided; EWMA
#' \eqn{\lambda = 0.2}, \eqn{L = 3}, about 560 two-sided (slightly less
#' with the exact, time-varying limits used here).
#'
#' The S2 rule of the article (index above the centre line) applied to a
#' standardised in-control index is the Shewhart rule with `L = 0`, whose
#' ARL0 is 2.
#'
#' Runs without a signal are censored at `max_run`; the run length is then
#' counted as `max_run`, so `arl` is a lower bound and a warning is given.
#' The default `max_run` leaves the censoring of the textbook rules above
#' negligible.
#'
#' @param generator Function of one argument `n` returning a numeric vector
#'   of `n` successive in-control standardised index values (one run; it may
#'   be autocorrelated). Default `stats::rnorm`.
#' @param method `"shewhart"`, `"ewma"` or `"cusum"`.
#' @param shift Shift(s) in standard deviations; 0 gives ARL0.
#' @param nsim Number of simulated runs per shift.
#' @param max_run Maximum run length; runs without a signal are censored
#'   there (reported in `censored`).
#' @param L,lambda,k,h Rule parameters, as in [spc_limits_sequential()].
#' @param two_sided Also signal downward shifts.
#' @param seed Optional random seed.
#' @return A data frame with one row per shift: `shift`, `arl`, `se` (Monte
#'   Carlo standard error), `sdrl`, `mrl` (median run length), `censored`
#'   (share of runs reaching `max_run`).
#' @seealso [spc_limits_sequential()]
#' @export
#' @examples
#' spc_arl(method = "shewhart", L = 3, shift = c(0, 1, 2), nsim = 300,
#'         seed = 1)
#' # textbook two-sided 3-sigma Shewhart chart: ARL0 = 370.4
#' spc_arl(method = "shewhart", L = 3, two_sided = TRUE, nsim = 300, seed = 1)
#' # the S2 rule: ARL0 of 2
#' spc_arl(method = "shewhart", L = 0, nsim = 300, seed = 1)
#' # autocorrelated index model
#' ar1 <- function(n) as.numeric(stats::arima.sim(list(ar = 0.5), n,
#'                                                sd = sqrt(1 - 0.25)))
#' spc_arl(ar1, method = "ewma", shift = c(0, 1), nsim = 100, max_run = 2000,
#'         seed = 1)
spc_arl <- function(generator = stats::rnorm,
                    method = c("shewhart", "ewma", "cusum"), shift = 0,
                    nsim = 1000, max_run = 10000, L = 3, lambda = 0.2,
                    k = 0.5, h = 5, two_sided = FALSE, seed = NULL) {
  method <- match.arg(method)
  stopifnot(is.function(generator), nsim >= 2, max_run >= 1)
  if (!is.null(seed)) set.seed(seed)
  tt <- seq_len(max_run)
  lim <- if (method == "ewma")
    L * sqrt(lambda / (2 - lambda) * (1 - (1 - lambda)^(2 * tt))) else NULL
  first <- function(s) {
    w <- which(s)
    if (length(w)) w[1] else NA_real_
  }
  out <- lapply(shift, function(sh) {
    rl <- vapply(seq_len(nsim), function(b) {
      z <- generator(max_run)
      if (length(z) != max_run) stop("'generator(n)' must return n values.",
                                     call. = FALSE)
      z <- z + sh
      switch(method,
        shewhart = first(if (two_sided) abs(z) > L else z > L),
        ewma = {
          e <- as.numeric(stats::filter(lambda * z, 1 - lambda,
                                        method = "recursive", init = 0))
          first(if (two_sided) abs(e) > lim else e > lim)
        },
        cusum = .cusum_first(z, k, h, two_sided))
    }, numeric(1))
    cens <- is.na(rl)
    rl[cens] <- max_run
    data.frame(shift = sh, arl = mean(rl), se = stats::sd(rl) / sqrt(nsim),
               sdrl = stats::sd(rl), mrl = stats::median(rl),
               censored = mean(cens))
  })
  out <- do.call(rbind, out)
  if (any(out$censored > 0))
    warning("Some runs reached max_run = ", max_run, " without a signal ",
            "(censored share up to ", signif(max(out$censored), 3),
            "): 'arl' is a lower bound; increase 'max_run'.", call. = FALSE)
  out
}

# first time a tabular CUSUM (upper, and lower when two-sided) exceeds h
.cusum_first <- function(z, k, h, two_sided) {
  cp <- 0
  cm <- 0
  for (t in seq_along(z)) {
    cp <- max(0, cp + z[t] - k)
    if (two_sided) cm <- max(0, cm - z[t] - k)
    if (cp > h || cm > h) return(t)
  }
  NA_real_
}
