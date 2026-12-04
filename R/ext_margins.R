# Layer 9, Section 5.2.1 of the companion article: the marginal
# (log-normal) specification checked within the subgroups where decisions
# are made, and margins compared by subgroup.

.discrete_margins <- c("PO", "ZTP", "NBI", "NBII", "PIG", "DEL", "SICH",
                       "ZIBB", "ZABB", "ZIPIG", "ZINBI", "ZIP", "ZAP")

#' Probability integral transforms of a fitted MPLPMS
#'
#' Returns, for every household of a fitted [mplpms()] model, the
#' probability integral transforms (PIT) of the two responses under their
#' fitted margins, \eqn{u_j = F_j(y_j \mid x)}{u_j = F_j(y_j | x)}, and the
#' normalised quantile residuals \eqn{z_j = \Phi^{-1}(u_j)}{z_j =
#' qnorm(u_j)} (Dunn and Smyth 1996). Under a correct margin each `z` is
#' standard normal and each `u` uniform, in every subgroup; the pairs
#' \eqn{(u_1, u_2)} are the copula data used by [local_copula()].
#'
#' The PIT of a continuous margin is exact: the randomised quantile residual
#' reduces to `qnorm(F(y))`, so no randomisation is needed (discrete margins
#' are refused). Values are taken from the fitted object (`fit$fit$p1`,
#' `fit$fit$p2`, bounded by GJRM in \[`min.pr`, `max.pr`\]). The result
#' is small (a few columns per household), so it can be stored instead of a
#' multi-gigabyte fit and passed to [margin_diagnostics()] and
#' [local_copula()].
#'
#' @param fit An `mplpms` object.
#' @param covariates Columns of the model data to keep (for subgroups);
#'   absent ones are ignored.
#' @return A data frame of class `mplpms_pit` with the columns of
#'   `fit$frame` (region, country, year, survey weight, responses, ...),
#'   the kept covariates, `u1`, `u2`, `z1`, `z2`. Attributes `margins` and
#'   `copula`.
#' @seealso [margin_diagnostics()], [local_copula()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 800, n_regions = 6, ncol = 3)
#'   f <- mplpms_formula(sim$data, mean_covariates = c("x1", "x2"),
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   pit <- mplpms_pit(mplpms(sim$data, formula = f), covariates = "x2")
#'   head(pit)
#'   ks.test(pit$z1, "pnorm")
#' }
#' }
mplpms_pit <- function(fit, covariates = c("Residency", "milieu", "hgender2",
                                           "hgender", "heduc2", "wave",
                                           "hage")) {
  stopifnot(inherits(fit, "mplpms"))
  f <- fit$fit
  mg <- fit$settings$margins %||% f$margins[1:2]
  if (any(mg %in% .discrete_margins))
    stop("mplpms_pit() needs continuous margins.", call. = FALSE)
  u1 <- as.numeric(f$fit$p1)
  u2 <- as.numeric(f$fit$p2)
  n <- nrow(fit$frame)
  if (length(u1) != n || length(u2) != n)
    stop("The fit does not store the marginal probabilities of all ",
         "households.", call. = FALSE)
  out <- fit$frame
  cv <- intersect(covariates, names(fit$data))
  cv <- setdiff(cv, names(out))
  for (v in cv) out[[v]] <- fit$data[[v]]
  out$u1 <- u1
  out$u2 <- u2
  out$z1 <- stats::qnorm(u1)
  out$z2 <- stats::qnorm(u2)
  attr(out, "margins") <- mg
  attr(out, "copula") <- fit$settings$copula
  attr(out, "region") <- fit$settings$region
  class(out) <- c("mplpms_pit", "data.frame")
  out
}

.as_pit <- function(x) {
  if (inherits(x, "mplpms")) return(mplpms_pit(x))
  if (is.data.frame(x) && all(c("u1", "u2") %in% names(x))) {
    if (!"z1" %in% names(x)) x$z1 <- stats::qnorm(x$u1)
    if (!"z2" %in% names(x)) x$z2 <- stats::qnorm(x$u2)
    return(x)
  }
  stop("'x' must be an mplpms fit or a data frame with columns u1 and u2 ",
       "(see mplpms_pit()).", call. = FALSE)
}

# subgroup labels of the built-in subgroups or of any column
.subgroup <- function(d, by, region = "region_id", quintile = 0.2) {
  if (identical(by, "residency")) {
    if ("Residency" %in% names(d)) return(as.character(d$Residency))
    if ("milieu" %in% names(d))
      return(ifelse(.as_num(d$milieu) == 1, "Urban", "Rural"))
    stop("Subgroup 'residency' needs a 'Residency' or 'milieu' column.",
         call. = FALSE)
  }
  if (identical(by, "gender")) {
    if ("hgender2" %in% names(d)) return(as.character(d$hgender2))
    if ("hgender" %in% names(d))
      return(ifelse(.as_num(d$hgender) == 2, "Female", "Male"))
    stop("Subgroup 'gender' needs a 'hgender2' or 'hgender' column.",
         call. = FALSE)
  }
  if (identical(by, "poorest_quintile")) {
    need <- c(region, "food", "nonfood", "hhsize")
    if (!all(need %in% names(d)))
      stop("Subgroup 'poorest_quintile' needs columns ",
           paste(need, collapse = ", "), ".", call. = FALSE)
    w <- if ("weight" %in% names(d)) d$weight * d$hhsize else d$hhsize
    pc <- (d$food + d$nonfood) / d$hhsize
    r <- as.character(d[[region]])
    m <- tapply(pc * w, r, sum) / tapply(w, r, sum)
    poor <- names(m)[m <= stats::quantile(m, quintile)]
    return(ifelse(r %in% poor, "Poorest-quintile regions", "Other regions"))
  }
  if (!by %in% names(d))
    stop("Subgroup column '", by, "' not found.", call. = FALSE)
  as.character(d[[by]])
}

.moments <- function(z) {
  z <- z[is.finite(z)]
  m <- mean(z)
  s <- stats::sd(z)
  c(mean = m, sd = s, skewness = mean((z - m)^3) / s^3,
    excess_kurtosis = mean((z - m)^4) / s^4 - 3)
}

#' Subgroup diagnostics of the MPLPMS margins
#'
#' Checks the marginal distributions of a fitted [mplpms()] model within
#' the subgroups that carry the policy interest (Section 5.2.1 of the
#' companion article): the pooled quantile-residual diagnostics of the
#' article can hide misfit in rural households, female-headed households or
#' the poorest regions. For every subgroup level and response the normalised
#' quantile residuals `z` (see [mplpms_pit()]) are compared with the
#' standard normal:
#'
#' * moments of `z` (mean 0, sd 1, skewness 0, excess kurtosis 0 under a
#'   correct margin);
#' * the Kolmogorov-Smirnov statistic `ks_D` and its p-value. With tens of
#'   thousands of households any departure is significant, so `ks_D` (the
#'   largest gap between the empirical and the normal CDF) is the measure
#'   to compare across subgroups; `ks_p_sub` is the p-value on a random
#'   subsample of `n_ks` residuals, a test at a sample size where it is
#'   informative. **Both p-values are nominal**: they come from the
#'   Kolmogorov distribution for a fully specified null, but the margins
#'   were fitted to the same households, so under a correct model the
#'   statistic is stochastically smaller than that distribution (the
#'   Lilliefors effect) and the nominal p-values are conservative (too
#'   large). A small p-value is evidence of misfit; a large one is not
#'   evidence of fit. Within a subgroup that is a small part of the
#'   sample the effect of the estimation is small;
#' * lower-tail calibration, the share of households with `u` below 0.05
#'   and 0.10 (the lower tail decides the poverty measures): a share above
#'   the nominal value means the margin puts too little mass in the lower
#'   tail of that subgroup.
#'
#' Built-in subgroups: `"residency"` (urban/rural), `"gender"` (sex of the
#' household head), `"poorest_quintile"` (regions in the bottom quintile of
#' weighted mean consumption per capita against the other regions). Any
#' other name is taken as a column of the data (e.g. `"country"`,
#' `"year"`, `"heduc2"`).
#'
#' @param x An `mplpms` fit or an [mplpms_pit()] data frame.
#' @param by Subgroups (see Details).
#' @param weighted Weight the tail shares and moments by the survey weight?
#'   (The KS statistics are unweighted.)
#' @param n_ks Size of the subsample for `ks_p_sub`.
#' @param probs Number of quantiles stored for the QQ plots.
#' @param seed Seed for the KS subsample.
#' @return An object of class `spc_margin_diag`: a list with `table` (one
#'   row per subgroup variable, level and response: `n`, moments, `ks_D`,
#'   `ks_p`, `ks_p_sub` (nominal, conservative p-values; see Details),
#'   `tail05`, `tail10`, `tail05_ratio`), `qq` (sample and theoretical
#'   quantiles for the QQ plots), `by` and `note`. Its `plot()` method draws
#'   the QQ plots of one subgroup variable. The random subsample of
#'   `ks_p_sub` does not change the random number stream of the session.
#' @seealso [mplpms_pit()], [margin_select_subgroup()]
#' @export
#' @examples
#' # PIT data of a correctly specified model: uniform margins
#' set.seed(2)
#' n <- 3000
#' pit <- data.frame(u1 = runif(n), u2 = runif(n),
#'                   Residency = sample(c("Urban", "Rural"), n, TRUE),
#'                   hgender2 = sample(c("Male", "Female"), n, TRUE),
#'                   region_id = sample(1:10, n, TRUE),
#'                   food = rlnorm(n, 13), nonfood = rlnorm(n, 12),
#'                   hhsize = 5, weight = 1)
#' md <- margin_diagnostics(pit)
#' md
#' plot(md, "residency")
margin_diagnostics <- function(x, by = c("residency", "gender",
                                         "poorest_quintile"),
                               weighted = TRUE, n_ks = 2000, probs = 199,
                               seed = 1) {
  d <- .as_pit(x)
  region <- attr(d, "region") %||% "region_id"
  w_all <- if (weighted && "weight" %in% names(d)) d$weight else
    rep(1, nrow(d))
  pr <- (seq_len(probs) - 0.5) / probs
  rows <- list()
  qq <- list()
  for (b in c("all", by)) {
    lab <- if (b == "all") rep("All households", nrow(d)) else
      .subgroup(d, b, region)
    for (lv in sort(unique(lab[!is.na(lab)]))) {
      i <- which(lab == lv)
      for (j in 1:2) {
        z <- d[[paste0("z", j)]][i]
        u <- d[[paste0("u", j)]][i]
        w <- w_all[i]
        ok <- is.finite(z)
        z <- z[ok]; u <- u[ok]; w <- w[ok]
        if (length(z) < 10) next
        mo <- .moments(z)
        if (weighted) {
          mw <- sum(w * z) / sum(w)
          mo[["mean"]] <- mw
          mo[["sd"]] <- sqrt(sum(w * (z - mw)^2) / sum(w))
        }
        ks <- suppressWarnings(stats::ks.test(z, "pnorm"))
        zs <- if (length(z) > n_ks)
          z[.with_seed(seed, sample.int(length(z), n_ks))] else z
        ks2 <- suppressWarnings(stats::ks.test(zs, "pnorm"))
        t05 <- sum(w * (u < 0.05)) / sum(w)
        t10 <- sum(w * (u < 0.10)) / sum(w)
        resp <- c("food", "nonfood")[j]
        rows[[length(rows) + 1]] <- data.frame(
          subgroup = b, level = lv, response = resp, n = length(z),
          t(mo), ks_D = unname(ks$statistic), ks_p = ks$p.value,
          ks_p_sub = ks2$p.value, tail05 = t05, tail10 = t10,
          tail05_ratio = t05 / 0.05, stringsAsFactors = FALSE)
        qq[[length(qq) + 1]] <- data.frame(
          subgroup = b, level = lv, response = resp,
          theoretical = stats::qnorm(pr),
          sample = as.numeric(stats::quantile(z, pr, names = FALSE)),
          stringsAsFactors = FALSE)
      }
    }
  }
  tab <- do.call(rbind, rows)
  rownames(tab) <- NULL
  note <- paste("KS p-values are nominal: the margins were fitted to the",
                "same data, so they are conservative (too large); compare",
                "ks_D across subgroups.")
  structure(list(table = tab, qq = do.call(rbind, qq), by = c("all", by),
                 note = note),
            class = "spc_margin_diag")
}

#' @export
print.spc_margin_diag <- function(x, ...) {
  t <- x$table
  .catw("<spc_margin_diag> quantile-residual checks for ",
        .nn(length(unique(paste(t$subgroup, t$level))), "subgroup level"),
        "\n")
  show <- t[, c("subgroup", "level", "response", "n", "mean", "sd",
                "skewness", "ks_D", "tail05")]
  show[, 5:9] <- lapply(show[, 5:9], signif, 3)
  print(show, row.names = FALSE)
  if (!is.null(x$note)) .catw("Note: ", x$note, "\n")
  invisible(x)
}

#' @param ... Ignored.
#' @param y Subgroup variable to plot (default the first one after
#'   `"all"`).
#' @rdname margin_diagnostics
#' @export
plot.spc_margin_diag <- function(x, y = NULL, ...) {
  .need("ggplot2", "for the QQ plots")
  y <- y %||% x$by[min(2, length(x$by))]
  q <- x$qq[x$qq$subgroup == y, , drop = FALSE]
  if (!nrow(q)) stop("No subgroup '", y, "' in 'x'.", call. = FALSE)
  ggplot2::ggplot(q, ggplot2::aes(x = .data$theoretical, y = .data$sample,
                                  colour = .data$level)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, colour = "grey50") +
    ggplot2::geom_point(size = 0.8) +
    ggplot2::facet_wrap(~ response) +
    ggplot2::labs(x = "Standard normal quantile",
                  y = "Quantile residual", colour = NULL,
                  title = paste("Quantile residuals by", y)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}

# number of parameters of a GJRM margin (three: Dagum, Singh-Maddala and
# Tweedie; the beta margin "BE" has two)
.margin_npar <- function(m) {
  if (m %in% c("DAGUM", "SM", "TW")) 3L else 2L
}

#' Compare marginal families by subgroup
#'
#' Fits each candidate margin separately within every level of each
#' subgroup, with a simplified mean equation, and ranks the margins by AIC
#' within the level: the subgroup-level margin selection recommended in
#' Section 5.2.1 of the companion article. The fits are univariate
#' GAMLSS-type models (`GJRM::gamlss()`) on a subsample of at most `n_max`
#' households per level (drawn at random), so the comparison is fast; it
#' informs the choice of `margins` in [mplpms()].
#'
#' @param profile An [as_profile()] / [legacy_profile()] object (or any
#'   data frame with the responses and covariates).
#' @param by Subgroups, as in [margin_diagnostics()]; `"all"` is always
#'   added.
#' @param margins Candidate GJRM margins, e.g. `"LN"`, `"GA"`, `"WEI"`,
#'   `"iG"`, `"FISK"`, `"DAGUM"`, `"SM"`.
#' @param responses Response columns.
#' @param covariates Covariates of the location equation (a covariate
#'   constant within a level is dropped there).
#' @param n_max Largest number of households per subgroup level.
#' @param region Region column (for `"poorest_quintile"`).
#' @param seed Random seed of the subsamples.
#' @return An object of class `spc_margin_select`: a data frame with one
#'   row per subgroup, level, response and margin: `n`, `AIC`, `BIC`,
#'   `ks_D` (KS statistic of the quantile residuals), `delta_AIC` (from the
#'   best margin of the level), `rank`, `converged`; attribute `best` (the
#'   best margin of every level and response).
#' @seealso [margin_diagnostics()], [mplpms()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   p <- as_profile(waemu_synthetic)
#'   ms <- margin_select_subgroup(p, by = "gender",
#'                                margins = c("LN", "GA", "DAGUM"),
#'                                covariates = c("year", "hhsize"),
#'                                n_max = 600)
#'   attr(ms, "best")
#' }
#' }
margin_select_subgroup <- function(profile, by = c("residency", "gender",
                                                   "poorest_quintile"),
                                   margins = c("LN", "GA", "WEI", "DAGUM",
                                               "SM"),
                                   responses = c("food", "nonfood"),
                                   covariates = c("year", "hhsize"),
                                   n_max = 3000, region = "region_id",
                                   seed = 1) {
  .need_gjrm()
  d <- as.data.frame(profile)
  class(d) <- "data.frame"
  rows <- list()
  for (b in c("all", by)) {
    lab <- if (b == "all") rep("All households", nrow(d)) else
      .subgroup(d, b, region)
    for (lv in sort(unique(lab[!is.na(lab)]))) {
      i <- which(lab == lv)
      if (length(i) > n_max)
        i <- i[.with_seed(seed, sample.int(length(i), n_max))]
      di <- d[i, , drop = FALSE]
      cv <- covariates[vapply(covariates, function(v)
        v %in% names(di) && length(unique(di[[v]][!is.na(di[[v]])])) > 1,
        logical(1))]
      cv <- vapply(cv, function(v)
        if (v %in% c("year", "wave")) paste0("as.factor(", v, ")") else v, "")
      for (y in responses) {
        di2 <- di[is.finite(di[[y]]) & di[[y]] > 0, , drop = FALSE]
        if (nrow(di2) < 30) next
        rhs <- if (length(cv)) paste(cv, collapse = " + ") else "1"
        for (m in margins) {
          fl <- c(list(stats::as.formula(paste(y, "~", rhs))),
                  rep(list(~ 1), .margin_npar(m) - 1L))
          ft <- tryCatch(suppressWarnings(
            GJRM::gamlss(fl, data = di2, family = m)),
            error = function(e) NULL)
          if (is.null(ft)) {
            rows[[length(rows) + 1]] <- data.frame(
              subgroup = b, level = lv, response = y, margin = m,
              n = nrow(di2), AIC = NA_real_, BIC = NA_real_,
              ks_D = NA_real_, converged = FALSE, stringsAsFactors = FALSE)
            next
          }
          ll <- stats::logLik(ft)
          df <- attr(ll, "df")
          pz <- .gamlss_qres(ft, di2[[y]], m)
          ksd <- if (length(pz) == nrow(di2) && all(is.finite(pz)))
            unname(suppressWarnings(stats::ks.test(pz, "pnorm"))$statistic)
          else NA_real_
          rows[[length(rows) + 1]] <- data.frame(
            subgroup = b, level = lv, response = y, margin = m,
            n = nrow(di2), AIC = -2 * as.numeric(ll) + 2 * df,
            BIC = -2 * as.numeric(ll) + log(nrow(di2)) * df,
            ks_D = ksd,
            converged = max(abs(ft$fit$gradient)) < 1,
            stringsAsFactors = FALSE)
        }
      }
    }
  }
  out <- do.call(rbind, rows)
  key <- paste(out$subgroup, out$level, out$response, sep = "\r")
  out$delta_AIC <- out$AIC - stats::ave(out$AIC, key, FUN = function(a)
    if (all(is.na(a))) NA_real_ else min(a, na.rm = TRUE))
  out$rank <- stats::ave(out$AIC, key, FUN = function(a)
    rank(a, na.last = "keep", ties.method = "first"))
  rownames(out) <- NULL
  best <- out[!is.na(out$rank) & out$rank == 1,
              c("subgroup", "level", "response", "margin", "n")]
  ln <- out[out$margin == "LN", c("subgroup", "level", "response",
                                   "delta_AIC")]
  best$LN_delta_AIC <- ln$delta_AIC[match(
    paste(best$subgroup, best$level, best$response),
    paste(ln$subgroup, ln$level, ln$response))]
  rownames(best) <- NULL
  attr(out, "best") <- best
  class(out) <- c("spc_margin_select", "data.frame")
  out
}

#' @export
print.spc_margin_select <- function(x, ...) {
  if (is.null(attr(x, "best"))) return(NextMethod())
  b <- attr(x, "best")
  .catw("<spc_margin_select> ", .nn(length(unique(x$margin)), "margin"),
        " compared in ", nrow(b), " subgroup levels x responses\n",
        "  best margin:\n")
  print(b, row.names = FALSE)
  invisible(x)
}

# quantile residuals of a univariate GJRM::gamlss() fit
.gamlss_qres <- function(ft, y, margin) {
  dist <- tryCatch(utils::getFromNamespace("distrHsAT", "GJRM"),
                   error = function(e) NULL)
  if (is.null(dist)) return(rep(NA_real_, length(y)))
  nu <- ft$nu %||% 1
  p <- tryCatch(dist(y, ft$eta1, ft$sigma2 %||% ft$sigma, nu, margin,
                     ft$VC$min.dn, ft$VC$min.pr, ft$VC$max.pr)$p2,
                error = function(e) rep(NA_real_, length(y)))
  stats::qnorm(pmin(pmax(as.numeric(p), 1e-12), 1 - 1e-12))
}
