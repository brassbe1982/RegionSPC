#' Joint deprivation probabilities from the MPLPMS
#'
#' For every household, the probability that its food AND its non-food
#' consumption both fall below given thresholds, under the fitted copula
#' (joint) and under independence (product of the univariate fits of
#' `uni.fit = TRUE`), aggregated by region with survey weights (Fig 4 of
#' the companion article). The computation is that of GJRM's
#' `copula.prob()` (the successor of `jc.probs()`), vectorised over
#' households with GJRM's own building blocks (`distrHsAT()`, `BiCDF()`):
#' `copula.prob()` itself accepts one household at a time.
#'
#' Thresholds:
#' * `"bloc_mean"`: the unweighted mean food and non-food consumption of the
#'   estimation sample, as in the published analysis (`m1 = mean(dali)`,
#'   `m2 = mean(dnal)`);
#' * `"poverty_line"`: household-specific thresholds `z * hhsize * s` for
#'   food and `z * hhsize * (1 - s)` for non-food, where `z` is the
#'   household's poverty line (per person and year) and `s` the
#'   survey-weighted food share of consumption in its country and year: a
#'   household is jointly deprived when both its food and its non-food
#'   spending fall short of the poverty-line budget split at the national
#'   food share. The thresholds are in the units of the responses (annual
#'   household spending), with the line taken as it is in the profile (no
#'   spatial or temporal deflator, like the nominal welfare default of
#'   [spc_indices()]). The national food share is an aggregate budget share,
#'   lower than the food share of households near the line (Engel's law),
#'   so the food threshold is conservative and the non-food threshold
#'   generous; give `"custom"` thresholds for another split;
#' * `"custom"`: `y1` and `y2` given (scalars or one value per household).
#'
#' The probabilities of every household equal those of
#' `GJRM::copula.prob(fit$fit, y1, y2, newdata = fit$data[i, ])` (and
#' `joint = FALSE` for independence) with the same `min.pr` and `max.pr`.
#'
#' @param fit An `mplpms` object fitted with `uni.fit = TRUE` (the default
#'   of [mplpms()]).
#' @param thresholds `"bloc_mean"`, `"poverty_line"` or `"custom"`.
#' @param y1,y2 Thresholds for `"custom"`.
#' @param by Aggregation: `"region"`, `c("region", "year")`, `"country"`
#'   or `"none"`.
#' @param min.pr,max.pr Probability bounds (as in GJRM).
#' @return An object of class `mplpms_probs`: a list with `households`
#'   (thresholds, marginal probabilities `p1`, `p2`, joint `p_joint` and
#'   independence `p_indep`), `regional` (weighted means in percent and
#'   their ratio), `thresholds` and `settings`.
#' @seealso [mplpms_regional()], [plot_mplpms_map()]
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
#'   pr <- mplpms_probs(fit)                  # below the bloc means
#'   pr
#'   head(pr$regional)
#'   head(mplpms_probs(fit, "poverty_line", by = "country")$regional)
#' }
#' }
mplpms_probs <- function(fit, thresholds = c("bloc_mean", "poverty_line",
                                             "custom"),
                         y1 = NULL, y2 = NULL, by = "region",
                         min.pr = 1e-16, max.pr = 0.999999) {
  .need_gjrm()
  stopifnot(inherits(fit, "mplpms"))
  thresholds <- match.arg(thresholds)
  f <- fit$fit
  fr <- fit$frame
  n <- nrow(fr)
  if (f$BivD %in% (f$BivD2 %||% character()))
    stop("Mixture copulas are not supported by mplpms_probs().",
         call. = FALSE)
  if (thresholds == "bloc_mean") {
    y1 <- mean(as.numeric(f$y1))
    y2 <- mean(as.numeric(f$y2))
  } else if (thresholds == "poverty_line") {
    need <- c("poverty_line", "hhsize", "food", "nonfood", "country", "year")
    miss <- setdiff(need, names(fr))
    if (length(miss)) stop("Columns needed for poverty-line thresholds: ",
                           paste(miss, collapse = ", "), call. = FALSE)
    cy <- paste(fr$country, fr$year)
    sh <- vapply(split(seq_len(n), cy), function(i)
      sum(fr$food[i] * fr$weight[i]) /
        sum((fr$food[i] + fr$nonfood[i]) * fr$weight[i]), 0)
    s <- sh[cy]
    budget <- fr$poverty_line * fr$hhsize
    y1 <- budget * s
    y2 <- budget * (1 - s)
  } else if (is.null(y1) || is.null(y2)) {
    stop("Give 'y1' and 'y2' for custom thresholds.", call. = FALSE)
  }
  y1 <- rep_len(as.numeric(y1), n)
  y2 <- rep_len(as.numeric(y2), n)
  pr <- .copula_probs(f, y1, y2, min.pr = min.pr, max.pr = max.pr)
  hh <- data.frame(y1 = y1, y2 = y2, pr, stringsAsFactors = FALSE)
  reg <- fit$settings$region
  agg <- NULL
  if (!identical(by, "none")) {
    keys <- character()
    if ("region" %in% by) {
      hh$region_id <- as.character(fr[[reg]])
      keys <- "region_id"
    }
    if ("country" %in% by) {
      hh$country <- as.character(fr[[fit$settings$country]])
      keys <- c(keys, "country")
    }
    if ("year" %in% by && "year" %in% names(fr)) {
      hh$year <- fr$year
      keys <- c(keys, "year")
    }
    hh$weight <- fr$weight
    grp <- interaction(hh[keys], drop = TRUE, lex.order = TRUE)
    agg <- do.call(rbind, lapply(split(seq_len(n), grp), function(i) {
      w <- hh$weight[i]
      o <- hh[i[1], keys, drop = FALSE]
      o$n <- length(i)
      o$p_joint <- 100 * sum(hh$p_joint[i] * w) / sum(w)
      o$p_indep <- 100 * sum(hh$p_indep[i] * w) / sum(w)
      o$p1 <- 100 * sum(hh$p1[i] * w) / sum(w)
      o$p2 <- 100 * sum(hh$p2[i] * w) / sum(w)
      o
    }))
    agg$ratio <- agg$p_joint / agg$p_indep
    if ("region" %in% names(fr) && "region_id" %in% keys && reg != "region")
      agg$region_name <- fr$region[match(agg$region_id,
                                         as.character(fr[[reg]]))]
    rownames(agg) <- NULL
  }
  structure(list(households = hh, regional = agg, thresholds = thresholds,
                 geometry = NULL, settings = fit$settings),
            class = "mplpms_probs")
}

#' @export
print.mplpms_probs <- function(x, ...) {
  h <- x$households
  r <- x$regional
  thr <- if (length(x$thresholds)) x$thresholds[1] else "?"
  if (is.data.frame(h) && nrow(h) && all(c("p_joint", "p_indep") %in%
                                         names(h))) {
    w <- h$weight %||% rep(1, nrow(h))
    .catw("<mplpms_probs> thresholds '", thr, "'\n",
          "  weighted mean joint probability ",
          round(100 * sum(h$p_joint * w) / sum(w), 2), "% vs ",
          round(100 * sum(h$p_indep * w) / sum(w), 2),
          "% under independence\n")
  } else if (is.data.frame(r) && nrow(r) &&
             all(c("p_joint", "p_indep") %in% names(r))) {
    # household rows dropped (extracts, stored bundles): summarise the groups
    n <- if ("n" %in% names(r)) r$n else rep(1, nrow(r))
    .catw("<mplpms_probs> thresholds '", thr,
          "' (household rows not stored)\n",
          "  mean joint probability over groups ",
          round(sum(r$p_joint * n) / sum(n), 2), "% vs ",
          round(sum(r$p_indep * n) / sum(n), 2),
          "% under independence (weighted by group size)\n")
  } else {
    .catw("<mplpms_probs> thresholds '", thr, "'\n",
          "  no household or group probabilities stored\n")
  }
  if (is.data.frame(r) && nrow(r) && "ratio" %in% names(r))
    .catw("  ", .nn(nrow(x$regional), "group"),
          "; joint/independence ratio ",
          paste(signif(range(x$regional$ratio), 3), collapse = " to "),
          "\n")
  invisible(x)
}

# Vectorised joint and independence probabilities P(Y1 <= y1, Y2 <= y2),
# following GJRM's jc.probs1() for continuous margins.
.copula_probs <- function(f, y1, y2, min.pr = 1e-16, max.pr = 0.999999) {
  VC <- f$VC
  m2 <- c(VC$m2, VC$m3)
  if (!all(f$margins %in% m2))
    stop("mplpms_probs() supports continuous margins only.", call. = FALSE)
  vec <- function(x, n) {
    x <- as.numeric(x)
    if (length(x) == 1) rep(x, n) else x
  }
  n <- length(y1)
  nu1 <- vec(f$nu1 %||% 1, n)
  nu2 <- vec(f$nu2 %||% 1, n)
  cdf <- function(y, eta, sig, nu, mar, lt)
    as.numeric(GJRM::distrHsAT(y, eta, sig, nu, mar, min.dn = min.pr,
                               min.pr = min.pr, max.pr = max.pr,
                               left.trunc = lt %||% 0)$p2)
  p1 <- cdf(y1, vec(f$eta1, n), vec(f$sigma1 %||% f$sigma21, n), nu1,
            f$margins[1], VC$left.trunc1)
  p2 <- cdf(y2, vec(f$eta2, n), vec(f$sigma2 %||% f$sigma22, n), nu2,
            f$margins[2], VC$left.trunc2)
  th <- vec(f$theta, n)
  dof <- vec(f$dof %||% 3, n)
  p12 <- GJRM::mm(GJRM::BiCDF(p1, p2, f$nC, th, dof), min.pr = min.pr,
                  max.pr = max.pr)
  # independence: univariate fits of uni.fit = TRUE
  if (is.null(f$gamlss1) || is.null(f$gamlss2))
    stop("Refit with uni.fit = TRUE for independence probabilities.",
         call. = FALSE)
  g1 <- f$gamlss1$coefficients
  g2 <- f$gamlss2$coefficients
  e1 <- as.numeric(f$X1 %*% g1[seq_len(f$X1.d2)])
  e2 <- as.numeric(f$X2 %*% g2[seq_len(f$X2.d2)])
  s1 <- if (!is.null(f$X3)) GJRM::esp.tr(as.numeric(
    f$X3 %*% g1[f$X1.d2 + seq_len(f$X3.d2)]), f$margins[1])$vrb else
      vec(f$gamlss1$sigma %||% f$gamlss1$sigma2, n)
  s2 <- if (!is.null(f$X4)) GJRM::esp.tr(as.numeric(
    f$X4 %*% g2[f$X2.d2 + seq_len(f$X4.d2)]), f$margins[2])$vrb else
      vec(f$gamlss2$sigma %||% f$gamlss2$sigma2, n)
  if (any(f$margins %in% VC$m3))
    stop("Independence probabilities for three-parameter margins are not ",
         "implemented.", call. = FALSE)
  q1 <- cdf(y1, e1, s1, rep(1, n), f$margins[1], VC$left.trunc1)
  q2 <- cdf(y2, e2, s2, rep(1, n), f$margins[2], VC$left.trunc2)
  data.frame(p1 = p1, p2 = p2, p_joint = as.numeric(p12),
             p1_indep = q1, p2_indep = q2,
             p_indep = GJRM::mm(q1 * q2, min.pr = min.pr, max.pr = max.pr))
}
