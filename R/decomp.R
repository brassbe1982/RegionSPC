# Decompositions -------------------------------------------------------------

.prep_xwz <- function(profile, welfare, unit, line = NULL) {
  p <- as.data.frame(profile)
  x <- if (is.null(welfare)) p$total / p$hhsize else as.numeric(p[[welfare]])
  lname <- line %||% (if (!is.null(welfare) &&
                          paste0(welfare, "_line") %in% names(p))
                        paste0(welfare, "_line") else "poverty_line")
  w <- p$weight * if (unit == "person") p$hhsize else 1
  list(p = p, x = x, w = w, z = as.numeric(p[[lname]]))
}

#' Generalised entropy (Theil) decomposition into between and within groups
#'
#' Splits GE(\eqn{\alpha}) inequality in each year into a within-group part,
#' \eqn{\sum_g (N_g/N)^{1-\alpha} (Y_g/Y)^\alpha GE_g}, and a between-group
#' part (the index of the distribution in which every household has its
#' group mean). For \eqn{\alpha = 1} (Theil) the within weights are income
#' shares; for \eqn{\alpha = 0} (mean log deviation) population shares.
#'
#' @param profile An [as_profile()] object.
#' @param group Column defining the subgroups (e.g. `"country"`,
#'   `"region"`, `"milieu"`).
#' @param alpha GE parameter (0, 1 or 2).
#' @param welfare Welfare column (`NULL` for `total / hhsize`).
#' @param unit `"person"` or `"household"`.
#' @return A data frame with one row per year: `total`, `within`,
#'   `between`, `between_share`; the attribute `groups` gives each group's
#'   population share, income share, index and contribution.
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' ge_decompose(p, group = "country")
ge_decompose <- function(profile, group = "country", alpha = 1,
                         welfare = NULL, unit = c("person", "household")) {
  unit <- match.arg(unit)
  stopifnot(alpha %in% c(0, 1, 2))
  q <- .prep_xwz(profile, welfare, unit)
  id <- paste0("ge", alpha)
  res <- list(); grp <- list()
  for (yr in sort(unique(q$p$year))) {
    s <- q$p$year == yr & is.finite(q$x) & q$x > 0
    x <- q$x[s]; w <- q$w[s]; g <- as.character(q$p[[group]][s])
    tot <- .single(x, w, NULL, id)
    gl <- sort(unique(g)); gi <- match(g, gl)
    eg <- .idx_engine(x, rep(1, length(x)), w, gi, length(gl), id)
    Ng <- eg$N; Yg <- .gsum(w * x, gi, length(gl))
    sN <- Ng / sum(Ng); sY <- Yg / sum(Yg)
    wt <- sN^(1 - alpha) * sY^alpha
    within <- sum(wt * eg$est[, 1])
    mug <- Yg / Ng
    between <- .single(mug[gi], w, NULL, id)
    res[[length(res) + 1]] <- data.frame(year = yr, index = id, total = tot,
      within = within, between = between, between_share = between / tot)
    grp[[length(grp) + 1]] <- data.frame(year = yr, group = gl,
      pop_share = sN, income_share = sY, index = eg$est[, 1],
      contribution = wt * eg$est[, 1], stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, res)
  attr(out, "groups") <- do.call(rbind, grp)
  out
}

#' FGT subgroup decomposition
#'
#' Decomposes FGT(\eqn{\alpha}) poverty of each year additively over
#' subgroups: \eqn{P = \sum_g (N_g/N) P_g}. Each household is compared with
#' its own poverty line.
#'
#' @inheritParams ge_decompose
#' @param alpha FGT parameter(s): 0 headcount, 1 gap, 2 severity.
#' @param line Poverty-line column (default as in [spc_indices()]).
#' @return A data frame with one row per year, alpha and group: `pop_share`,
#'   `fgt`, `contribution` (`pop_share * fgt`) and `pct_contribution`
#'   (percentage of the total).
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' d <- fgt_decompose(p, group = "country", alpha = 0)
#' d
#' tapply(d$contribution, d$year, sum)
fgt_decompose <- function(profile, group = "country", alpha = c(0, 1, 2),
                          welfare = NULL, unit = c("person", "household"),
                          line = NULL) {
  unit <- match.arg(unit)
  q <- .prep_xwz(profile, welfare, unit, line)
  out <- list()
  for (yr in sort(unique(q$p$year))) for (a in alpha) {
    s <- q$p$year == yr & is.finite(q$x)
    g <- as.character(q$p[[group]][s])
    gl <- sort(unique(g)); gi <- match(g, gl)
    e <- .idx_engine(q$x[s], q$z[s], q$w[s], gi, length(gl), paste0("fgt", a))
    sh <- e$N / sum(e$N)
    con <- sh * e$est[, 1]
    out[[length(out) + 1]] <- data.frame(year = yr, alpha = a, group = gl,
      pop_share = sh, fgt = e$est[, 1], contribution = con,
      pct_contribution = 100 * con / sum(con), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

.pov_at <- function(r, w, id) {
  .idx_engine(r, rep(1, length(r)), w, rep(1L, length(r)), 1L, id)$est[1, 1]
}

#' Datt-Ravallion growth and redistribution decomposition
#'
#' Splits the change of a poverty index between two years into a growth
#' component (change of the mean with the Lorenz curve held fixed), a
#' redistribution component (change of the Lorenz curve with the mean held
#' fixed) and a residual (Datt and Ravallion 1992), or into growth and
#' redistribution only with the Shapley rule. Welfare is first expressed
#' relative to each household's own poverty line, \eqn{x/z}, so that
#' countries with different lines and price levels can be pooled.
#'
#' @inheritParams fgt_decompose
#' @param years Base and comparison years.
#' @param index Poverty index: `"fgt0"`, `"fgt1"`, `"fgt2"`, `"watts"`,
#'   `"sen"` or `"sst"`.
#' @param by Optional grouping column (one decomposition per group).
#' @param method `"datt_ravallion"` (with residual) or `"shapley"`.
#' @return A data frame with one row per group: `p0`, `p1`, `change`,
#'   `growth`, `redistribution`, `residual`.
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' datt_ravallion(p, index = "fgt0", by = "country")
#' datt_ravallion(p, index = "fgt0", by = "country", method = "shapley")
datt_ravallion <- function(profile, years = NULL, index = "fgt0", by = NULL,
                           method = c("datt_ravallion", "shapley"),
                           welfare = NULL, unit = c("person", "household"),
                           line = NULL) {
  unit <- match.arg(unit)
  method <- match.arg(method)
  stopifnot(index %in% c("fgt0", "fgt1", "fgt2", "watts", "sen", "sst"))
  q <- .prep_xwz(profile, welfare, unit, line)
  yrs <- years %||% range(q$p$year)
  r <- q$x / q$z
  g <- if (is.null(by)) rep("all", nrow(q$p)) else as.character(q$p[[by]])
  out <- lapply(sort(unique(g)), function(gg) {
    s0 <- g == gg & q$p$year == yrs[1] & is.finite(r) & r > 0
    s1 <- g == gg & q$p$year == yrs[2] & is.finite(r) & r > 0
    r0 <- r[s0]; w0 <- q$w[s0]; r1 <- r[s1]; w1 <- q$w[s1]
    m0 <- sum(w0 * r0) / sum(w0); m1 <- sum(w1 * r1) / sum(w1)
    P00 <- .pov_at(r0, w0, index)               # mu0, L0
    P11 <- .pov_at(r1, w1, index)               # mu1, L1
    P10 <- .pov_at(r0 * m1 / m0, w0, index)     # mu1, L0
    P01 <- .pov_at(r1 * m0 / m1, w1, index)     # mu0, L1
    if (method == "datt_ravallion") {
      gr <- P10 - P00; rd <- P01 - P00; rs <- (P11 - P00) - gr - rd
    } else {
      gr <- 0.5 * ((P10 - P00) + (P11 - P01))
      rd <- 0.5 * ((P01 - P00) + (P11 - P10)); rs <- 0
    }
    data.frame(group = gg, index = index, year0 = yrs[1], year1 = yrs[2],
               p0 = P00, p1 = P11, change = P11 - P00, growth = gr,
               redistribution = rd, residual = rs, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' DFL reweighting decomposition of an index change
#'
#' DiNardo-Fortin-Lemieux decomposition of the change of an index between
#' two years into a composition effect (households' characteristics) and a
#' within (structure) effect. A weighted logit of the year-2 indicator on the
#' covariates, fitted on the pooled sample, gives the reweighting factor
#' \eqn{\psi(x) = [P(t_1 | x) / P(t_2 | x)] [P(t_2) / P(t_1)]} that gives
#' year-2 households the covariate distribution of year 1. With \eqn{C} the
#' index of year-2 welfare under the reweighted year-2 sample,
#' \eqn{I_2 - I_1 = (I_2 - C) + (C - I_1)}: composition plus within.
#'
#' @inheritParams fgt_decompose
#' @param covariates Character vector of covariate columns (factors or
#'   numeric) of the logit.
#' @param years Base and comparison years.
#' @param index Index (any of [spc_indices()]'s indices).
#' @param by Optional grouping column; the logit is fitted once on the whole
#'   sample and the decomposition computed per group.
#' @param trim Upper quantile at which the reweighting factor is trimmed
#'   (`NULL` for no trimming).
#' @param epsilon Atkinson parameter.
#' @return A data frame with one row per group: `i0`, `i1`, `counterfactual`,
#'   `change`, `composition`, `within`, `composition_share`. The attribute
#'   `model` holds the fitted logit.
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' p$urban <- factor(p$milieu == 1)
#' dfl_decompose(p, covariates = c("urban", "hhsize", "hage"),
#'               index = "fgt0", by = "country")
dfl_decompose <- function(profile, covariates, years = NULL, index = "fgt0",
                          by = NULL, welfare = NULL,
                          unit = c("person", "household"), line = NULL,
                          trim = 0.99, epsilon = 0.5) {
  unit <- match.arg(unit)
  q <- .prep_xwz(profile, welfare, unit, line)
  yrs <- years %||% range(q$p$year)
  s <- q$p$year %in% yrs & is.finite(q$x) & q$x > 0 &
    stats::complete.cases(q$p[, covariates, drop = FALSE])
  d <- q$p[s, covariates, drop = FALSE]
  d$.t <- as.integer(q$p$year[s] == yrs[2])
  ws <- q$w[s]
  # normalise weights to mean 1 within each year for the logit
  wn <- ws / stats::ave(ws, d$.t, FUN = mean)
  fml <- stats::as.formula(paste(".t ~", paste(covariates, collapse = " + ")))
  fit <- suppressWarnings(stats::glm(fml, data = d, weights = wn,
                                     family = stats::quasibinomial()))
  ph <- stats::predict(fit, type = "response")
  p2 <- sum(ws[d$.t == 1]) / sum(ws)
  psi <- ((1 - ph) / ph) * (p2 / (1 - p2))
  if (!is.null(trim)) {
    cap <- stats::quantile(psi[d$.t == 1], trim)
    psi <- pmin(psi, cap)
  }
  x <- q$x[s]; z <- q$z[s]
  g <- if (is.null(by)) rep("all", sum(s)) else as.character(q$p[[by]][s])
  out <- lapply(sort(unique(g)), function(gg) {
    a <- g == gg & d$.t == 0; b <- g == gg & d$.t == 1
    f <- function(k, wt) .idx_engine(x[k], z[k], wt, rep(1L, sum(k)), 1L,
                                     index, epsilon)$est[1, 1]
    i0 <- f(a, ws[a]); i1 <- f(b, ws[b])
    cf <- f(b, ws[b] * psi[b])
    data.frame(group = gg, index = index, year0 = yrs[1], year1 = yrs[2],
               i0 = i0, i1 = i1, counterfactual = cf, change = i1 - i0,
               composition = i1 - cf, within = cf - i0,
               composition_share = (i1 - cf) / (i1 - i0),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  attr(out, "model") <- fit
  out
}
