# Design-based standard errors ----------------------------------------------

# Linearisation: the influence function of each index (d estimate / d w_i,
# the convention of convey) times the weight is the linearised variable of
# a domain estimator, zero outside the domain. Its variance under the
# one-stage stratified cluster design of the whole profile (clusters with
# replacement, no finite population correction) is computed directly from
# cluster totals for all groups at once; it equals survey::svyrecvar() on
# the full design (as used by convey::svyfgt() and convey::svywatts()),
# including the survey.lonely.psu rules for single-cluster strata.
.se_linearization <- function(p, L, sel, gi_sel, G, w, indices,
                              lonely = "adjust") {
  lonely <- match.arg(lonely, c("adjust", "certainty", "remove", "average",
                                "fail"))
  # clusters are nested in strata (svydesign(nest = TRUE)): a PSU is a
  # (stratum, cluster) pair, so cluster codes may repeat across strata
  psu_all <- .psu_id(p$cluster, p$strata)
  str_psu <- p$strata[!duplicated(psu_all)]
  hh <- match(str_psu, unique(str_psu))           # stratum of each PSU
  nh <- tabulate(hh)                              # PSUs per stratum
  nPSU <- length(hh)
  nlonely <- sum(nh == 1)
  nstrat <- length(nh)
  if (nlonely && lonely == "fail")
    stop("Strata with a single cluster; use lonely_psu = \"adjust\" or ",
         "another rule.", call. = FALSE)
  scale <- if (lonely == "average" && nlonely) nstrat / (nstrat - nlonely) else 1
  psu <- psu_all[sel]
  K <- G + 1
  out <- matrix(NA_real_, G, length(indices), dimnames = list(NULL, indices))
  for (id in indices) {
    lin <- L[[id]]
    if (is.null(lin)) next
    lw <- lin * w[sel]
    t <- rowsum(lw, psu * K + gi_sel, reorder = FALSE)
    k <- as.numeric(rownames(t))
    tp <- k %/% K; tg <- k %% K
    t <- t[, 1]
    th <- hh[tp]
    multi <- nh[th] > 1
    v <- numeric(G)
    if (any(multi)) {
      key2 <- th[multi] * K + tg[multi]
      S1 <- rowsum(t[multi], key2, reorder = FALSE)
      S2 <- rowsum(t[multi]^2, key2, reorder = FALSE)
      k2 <- as.numeric(rownames(S1))
      nn <- nh[k2 %/% K]
      v <- .gsum(nn / (nn - 1) * (S2[, 1] - S1[, 1]^2 / nn), k2 %% K, G)
    }
    if (nlonely && lonely == "adjust") {
      # lonely clusters are centred at the mean cluster total of the design
      rec <- .gsum(t, tg, G) / nPSU
      lo <- !multi
      v <- v + .gsum((t[lo] - rec[tg[lo]])^2 - rec[tg[lo]]^2, tg[lo], G) +
        nlonely * rec^2
    }
    out[, id] <- sqrt(pmax(v * scale, 0))
  }
  out
}

# Design degrees of freedom of each domain (group): the number of PSUs
# with at least one member of the domain minus the number of strata with
# at least one member (Korn and Graubard 1999, Section 5.2), at least 1.
# For a region (a union of strata, as in the EHCVM design) this is the
# number of degrees of freedom of its variance estimator; the whole-design
# value (survey::degf()) would overstate it about 100-fold. NA for a group
# without members.
.design_df <- function(p, sel, gi_sel, G) {
  psu <- .psu_id(p$cluster, p$strata)[sel]
  str <- match(p$strata, unique(p$strata))[sel]
  count <- function(u) {
    k <- !duplicated(data.frame(gi_sel, u))
    tabulate(gi_sel[k], G)
  }
  npsu <- count(psu)
  nstr <- count(str)
  out <- pmax(npsu - nstr, 1)
  out[npsu == 0] <- NA_real_
  as.numeric(out)
}

# quantile of a t distribution with df degrees of freedom; a missing or
# infinite df gives the normal quantile (no df information)
.tq <- function(p, df) {
  df <- as.numeric(df)
  if (!length(df)) df <- Inf
  df[!is.finite(df) | df <= 0] <- Inf
  stats::qt(p, df)
}

# Rao-Wu rescaling bootstrap: in each stratum with n_h clusters, draw
# n_h - 1 clusters with replacement and rescale their weights by
# n_h / (n_h - 1) times the number of draws.
.psu_id <- function(cluster, strata) {
  key <- paste(strata, cluster, sep = "\r")
  match(key, unique(key))
}

.rao_wu_multipliers <- function(cluster, strata, B) {
  psu <- .psu_id(cluster, strata)
  ps <- unique(data.frame(psu = psu, strata = strata))
  by_str <- split(ps$psu, ps$strata)
  mult <- matrix(1, max(psu), B)
  for (h in by_str) {
    nh <- length(h)
    if (nh < 2) next
    for (b in seq_len(B)) {
      cnt <- tabulate(sample.int(nh, nh - 1L, replace = TRUE), nh)
      mult[h, b] <- cnt * nh / (nh - 1)
    }
  }
  list(psu = psu, mult = mult)
}

.se_bootstrap <- function(p, x, z, w, gi, sel, G, indices, epsilon, B,
                          seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  rw <- .rao_wu_multipliers(p$cluster, p$strata, B)
  reps <- array(NA_real_, c(B, G, length(indices)))
  for (b in seq_len(B)) {
    wb <- w[sel] * rw$mult[rw$psu[sel], b]
    keep <- wb > 0
    e <- .idx_engine(x[sel][keep], z[sel][keep], wb[keep], gi[sel][keep], G,
                     indices, epsilon)$est
    reps[b, , ] <- e
  }
  out <- apply(reps, c(2, 3), stats::sd, na.rm = TRUE)
  out <- matrix(out, G, length(indices), dimnames = list(NULL, indices))
  out
}

#' Survey design of a profile
#'
#' Builds the `survey` design object of a profile:
#' `svydesign(ids = ~cluster, strata = ~strata, weights = ~w, nest = TRUE)`,
#' with `w` the household weight (times household size for
#' `unit = "person"`). Useful to cross-check [spc_indices()] against
#' `convey`.
#'
#' @param profile An [as_profile()] object.
#' @param unit `"person"` or `"household"`.
#' @param welfare Optional welfare column to add as `welfare` (default
#'   `total / hhsize`).
#' @return A `survey.design2` object whose data contain the profile columns,
#'   `w` and `welfare`.
#' @export
#' @examples
#' des <- profile_design(as_profile(waemu_synthetic))
#' des
profile_design <- function(profile, unit = c("person", "household"),
                           welfare = NULL) {
  unit <- match.arg(unit)
  d <- as.data.frame(profile)
  d$w <- d$weight * if (unit == "person") d$hhsize else 1
  d$welfare <- if (is.null(welfare)) d$total / d$hhsize else d[[welfare]]
  survey::svydesign(ids = ~cluster, strata = ~strata, weights = ~w,
                    nest = TRUE, data = d)
}

#' Confidence intervals of Phase I indices
#'
#' Design-based confidence intervals of the indices of an [spc_indices()]
#' table, \eqn{I \pm q \, SE}{I +/- q SE}. By default `q` is the quantile of a
#' t distribution on the **design degrees of freedom** of each estimate,
#' stored in the `df` column of the long table: the number of primary
#' sampling units (clusters) with at least one household of the group minus
#' the number of strata with at least one (Korn and Graubard 1999). A region
#' observed in 10 enumeration areas of 2 strata has 8 degrees of freedom,
#' so its 95% interval uses 2.31 standard errors, not 1.96: with few
#' clusters the linearised standard error is itself imprecise and normal
#' intervals undercover (the Monte Carlo study `inst/montecarlo/mc_indices.R`
#' finds 0.82 to 0.90 coverage of the normal intervals with 120 households
#' per region and an intra-cluster correlation of 0.2). `quantile =
#' "normal"` gives the normal intervals. Legacy tables have no standard
#' errors, hence no intervals.
#'
#' @param object An `spc_index_table` from [spc_indices()].
#' @param parm Indices to keep (default all).
#' @param level Confidence level.
#' @param quantile `"t"` (default; t quantile on the design degrees of
#'   freedom) or `"normal"`.
#' @param ... Ignored.
#' @return The long table of `object` (group columns, `year`, `index`,
#'   `value`, `se`, `n`, `pop`, `df`) with the columns `q` (the multiplier
#'   used), `lower` and `upper`.
#' @references Korn, E. L. and Graubard, B. I. (1999). *Analysis of Health
#'   Surveys*. Wiley, Section 5.2.
#' @seealso [spc_indices()], [spc_signals()]
#' @exportS3Method stats::confint
#' @examples
#' p <- as_profile(waemu_synthetic)
#' tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0"))
#' ci <- confint(tab)
#' head(ci[, c("region", "year", "index", "value", "df", "lower", "upper")])
#' # normal intervals are narrower when a region has few clusters
#' head(confint(tab, quantile = "normal")$q)
confint.spc_index_table <- function(object, parm = NULL, level = 0.95,
                                    quantile = c("t", "normal"), ...) {
  quantile <- match.arg(quantile)
  stopifnot(is.numeric(level), length(level) == 1, level > 0, level < 1)
  long <- attr(object, "long")
  if (!is.null(parm)) {
    bad <- setdiff(parm, unique(long$index))
    if (length(bad)) stop("Index(es) not in 'object': ",
                          paste(bad, collapse = ", "), call. = FALSE)
    long <- long[long$index %in% parm, , drop = FALSE]
  }
  if (is.null(long$df)) long$df <- NA_real_
  df <- if (quantile == "t") long$df else rep(Inf, nrow(long))
  long$q <- .tq(1 - (1 - level) / 2, df)
  long$lower <- long$value - long$q * long$se
  long$upper <- long$value + long$q * long$se
  rownames(long) <- NULL
  long
}
