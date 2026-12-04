#' Phase I signals S1, S2 and S3
#'
#' Applies the signalling rules of the Phase I (unconditional) control
#' charts to an index table from [spc_indices()]: Table 4 of the companion
#' article.
#'
#' * **S1** (household level): a household is below the poverty line of its
#'   country and survey year. It is summarised regionally by the headcount
#'   ratio (`fgt0`; `foster1` in legacy tables), reported in the columns
#'   `headcount_<year>`; it is not a regional flag by itself.
#' * **S2**: the index of a unit exceeds the centre line of its profile.
#'   The centre line is, by default, the unweighted average of the index
#'   across all units of the table in the same profile (the 103 regions or
#'   the 8 countries).
#' * **S3**: the index rises between the two profiles. For a positive base
#'   value this is the rule "growth > 0" of the article; it is evaluated on
#'   the change \eqn{I_2 - I_1}, so it stays defined when the base value is
#'   zero.
#' * A unit with S2 (in the latest profile) and S3 on the same **poverty**
#'   index has the highest priority (3); S2 and S3 on the same inequality
#'   index gives priority 2; any single signal gives priority 1.
#'
#' **Probabilistic (calibrated) flags** (`calibrated = TRUE`) use the
#' design-based standard errors of the table:
#' * `S2cal_<year>`: the one-sided lower confidence bound of
#'   \eqn{I_r - CL} exceeds 0, i.e. the index is significantly above the
#'   centre line. The variance of the difference accounts for the estimated
#'   centre line, \eqn{V(I_r - CL) = s_r^2 + \sum_j a_j^2 s_j^2 - 2 a_r
#'   s_r^2}{V(I_r - CL) = s_r^2 + sum_j a_j^2 s_j^2 - 2 a_r s_r^2}, where
#'   \eqn{a_j} are the centre-line weights and units are independent (strata
#'   nested in regions). The median centre line is treated as fixed. Units
#'   with a missing value do not enter the centre line; when a unit that
#'   enters it has no standard error, the variance of the centre line is
#'   unknown and the calibrated S2 flags of that index and profile are `NA`.
#'   A difference with a zero standard deviation is significant exactly when
#'   it is positive.
#' * `S3cal`: the one-sided lower confidence bound of the change exceeds 0,
#'   with \eqn{SE(I_2 - I_1) = \sqrt{s_1^2 + s_2^2}}{SE = sqrt(s1^2 + s2^2)}
#'   (independent profiles).
#' * With `fdr = TRUE` the one-sided p-values are adjusted by
#'   Benjamini-Hochberg across units, separately for each index and profile,
#'   and a flag is raised when the adjusted value (`q_`) is below `alpha`.
#'   `priority_cal` is the priority computed from the calibrated flags.
#' * **Reference distribution** (`quantile = "t"`, the default): the
#'   p-values and margins use a t distribution on the design degrees of
#'   freedom of the difference, from the `df` column of [spc_indices()]
#'   (clusters minus strata of each unit; see [confint.spc_index_table()]):
#'   Welch-Satterthwaite degrees of freedom for \eqn{I_2 - I_1}{I2 - I1}
#'   (columns `change_df`) and for \eqn{I_r - CL}{I_r - CL} (columns
#'   `df_S2_<year>`). With few clusters per unit the normal reference
#'   (`quantile = "normal"`) gives too many calibrated flags; a table
#'   without a `df` column (e.g. built before this option existed) falls
#'   back to the normal reference.
#'
#' **Growth.** `growth` is \eqn{100 (I_2 - I_1)/I_1} (`"simple"`) or the
#' midpoint rate \eqn{100 (I_2 - I_1)/((I_1 + I_2)/2)}; `growth_se` is its
#' delta-method standard error. A zero base value makes the simple rate
#' undefined: `growth` is then `NA` (never `Inf`) and `growth_flag` is
#' `"zero_baseline"` (`"zero_both"` when the midpoint rate has two zero
#' values; `"missing"` when a value is missing; `"ok"` otherwise).
#'
#' @param x An `spc_index_table` from [spc_indices()] (wide or long layout).
#' @param indices Indices to use; default all indices of `x`.
#' @param centre Centre line: `"mean"` (unweighted mean of the units, as in
#'   the article), `"weighted"` (mean weighted by the estimated population
#'   of each unit, column `pop` of the long table), `"median"`, or
#'   `"baseline"` (the unweighted mean of the base profile, used as centre
#'   line for every profile).
#' @param level `"region"` or `"country"`: the unit of the table. By default
#'   taken from the grouping of `x`; an error is raised when they disagree.
#' @param growth `"simple"` or `"midpoint"`; by default the growth type
#'   stored in `x` (`"midpoint"` for a legacy table).
#' @param calibrated Add the probabilistic flags (needs standard errors).
#' @param alpha Significance level of the probabilistic flags.
#' @param fdr Adjust the p-values by Benjamini-Hochberg across units.
#' @param quantile Reference distribution of the calibrated flags: `"t"`
#'   (default; t on the design degrees of freedom) or `"normal"`.
#' @return An object of class `spc_signals`: a data frame with one row per
#'   unit and index and columns `index`, `type` (`"inequality"` or
#'   `"poverty"`), `value_<year>`, `se_<year>`, `centre_<year>`,
#'   `S2_<year>`, `change`, `change_se`, `growth`, `growth_se`,
#'   `growth_flag`, `S3`, the calibrated columns `df_<year>` (design degrees
#'   of freedom of the unit), `df_S2_<year>`, `p_S2_<year>`,
#'   `q_S2_<year>`, `ucl_<year>` (centre line plus the unadjusted one-sided
#'   margin), `S2cal_<year>`, `change_df`, `p_S3`, `q_S3`, `S3cal`, then
#'   `priority`, `priority_cal` and `headcount_<year>` (S1). Attributes:
#'   `years`, `group_cols`, `level`, `centre`, `centre_table` (centre line
#'   and its standard error by index and profile), `growth`, `alpha`, `fdr`,
#'   `quantile`, `calibrated`, `legacy`.
#' @seealso [spc_register()], [plot_control_chart()], [spc_anova()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, by = "region", indices = c("gini", "fgt0", "watts"))
#' sig <- spc_signals(tab)
#' sig
#' head(as.data.frame(sig)[, c("region", "index", "S2_2021", "S3",
#'                             "S2cal_2021", "S3cal", "priority")])
#' # legacy (published) table: no standard errors, midpoint growth
#' spc_signals(spc_indices(p, by = "country", legacy = TRUE))
spc_signals <- function(x, indices = NULL,
                        centre = c("mean", "weighted", "median", "baseline"),
                        level = c("region", "country"),
                        growth = c("simple", "midpoint"), calibrated = TRUE,
                        alpha = 0.05, fdr = TRUE,
                        quantile = c("t", "normal")) {
  if (!inherits(x, "spc_index_table"))
    stop("'x' must be an spc_index_table from spc_indices().", call. = FALSE)
  centre <- match.arg(centre)
  quantile <- match.arg(quantile)
  growth <- if (missing(growth)) attr(x, "growth") %||% "simple" else
    match.arg(growth)
  stopifnot(is.numeric(alpha), length(alpha) == 1, alpha > 0, alpha < 1)
  a <- attributes(x)
  long <- a$long
  gcols <- a$group_cols
  lev_x <- if ("region" %in% gcols) "region" else if (identical(gcols, "country"))
    "country" else gcols[length(gcols)]
  if (missing(level)) {
    level <- lev_x
  } else {
    level <- match.arg(level)
    if (!identical(level, lev_x))
      stop("level = '", level, "' but 'x' is grouped by ",
           paste(gcols, collapse = " x "), "; recompute it with spc_indices(",
           "by = '", level, "').", call. = FALSE)
  }
  idx_all <- unique(long$index)
  indices <- indices %||% idx_all
  bad <- setdiff(indices, idx_all)
  if (length(bad)) stop("Index(es) not in 'x': ", paste(bad, collapse = ", "),
                        call. = FALSE)
  years <- a$years
  if (length(years) > 2) years <- years[c(1, length(years))]
  has_se <- any(is.finite(long$se[long$index %in% indices]))
  if (calibrated && !has_se) {
    message("No standard errors in 'x' (legacy table or se = \"none\"): ",
            "calibrated flags are not computed.")
    calibrated <- FALSE
  }
  key_all <- .unit_key(long, gcols)
  units <- unique(long[, gcols, drop = FALSE])
  ukey <- .unit_key(units, gcols)
  # natural order, column by column ("Region 9" before "Region 10")
  o <- if (length(gcols)) do.call(.natural_order, unname(as.list(units)))
       else order(ukey)
  units <- units[o, , drop = FALSE]
  ukey <- ukey[o]
  R <- length(ukey)
  # degrees of freedom of the reference distribution: the design df of the
  # table with quantile = "t" (Inf, i.e. normal, where unknown)
  use_df <- quantile == "t" && "df" %in% names(long)

  get <- function(i, y, what) {
    s <- long$index == i & long$year == y
    as.numeric(long[[what]][s][match(ukey, key_all[s])])
  }
  ctab <- list()
  rows <- lapply(indices, function(i) {
    out <- units
    out$index <- i
    out$type <- .index_type(i)
    v <- lapply(years, function(y) get(i, y, "value"))
    s <- lapply(years, function(y) get(i, y, "se"))
    pp <- lapply(years, function(y) get(i, y, "pop"))
    dfl <- lapply(years, function(y) {
      d <- if (use_df) get(i, y, "df") else rep(Inf, R)
      d[!is.finite(d) | d <= 0] <- Inf
      d
    })
    names(v) <- names(s) <- names(pp) <- names(dfl) <- years
    # centre-line weights of the reference profile
    cw <- function(y) {
      vv <- v[[as.character(y)]]
      ok <- is.finite(vv)
      w <- switch(centre,
                  mean = , baseline = as.numeric(ok),
                  weighted = ifelse(ok, pp[[as.character(y)]], 0),
                  median = rep(NA_real_, R))
      if (centre != "median") w[!is.finite(w)] <- 0
      if (centre != "median") w / sum(w) else w
    }
    for (y in years) {
      yc <- if (centre == "baseline") years[1] else y
      vy <- v[[as.character(y)]]
      sy <- s[[as.character(y)]]
      vc <- v[[as.character(yc)]]
      sc <- s[[as.character(yc)]]
      if (centre == "median") {
        cl <- stats::median(vc, na.rm = TRUE)
        var_cl <- 0
        own <- rep(0, R)
      } else {
        wt <- cw(yc)
        cl <- sum(wt * ifelse(is.finite(vc), vc, 0))
        # variance of the centre line: units entering it (wt > 0) only; it
        # is unknown (NA) when one of them has no standard error
        inc <- wt > 0
        var_cl <- sum(wt[inc]^2 * ifelse(is.finite(sc[inc]), sc[inc]^2,
                                         NA_real_))
        own <- if (yc == y) wt else rep(0, R)
      }
      ctab[[length(ctab) + 1]] <<- data.frame(
        index = i, year = y, centre = cl,
        centre_se = if (has_se) sqrt(var_cl) else NA_real_,
        stringsAsFactors = FALSE)
      sfx <- paste0("_", y)
      out[[paste0("value", sfx)]] <- vy
      out[[paste0("se", sfx)]] <- sy
      out[[paste0("centre", sfx)]] <- cl
      out[[paste0("S2", sfx)]] <- vy > cl
      if (calibrated) {
        sd_d <- sqrt(pmax(sy^2 + var_cl - 2 * own * sy^2, 0))
        # Welch-Satterthwaite df of I_r - CL = (1 - a_r) I_r - sum a_j I_j
        dfy <- dfl[[as.character(y)]]
        if (centre == "median") {
          df_d <- dfy
        } else {
          dfc <- dfl[[as.character(yc)]]
          Q <- sum((wt[inc]^2 * sc[inc]^2)^2 / dfc[inc])
          den <- (((1 - own)^2 * sy^2)^2 - (own^2 * sy^2)^2) / dfy + Q
          df_d <- sd_d^4 / den
        }
        df_d[!is.finite(df_d)] <- Inf
        p <- .one_sided_p(vy - cl, sd_d, df_d)
        q <- if (fdr) stats::p.adjust(p, "BH") else p
        out[[paste0("df", sfx)]] <- dfy
        out[[paste0("df_S2", sfx)]] <- df_d
        out[[paste0("p_S2", sfx)]] <- p
        out[[paste0("q_S2", sfx)]] <- q
        out[[paste0("ucl", sfx)]] <- cl + .tq(1 - alpha, df_d) * sd_d
        out[[paste0("S2cal", sfx)]] <- q < alpha
      }
    }
    if (length(years) == 2) {
      v1 <- v[[1]]; v2 <- v[[2]]; s1 <- s[[1]]; s2 <- s[[2]]
      chg <- v2 - v1
      out$change <- chg
      out$change_se <- sqrt(s1^2 + s2^2)
      g <- .safe_growth(v1, v2, growth)
      out$growth <- g$growth
      out$growth_se <- .growth_se(v1, v2, s1, s2, growth)
      out$growth_se[is.na(g$growth)] <- NA_real_
      out$growth_flag <- g$flag
      out$S3 <- chg > 0
      if (calibrated) {
        # Welch-Satterthwaite df of I_2 - I_1 (independent profiles)
        d1 <- dfl[[1]]; d2 <- dfl[[2]]
        dfc <- (s1^2 + s2^2)^2 / (s1^4 / d1 + s2^4 / d2)
        dfc[!is.finite(dfc)] <- Inf
        p <- .one_sided_p(chg, out$change_se, dfc)
        q <- if (fdr) stats::p.adjust(p, "BH") else p
        out$change_df <- dfc
        out$p_S3 <- p
        out$q_S3 <- q
        out$S3cal <- q < alpha
      }
    } else {
      out$change <- out$change_se <- out$growth <- out$growth_se <- NA_real_
      out$growth_flag <- "missing"
      out$S3 <- NA
      if (calibrated) {
        out$change_df <- out$p_S3 <- out$q_S3 <- NA_real_
        out$S3cal <- NA
      }
    }
    ylast <- years[length(years)]
    out$priority <- .priority(out[[paste0("S2_", ylast)]], out$S3,
                              out[, paste0("S2_", years), drop = FALSE],
                              out$type)
    out$priority_cal <- if (calibrated)
      .priority(out[[paste0("S2cal_", ylast)]], out$S3cal,
                out[, paste0("S2cal_", years), drop = FALSE], out$type) else
                  NA_integer_
    out
  })
  res <- do.call(rbind, rows)
  # S1: regional headcount ratio
  hc <- if ("fgt0" %in% idx_all) "fgt0" else if ("foster1" %in% idx_all)
    "foster1" else NULL
  for (y in years) {
    hv <- if (is.null(hc)) rep(NA_real_, R) else get(hc, y, "value")
    res[[paste0("headcount_", y)]] <- hv[match(.unit_key(res, gcols), ukey)]
  }
  rownames(res) <- NULL
  structure(res, class = c("spc_signals", "data.frame"), years = years,
            group_cols = gcols, level = level, centre = centre,
            centre_table = do.call(rbind, ctab), growth = growth,
            alpha = alpha, fdr = fdr,
            quantile = if (calibrated) quantile else NULL,
            calibrated = calibrated,
            legacy = isTRUE(a$legacy), headcount_index = hc)
}

# ---------------------------------------------------------------------------
# helpers

.unit_key <- function(d, gcols) {
  if (!length(gcols)) return(rep("all", nrow(d)))
  do.call(paste, c(lapply(gcols, function(g) as.character(d[[g]])),
                   sep = "\r"))
}

.plural <- function(level) {
  ifelse(level == "country", "countries", paste0(level, "s"))
}

.ineq_indices <- c("gini", "atkinson", "ge0", "ge1", "ge2")

.index_type <- function(i) {
  ifelse(tolower(i) %in% .ineq_indices, "inequality", "poverty")
}

.index_label <- function(i) {
  lab <- c(atkinson = "Atkinson", gini = "Gini", ge0 = "GE(0) (MLD)",
           ge1 = "Theil (GE(1))", ge2 = "GE(2)", watts = "Watts", sen = "Sen",
           sst = "Sen-Shorrocks-Thon", fgt0 = "FGT(0) headcount",
           fgt1 = "FGT(1) poverty gap", fgt2 = "FGT(2) severity",
           foster0 = "Foster (alpha = 0)", foster1 = "Foster (alpha = 1)")
  out <- unname(lab[tolower(i)])
  ifelse(is.na(out), i, out)
}

.safe_growth <- function(v1, v2, type) {
  flag <- rep("ok", length(v1))
  miss <- !is.finite(v1) | !is.finite(v2)
  if (type == "simple") {
    zero <- !miss & v1 == 0
    g <- ifelse(miss | zero, NA_real_, 100 * (v2 - v1) / ifelse(zero, 1, v1))
    flag[zero] <- "zero_baseline"
  } else {
    zero <- !miss & (v1 + v2) == 0
    g <- ifelse(miss | zero, NA_real_,
                200 * (v2 - v1) / ifelse(zero, 1, v1 + v2))
    flag[zero] <- "zero_both"
  }
  flag[miss] <- "missing"
  list(growth = g, flag = flag)
}

# one-sided p-value of H0: difference <= 0, from a difference and its SD,
# on a t reference with df degrees of freedom (Inf or missing: normal).
# A zero SD gives p = 0 (difference > 0) or 1; a missing difference or SD
# gives NA (no calibrated flag), never an error.
.one_sided_p <- function(diff, sd, df = Inf) {
  df <- rep_len(as.numeric(df), length(diff))
  df[!is.finite(df) | df <= 0] <- Inf
  p <- stats::pt(diff / sd, df, lower.tail = FALSE)
  z <- which(is.finite(diff) & is.finite(sd) & sd == 0)
  p[z] <- as.numeric(!(diff[z] > 0))
  p[!is.finite(diff) | !is.finite(sd)] <- NA_real_
  p
}

.growth_se <- function(v1, v2, s1, s2, type) {
  if (type == "simple") {
    100 * sqrt(s2^2 + (v2 / v1)^2 * s1^2) / abs(v1)
  } else {
    m <- (v1 + v2)^2
    sqrt((400 * v2 / m)^2 * s1^2 + (400 * v1 / m)^2 * s2^2)
  }
}

.priority <- function(s2_last, s3, s2_all, type) {
  s2l <- s2_last %in% TRUE
  s3 <- s3 %in% TRUE
  any_s2 <- Reduce(`|`, lapply(as.list(s2_all), function(v) v %in% TRUE))
  pr <- ifelse(s2l & s3, ifelse(type == "poverty", 3L, 2L),
               ifelse(any_s2 | s3, 1L, 0L))
  as.integer(pr)
}

#' @export
print.spc_signals <- function(x, ...) {
  a <- attributes(x)
  yrs <- a$years
  .catw("<spc_signals> ", if (a$legacy) "LEGACY " else "",
        .nn(nrow(x), "row"), ": ",
        .nn(length(unique(.unit_key(x, a$group_cols))), a$level,
            .plural(a$level)), " x ",
        .nn(length(unique(x$index)), "index", "indices"), "\n",
        "  centre: ", a$centre, "; growth: ", a$growth, "\n",
        if (a$calibrated) paste0("  calibrated flags: alpha = ", a$alpha,
                                 if (a$fdr) ", BH" else "",
                                 if (identical(a$quantile, "t"))
                                   ", t on design df", "\n"))
  s <- summary(x)
  print(s, row.names = FALSE)
  invisible(x)
}

#' @export
summary.spc_signals <- function(object, ...) {
  a <- attributes(object)
  yrs <- a$years
  sp <- split(as.data.frame(object), factor(object$index,
                                            unique(object$index)))
  out <- do.call(rbind, lapply(sp, function(d) {
    r <- data.frame(index = d$index[1], type = d$type[1],
                    stringsAsFactors = FALSE)
    for (y in yrs) {
      r[[paste0("centre_", y)]] <- signif(d[[paste0("centre_", y)]][1], 4)
      r[[paste0("S2_", y)]] <- sum(d[[paste0("S2_", y)]], na.rm = TRUE)
      if (a$calibrated)
        r[[paste0("S2cal_", y)]] <- sum(d[[paste0("S2cal_", y)]], na.rm = TRUE)
    }
    r$S3 <- sum(d$S3, na.rm = TRUE)
    if (a$calibrated) r$S3cal <- sum(d$S3cal, na.rm = TRUE)
    r$zero_base <- sum(d$growth_flag != "ok" & d$growth_flag != "missing")
    r$S2_and_S3 <- sum(d$priority >= 2L)
    r
  }))
  rownames(out) <- NULL
  out
}

#' @export
as.data.frame.spc_signals <- function(x, ...) {
  attributes(x)[c("years", "group_cols", "level", "centre", "centre_table",
                  "growth", "alpha", "fdr", "calibrated", "legacy",
                  "headcount_index", "quantile")] <- NULL
  class(x) <- "data.frame"
  x
}
