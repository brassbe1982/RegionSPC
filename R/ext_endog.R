# Layer 9, Section 5.2.2 of the companion article: a recursive
# (binary-continuous) copula check of the endogeneity of education or
# labour-market participation, one outcome at a time.

.endog_binary <- function(d, endog) {
  if (identical(endog, "education")) {
    if ("heduc2" %in% names(d))
      return(as.integer(!as.character(d$heduc2) %in% c("None", NA)) *
               ifelse(is.na(d$heduc2), NA, 1))
    if ("heduc" %in% names(d)) {
      e <- .as_num(d$heduc)
      # codes 1 (Aucun) and 2 (Maternelle) are "None" in heduc2
      return(ifelse(is.na(e), NA_integer_, as.integer(e > 2)))
    }
    stop("endog = \"education\" needs 'heduc2' or 'heduc'.", call. = FALSE)
  }
  if (identical(endog, "participation")) {
    if ("hOccupStat7D3" %in% names(d))
      return(ifelse(is.na(d$hOccupStat7D3), NA_integer_,
                    as.integer(as.character(d$hOccupStat7D3) == "Occupied")))
    if ("hactiv7j" %in% names(d)) {
      a <- .as_num(d$hactiv7j)
      return(ifelse(is.na(a), NA_integer_, as.integer(a == 1)))
    }
    stop("endog = \"participation\" needs 'hOccupStat7D3' or 'hactiv7j'.",
         call. = FALSE)
  }
  if (!endog %in% names(d))
    stop("Column '", endog, "' not found.", call. = FALSE)
  x <- .as_num(d[[endog]])
  if (!all(x[!is.na(x)] %in% c(0, 1)))
    stop("Column '", endog, "' must be binary (0/1).", call. = FALSE)
  as.integer(x)
}

# one-way ANOVA estimator of the intra-cluster correlation of r
.anova_icc <- function(r, cl) {
  ok <- is.finite(r) & !is.na(cl)
  r <- r[ok]; cl <- as.character(cl[ok])
  nc <- tabulate(match(cl, unique(cl)))
  C <- length(nc); N <- length(r)
  if (C < 2 || N <= C) return(NA_real_)
  mc <- stats::ave(r, cl)
  msb <- sum((mc - mean(r))^2) / (C - 1)
  msw <- sum((r - mc)^2) / (N - C)
  m0 <- (N - sum(nc^2) / N) / (C - 1)
  (msb - msw) / (msb + (m0 - 1) * msw)
}

# leave-one-out mean of x within clusters
.loo_mean <- function(x, cl) {
  s <- stats::ave(x, cl, FUN = function(v) sum(v, na.rm = TRUE))
  k <- stats::ave(!is.na(x), cl, FUN = sum)
  out <- (s - ifelse(is.na(x), 0, x)) / (k - !is.na(x))
  out[!is.finite(out)] <- NA
  out
}

#' Endogeneity check of education or participation (recursive copula)
#'
#' Treats a binary household characteristic, the head's education or
#' labour-market participation, as endogenous and estimates it jointly with
#' one consumption outcome in a recursive bivariate copula model
#' (`GJRM::gjrm()` with a probit margin for the binary variable and a
#' log-normal margin for the outcome, the binary variable entering the
#' outcome equation): Section 5.2.2 of the companion article. The copula
#' parameter of the Gaussian copula is the endogeneity correlation
#' \eqn{\rho}{rho} between the unobservables of the two equations;
#' \eqn{\rho = 0}{rho = 0} means the conditional association of the MPLPMS
#' can be read without an endogeneity correction. The effect of the binary
#' variable on log consumption is reported from the recursive model and
#' from the naive (exogenous) model with the same covariates.
#'
#' * `endog = "education"`: any formal education of the head (`heduc2` not
#'   `"None"`, or raw `heduc > 2`: none and pre-school are "None");
#' * `endog = "participation"`: the head worked in the last 7 days
#'   (`hOccupStat7D3 == "Occupied"`, or raw `hactiv7j == 1`);
#' * any other name: a 0/1 column.
#'
#' Identification uses an exclusion restriction, `instrument`: by default
#' the leave-one-out mean of the binary variable in the household's cluster
#' (enumeration area; clusters are taken within strata when a `strata`
#' column is present), a local supply and norms shifter assumed to enter the
#' binary equation only; any column name can be given instead. The
#' instrument's z statistic in the binary equation is reported (`first_z`).
#' Identification also draws on the nonlinearity of the probit, so a weak
#' instrument leaves rho estimable but imprecise.
#'
#' **The default instrument is invalid when consumption has a cluster
#' component** (local prices, markets, wealth of the neighbourhood) that is
#' correlated with the cluster's share of the endogenous variable: the
#' instrument then enters the outcome through that component, and the
#' recursive model attributes the cluster-level association to the
#' household's own variable. With a cluster factor that raises both, rho is
#' biased towards negative values and the recursive effect upwards, even
#' when there is no household-level endogeneity (a simulation with rho = 0
#' and a cluster effect of 0.3 on log consumption gives rho = -0.74 and a
#' recursive effect of +231% for a true +35%). `outcome_icc`, the
#' intra-cluster correlation of the quantile residuals of the naive outcome
#' model, measures that component: when it is clearly above 0 (the WAEMU
#' log consumption residuals have 0.24 to 0.31), the default instrument should
#' not be used to sign the endogeneity bias, and a printed caution says so.
#' A valid instrument must be a column whose exclusion can be defended.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object.
#' @param outcome Outcome column, `"food"` or `"nonfood"`.
#' @param endog `"education"`, `"participation"` or a 0/1 column.
#' @param instrument `"loo_cluster"` or a column name.
#' @param covariates Exogenous covariates of both equations (`"year"`,
#'   `"wave"` and `"country"` enter as factors).
#' @param n Optional subsample size ([subsample_profile()]).
#' @param copula Copula family (`"N"`: rho is the correlation).
#' @param margin Margin of the outcome (a two-parameter GJRM margin, e.g.
#'   `"LN"`, `"GA"`, `"WEI"`, `"FISK"`).
#' @param cluster Cluster column (for the default instrument).
#' @param level Interval level.
#' @param seed Seed of the subsample.
#' @param keep_fit Keep the `gjrm` fit.
#' @param ... Further arguments for `GJRM::gjrm()`.
#' @return An object of class `spc_endog`: a list with `table` (one row:
#'   `outcome`, `endog`, `n`, `share_endog`, `theta`, `rho_lower`,
#'   `rho_upper`, `tau`, `p_value` (Wald test of rho = 0 on the link
#'   scale), `first_z`, `effect`, `effect_lower`, `effect_upper` (percent
#'   effect of the binary variable on the outcome in the recursive model),
#'   `naive_effect`, `naive_lower`, `naive_upper`, `outcome_icc`: the
#'   intra-cluster correlation of the naive model's quantile residuals, see
#'   Details), `fit`, `settings`. The sign convention of rho: a positive
#'   value means that the unobservables raising the binary variable also
#'   raise consumption, so the naive effect is biased upwards.
#' @seealso [mplpms()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   # simulated: education raises food spending and shares an
#'   # unobservable with it (rho = 0.4)
#'   set.seed(5)
#'   n <- 1500
#'   cl <- rep(1:150, each = 10)
#'   z <- rnorm(150)[cl]
#'   e1 <- rnorm(n); e2 <- 0.4 * e1 + sqrt(1 - 0.16) * rnorm(n)
#'   ed <- as.integer(0.8 * z + e1 > 0)
#'   d <- data.frame(food = exp(12 + 0.3 * ed + 0.5 * e2), cluster = cl,
#'                   educ = ed, x = rnorm(n), weight = 1)
#'   ec <- endog_check(d, outcome = "food", endog = "educ",
#'                     covariates = "x")
#'   ec
#' }
#' }
endog_check <- function(profile, outcome = c("food", "nonfood"),
                        endog = "education", instrument = "loo_cluster",
                        covariates = c("year", "country", "Residency",
                                       "hgender2", "hage", "hhsize"),
                        n = NULL, copula = "N", margin = "LN",
                        cluster = "cluster", level = 0.95, seed = 1,
                        keep_fit = FALSE, ...) {
  .need_gjrm()
  outcome <- match.arg(outcome)
  if (.margin_npar(margin) != 2L)
    stop("endog_check() needs a two-parameter margin for the outcome.",
         call. = FALSE)
  if (!is.null(n)) profile <- subsample_profile(profile, n, seed = seed)
  d <- .mplpms_recode_profile(profile, "auto")$data
  d$.D <- .endog_binary(d, endog)
  # clusters nested in strata (cluster codes may repeat across strata)
  d$.cl <- if (!cluster %in% names(d)) NA_character_ else
    if ("strata" %in% names(d))
      paste(d$strata, d[[cluster]], sep = "") else
        as.character(d[[cluster]])
  if (identical(instrument, "loo_cluster")) {
    if (!cluster %in% names(d))
      stop("Cluster column '", cluster, "' not found.", call. = FALSE)
    d$.Z <- .loo_mean(d$.D, d$.cl)
  } else {
    if (!instrument %in% names(d))
      stop("Instrument column '", instrument, "' not found.", call. = FALSE)
    d$.Z <- .as_num(d[[instrument]])
  }
  cv <- covariates[vapply(covariates, function(v)
    v %in% names(d) && length(unique(d[[v]][!is.na(d[[v]])])) > 1,
    logical(1))]
  d$.y <- d[[outcome]]
  w <- if ("weight" %in% names(d)) d$weight else rep(1, nrow(d))
  keep <- stats::complete.cases(d[, c(".D", ".Z", ".y", cv), drop = FALSE]) &
    is.finite(d$.y) & d$.y > 0 & is.finite(w) & w > 0
  d <- d[keep, , drop = FALSE]
  d$.w <- w[keep] / mean(w[keep])
  for (v in cv) if (is.character(d[[v]])) d[[v]] <- factor(d[[v]])
  term <- function(v) if (v %in% c("year", "wave", "country"))
    paste0("as.factor(", v, ")") else if (v == "hage") "s(hage)" else v
  rhs <- if (length(cv)) paste(vapply(cv, term, ""), collapse = " + ") else
    "1"
  f1 <- stats::as.formula(paste(".D ~ .Z +", rhs))
  f2 <- stats::as.formula(paste(".y ~ .D +", rhs))
  fl <- list(f1, f2, ~ 1, ~ 1)
  # the weighted probit start-up glm warns about non-integer successes
  # (survey weights); the warning is harmless and muffled
  fit <- withCallingHandlers(
    GJRM::gjrm(fl, data = d, weights = .w, copula = copula,
               margins = c("probit", margin), model = "B", ...),
    warning = function(w) {
      if (grepl("non-integer #successes", conditionMessage(w), fixed = TRUE))
        invokeRestart("muffleWarning")
    })
  z <- stats::qnorm(1 - (1 - level) / 2)
  off <- .eq_offsets_bc(fit)
  b <- fit$coefficients
  V <- fit$Vb
  # theta: the last coefficient (intercept-only equation)
  kt <- length(b)
  eta <- b[kt]; se_eta <- sqrt(V[kt, kt])
  th <- as.numeric(fit$theta)[1]
  inv <- if (copula == "N") tanh else function(e) NA_real_
  rl <- inv(eta - z * se_eta); ru <- inv(eta + z * se_eta)
  if (copula != "N") {
    s <- tryCatch(summary(fit), error = function(e) NULL)
    ci <- s$CItheta %||% c(NA, NA)
    rl <- ci[1]; ru <- ci[2]
  }
  # instrument strength and the treatment effect
  j1 <- match(".Z", names(b)[seq_len(off[2])])
  first_z <- b[j1] / sqrt(V[j1, j1])
  j2 <- off[2] + match(".D", names(b)[(off[2] + 1):off[3]])
  eff <- b[j2]; se_e <- sqrt(V[j2, j2])
  nv <- tryCatch(suppressWarnings(GJRM::gamlss(list(f2, ~ 1), data = d,
                                               weights = .w,
                                               family = margin)),
                 error = function(e) NULL)
  ne <- c(NA_real_, NA_real_)
  icc <- NA_real_
  if (!is.null(nv)) {
    jn <- match(".D", names(nv$coefficients))
    ne <- c(nv$coefficients[jn], sqrt(nv$Vb[jn, jn]))
    # cluster component of the outcome given the covariates: the threat to
    # the exclusion restriction of a cluster-level instrument
    if (!all(is.na(d$.cl)))
      icc <- .anova_icc(.gamlss_qres(nv, d$.y, margin), d$.cl)
  }
  pct <- function(x) 100 * (exp(x) - 1)
  tau <- tryCatch(.tau_of(fit, th), error = function(e) NA_real_)
  tab <- data.frame(outcome = outcome, endog = endog, n = nrow(d),
                    share_endog = sum(d$.w * d$.D) / sum(d$.w),
                    theta = th, rho_lower = rl, rho_upper = ru, tau = tau,
                    p_value = 2 * stats::pnorm(-abs(eta / se_eta)),
                    first_z = unname(first_z),
                    effect = pct(eff), effect_lower = pct(eff - z * se_e),
                    effect_upper = pct(eff + z * se_e),
                    naive_effect = pct(ne[1]),
                    naive_lower = pct(ne[1] - z * ne[2]),
                    naive_upper = pct(ne[1] + z * ne[2]),
                    outcome_icc = icc, stringsAsFactors = FALSE)
  rownames(tab) <- NULL
  structure(list(table = tab, fit = if (keep_fit) fit,
                 settings = list(copula = copula, margin = margin,
                                 instrument = instrument, covariates = cv,
                                 subsample = attr(profile, "subsample"))),
            class = "spc_endog")
}

# coefficient offsets of the equations of a binary-continuous gjrm fit
.eq_offsets_bc <- function(f) {
  d2 <- vapply(1:4, function(k) as.numeric(f[[paste0("X", k, ".d2")]] %||% 0),
               numeric(1))
  c(0, cumsum(d2))
}

#' @export
print.spc_endog <- function(x, ...) {
  t <- x$table
  for (i in seq_len(nrow(t))) {
    .catw("<spc_endog> ", t$endog[i], " -> ", t$outcome[i], " (n = ",
          format(t$n[i], big.mark = ","), ")\n")
    .catw("  endogeneity correlation ", signif(t$theta[i], 3), " [",
          signif(t$rho_lower[i], 3), ", ", signif(t$rho_upper[i], 3),
          "], p = ", signif(t$p_value[i], 3), "; instrument z = ",
          signif(t$first_z[i], 3), "\n")
    .catw("  effect on ", t$outcome[i], ": recursive ",
          signif(t$effect[i], 3), "% [", signif(t$effect_lower[i], 3), ", ",
          signif(t$effect_upper[i], 3), "]; naive ",
          signif(t$naive_effect[i], 3), "% [", signif(t$naive_lower[i], 3),
          ", ", signif(t$naive_upper[i], 3), "]\n")
    icc <- t$outcome_icc[i]
    if (identical(x$settings$instrument, "loo_cluster") &&
        isTRUE(icc > 0.05))
      .catw("  Caution: the outcome residuals have an intra-cluster ",
            "correlation of ", signif(icc, 2), "; a cluster component of ",
            "consumption correlated with the cluster share of '", t$endog[i],
            "' violates the exclusion of the leave-one-out instrument (rho ",
            "is then biased downwards and the recursive effect upwards).\n")
  }
  invisible(x)
}
utils::globalVariables(".w")
