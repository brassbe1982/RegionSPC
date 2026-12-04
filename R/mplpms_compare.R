#' Compare copula families and margins of the MPLPMS
#'
#' Fits the MPLPMS over a grid of copula families and marginal
#' distributions and returns the analogue of Table 7 of the companion
#' article, with the trust-region diagnostics needed to judge each fit.
#' Called on a list of fitted [mplpms()] objects, it rebuilds the table
#' without refitting.
#'
#' The table has one row per fit: regular fits ([is_regular()]) first,
#' sorted by AIC, then the irregular ones, sorted by AIC (the likelihood of
#' an irregular fit is not a trustworthy maximum, so it never outranks a
#' regular fit); `delta_AIC` is the difference from the best regular fit.
#' Columns: `copula`, `margins`,
#' `AIC`, `BIC`, `delta_AIC`, `logLik`, `edf`, `n`, iteration counts
#' (`iter_if` and `iter_inner` of the trust region, `iter_sp` of the
#' smoothing-parameter loop), `max_grad`, `pd` (Hessian positive definite),
#' `eigen_min`, `eigen_max`, mean `sigma1` and `sigma2`, mean `theta` and
#' Kendall's `tau` with 95% intervals (posterior simulation of the
#' coefficients; `tau` is averaged over households), `regular`
#' ([is_regular()]), `time_min` and `rank`.
#'
#' @param profile A profile (fit the grid), or a list of `mplpms` objects
#'   (rebuild the table).
#' @param copulas Copula families (GJRM codes).
#' @param margins_grid List of margin pairs.
#' @param parallel Number of worker processes (`1` = sequential). Workers
#'   are PSOCK clusters from the `parallel` package and need RegionSPC to be
#'   installed; each full WAEMU fit takes 3 to 5 GB of memory.
#' @param keep_fits Return the fitted objects (they are large).
#' @param cache_dir Optional directory where each fit is cached with
#'   [fit_cache()] (key `mplpms_<copula>_<margins>`, with a fingerprint of
#'   the profile and of the arguments in `...` as `depends`, so that a fit
#'   is reused only for identical inputs).
#' @param n.sim Posterior draws for the intervals.
#' @param ... Further arguments for [mplpms()] (e.g. `formula`, `weights`,
#'   `legacy`).
#' @return An object of class `mplpms_compare`: a list with `table` and
#'   `fits` (named list, `NULL` entries for failed fits, or empty when
#'   `keep_fits = FALSE`) and `errors`.
#' @seealso [mplpms()], [mplpms_table()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("GJRM", quietly = TRUE)) {
#'   set.seed(1)
#'   sim <- mplpms_simulate(n = 600, n_regions = 6, ncol = 3)
#'   f <- mplpms_formula(sim$data, mean_covariates = "x1",
#'                       disp_covariates = character(), country_re = FALSE,
#'                       xt = sim$adjacency)
#'   cmp <- mplpms_compare(sim$data, copulas = c("N", "F"), formula = f,
#'                         n.sim = 50)
#'   cmp
#'   # rebuild the table from fitted models
#'   mplpms_compare(cmp$fits, n.sim = 50)$table[, c("copula", "AIC", "rank")]
#' }
#' }
mplpms_compare <- function(profile, ...) UseMethod("mplpms_compare")

#' @rdname mplpms_compare
#' @export
mplpms_compare.default <- function(profile,
                                   copulas = c("N", "C0", "J0", "F", "AMH",
                                               "FGM"),
                                   margins_grid = list(c("LN", "LN")),
                                   parallel = 1, keep_fits = TRUE,
                                   cache_dir = NULL, n.sim = 200, ...) {
  .need_gjrm()
  grid <- expand.grid(copula = copulas, m = seq_along(margins_grid),
                      stringsAsFactors = FALSE)
  one <- function(i, profile, grid, margins_grid, cache_dir, keep_fits,
                  n.sim, dots) {
    cop <- grid$copula[i]
    mar <- margins_grid[[grid$m[i]]]
    key <- paste("mplpms", cop, paste(mar, collapse = "-"), sep = "_")
    fit <- tryCatch({
      expr <- quote(do.call(mplpms,
                            c(list(profile = profile, copula = cop,
                                   margins = mar), dots)))
      # the cache file is keyed by the fit's inputs, not only by its name,
      # so a change of data or settings never returns a stale fit
      if (is.null(cache_dir)) eval(expr) else
        fit_cache(key, eval(expr), dir = cache_dir,
                  depends = list(profile = profile, copula = cop,
                                 margins = mar, dots = dots))
    }, error = function(e) e)
    if (inherits(fit, "error"))
      return(list(row = NULL, fit = NULL, error = conditionMessage(fit),
                  key = key))
    list(row = mplpms_table(list(fit), n.sim = n.sim),
         fit = if (keep_fits) fit, error = NA_character_, key = key)
  }
  dots <- list(...)
  idx <- seq_len(nrow(grid))
  if (parallel > 1 && length(idx) > 1) {
    if (!requireNamespace("parallel", quietly = TRUE))
      stop("Package 'parallel' is needed for parallel = ", parallel,
           call. = FALSE)
    cl <- parallel::makePSOCKcluster(min(parallel, length(idx)))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterEvalQ(cl, suppressMessages(library(RegionSPC)))
    res <- parallel::parLapplyLB(cl, idx, one, profile = profile,
                                 grid = grid, margins_grid = margins_grid,
                                 cache_dir = cache_dir,
                                 keep_fits = keep_fits, n.sim = n.sim,
                                 dots = dots)
  } else {
    res <- lapply(idx, one, profile = profile, grid = grid,
                  margins_grid = margins_grid, cache_dir = cache_dir,
                  keep_fits = keep_fits, n.sim = n.sim, dots = dots)
  }
  keys <- vapply(res, `[[`, "", "key")
  rows <- lapply(res, `[[`, "row")
  tab <- do.call(rbind, rows[!vapply(rows, is.null, logical(1))])
  if (!is.null(tab)) tab <- .rank_table(tab)
  errs <- data.frame(key = keys, error = vapply(res, `[[`, "", "error"),
                     stringsAsFactors = FALSE)
  errs <- errs[!is.na(errs$error), , drop = FALSE]
  if (nrow(errs))
    warning(nrow(errs), " fit(s) failed: ",
            paste(errs$key, collapse = ", "), call. = FALSE)
  fits <- if (keep_fits) stats::setNames(lapply(res, `[[`, "fit"), keys) else
    list()
  structure(list(table = tab, fits = fits, errors = errs),
            class = "mplpms_compare")
}

#' @rdname mplpms_compare
#' @export
mplpms_compare.list <- function(profile, n.sim = 200, ...) {
  tab <- mplpms_table(profile, n.sim = n.sim)
  structure(list(table = tab, fits = profile,
                 errors = data.frame(key = character(), error = character())),
            class = "mplpms_compare")
}

#' @export
print.mplpms_compare <- function(x, digits = 4, ...) {
  cat("<mplpms_compare> ", NROW(x$table), " fit(s)", sep = "")
  if (nrow(x$errors)) cat(", ", nrow(x$errors), " failed", sep = "")
  cat("\n")
  if (!is.null(x$table)) {
    cols <- intersect(c("copula", "margins", "AIC", "delta_AIC", "BIC",
                        "max_grad", "pd", "sigma1", "sigma2", "theta", "tau",
                        "tau_lower", "tau_upper", "regular"),
                      names(x$table))
    print(format(x$table[, cols], digits = digits), row.names = FALSE)
  }
  invisible(x)
}

# Rank fits: regular fits first, by AIC; then irregular fits (whose AIC is
# not that of a trustworthy maximum), by AIC; fits without an AIC last.
# delta_AIC is relative to the best regular fit (to the best fit when none
# is regular).
.rank_table <- function(tab) {
  reg <- tab$regular %in% TRUE
  tab <- tab[order(!reg, is.na(tab$AIC), tab$AIC), , drop = FALSE]
  reg <- tab$regular %in% TRUE
  ref <- if (any(reg & is.finite(tab$AIC))) min(tab$AIC[reg], na.rm = TRUE)
    else if (any(is.finite(tab$AIC))) min(tab$AIC, na.rm = TRUE) else NA_real_
  tab$delta_AIC <- tab$AIC - ref
  tab$rank <- seq_len(nrow(tab))
  rownames(tab) <- NULL
  tab
}

#' Model-comparison table from fitted MPLPMS objects
#'
#' Builds one row of the Table 7 analogue per fitted model (see
#' [mplpms_compare()] for the columns).
#'
#' **Intervals of sigma1, sigma2, theta and tau.** These parameters vary
#' by household (they have their own regression equations), and the table
#' reports one point value and one interval for each:
#'
#' * `interval = "mean"` (default): the point value is the household
#'   average of the fitted parameter, and the interval is the posterior
#'   interval **of that household average**, from `n.sim` draws of the
#'   coefficients (`GJRM::rMVN()` with the Bayesian covariance `Vb`): for
#'   each draw the parameter is averaged over the households, and the
#'   interval is given by the quantiles of these averages. It is the
#'   interval of a single summary quantity, the bloc-average dependence.
#' * `interval = "gjrm_summary"`: the interval printed by GJRM's
#'   `summary()` (and hence the published Table 7): for each household the
#'   quantiles of its own parameter over the draws are computed, and the
#'   lower and upper bounds are then averaged over the households. This is
#'   an average of household-level intervals, not the interval of the
#'   average; it is wider whenever the parameter varies with covariates.
#'   GJRM prints no tau interval; here tau is treated the same way as
#'   theta.
#'
#' The point values are the same under both choices (sigma from GJRM's
#' `sigma1.a`/`sigma2.a`, theta and tau the household means). Both
#' intervals are simulation based, so they vary slightly with the seed and
#' `n.sim`.
#'
#' @param fits A list of `mplpms` (or `gjrm`) objects; names, if any, are
#'   kept in a `model` column.
#' @param n.sim Posterior draws for the sigma, theta and tau intervals.
#' @param level Interval level.
#' @param interval `"mean"` (default) or `"gjrm_summary"`; see Details.
#' @return A data frame with one row per fit (columns `sigma1_lower`,
#'   `sigma1_upper`, ..., `tau_upper` hold the intervals; the column
#'   `interval` records the choice), ranked as in
#'   [mplpms_compare()] (regular fits first, by AIC).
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
#'   mplpms_table(list(gauss = fit), n.sim = 50)
#'   mplpms_table(list(gauss = fit), n.sim = 50, interval = "gjrm_summary")
#' }
#' }
mplpms_table <- function(fits, n.sim = 200, level = 0.95,
                         interval = c("mean", "gjrm_summary")) {
  .need_gjrm()
  interval <- match.arg(interval)
  if (inherits(fits, c("mplpms", "gjrm"))) fits <- list(fits)
  nm <- names(fits) %||% rep(NA_character_, length(fits))
  rows <- lapply(seq_along(fits), function(i) {
    x <- fits[[i]]
    if (is.null(x)) return(NULL)
    obj <- if (inherits(x, "mplpms")) x else
      structure(list(fit = x, settings = list(n = x$n), time = NA_real_,
                     regularity = is_regular(x)), class = "mplpms")
    f <- obj$fit
    ll <- stats::logLik(obj)
    reg <- obj$regularity %||% is_regular(f)
    dep <- .dependence_ci(f, n.sim = n.sim, level = level,
                          interval = interval)
    data.frame(model = nm[i], copula = f$BivD,
               margins = paste(f$margins, collapse = "/"),
               AIC = AIC.mplpms(obj), BIC = BIC.mplpms(obj),
               logLik = as.numeric(ll), edf = attr(ll, "df"), n = f$n,
               iter_if = f$iter.if %||% NA, iter_inner = f$iter.inner %||% NA,
               iter_sp = f$iter.sp %||% NA,
               max_grad = reg$max_grad, pd = reg$pd,
               eigen_min = reg$eigen_min, eigen_max = reg$eigen_max,
               sigma1 = as.numeric(f$sigma1.a %||% NA),
               sigma1_lower = dep$sigma1_ci[1], sigma1_upper = dep$sigma1_ci[2],
               sigma2 = as.numeric(f$sigma2.a %||% NA),
               sigma2_lower = dep$sigma2_ci[1], sigma2_upper = dep$sigma2_ci[2],
               theta = dep$theta, theta_lower = dep$theta_ci[1],
               theta_upper = dep$theta_ci[2], tau = dep$tau,
               tau_lower = dep$tau_ci[1], tau_upper = dep$tau_ci[2],
               regular = reg$regular, time_min = obj$time %||% NA_real_,
               interval = interval,
               stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  if (is.null(tab)) return(NULL)
  .rank_table(tab)
}

# Posterior simulation of the intervals of sigma1, sigma2, theta and tau.
# The scale and dependence equations have few distinct design rows
# (covariate patterns), so draws are computed on those and weighted with
# their counts. interval = "mean": quantiles of the household average;
# "gjrm_summary": household-level quantiles averaged over households (as
# GJRM's summary()).
.dependence_ci <- function(f, n.sim = 200, level = 0.95,
                           interval = c("mean", "gjrm_summary")) {
  interval <- match.arg(interval)
  th <- as.numeric(f$theta)
  na2 <- c(NA_real_, NA_real_)
  out <- list(theta = mean(th), tau = mean(.tau_of(f, th)),
              theta_ci = na2, tau_ci = na2, sigma1_ci = na2, sigma2_ci = na2)
  off <- .eq_offsets(f)
  kt <- length(off)
  if (kt < 3 || n.sim < 2) return(out)
  B <- tryCatch(GJRM::rMVN(n.sim, mean = f$coefficients, sigma = f$Vb),
                error = function(e) NULL)
  if (is.null(B)) return(out)
  B <- matrix(B, nrow = n.sim)
  a <- (1 - level) / 2
  # draws of a parameter on the distinct design rows of equation k
  draws <- function(k, tr) {
    X <- f[[paste0("X", k)]]
    if (is.null(X)) return(NULL)
    idx <- off[[k]] + seq_len(ncol(X))
    h <- as.numeric(X %*% stats::runif(ncol(X)))
    key <- match(h, unique(h))
    cnt <- tabulate(key)
    Xu <- X[!duplicated(key), , drop = FALSE]
    eta <- Xu %*% t(B[, idx, drop = FALSE])
    list(val = matrix(tr(eta), nrow(eta)), w = cnt / sum(cnt))
  }
  ci <- function(d) {
    if (is.null(d)) return(na2)
    if (interval == "mean") {
      s <- colSums(d$val * d$w)
      stats::quantile(s, c(a, 1 - a), names = FALSE, na.rm = TRUE)
    } else {
      q <- t(apply(d$val, 1, stats::quantile, probs = c(a, 1 - a),
                   names = FALSE, na.rm = TRUE))
      colSums(q * d$w)
    }
  }
  dth <- draws(kt, function(eta) GJRM::teta.tr(f$VC, eta)$teta)
  out$theta_ci <- ci(dth)
  if (!is.null(dth)) {
    dta <- dth
    dta$val <- matrix(.tau_of(f, as.numeric(dth$val)), nrow(dth$val))
    out$tau_ci <- ci(dta)
  }
  pa <- names(off)
  for (s in c("sigma1", "sigma2")) {
    k <- match(s, pa)
    mar <- f$margins[if (s == "sigma1") 1 else 2]
    if (is.na(k) || !mar %in% c(f$VC$m2, f$VC$m3)) next
    out[[paste0(s, "_ci")]] <- ci(draws(k, function(eta)
      GJRM::esp.tr(eta, mar)$vrb))
  }
  out
}

