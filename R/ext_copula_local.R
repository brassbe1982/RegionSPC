# Layer 9, Section 5.2.3 of the companion article: the copula family
# selected locally (by region, by country or for the flagged set) on the
# PIT residuals of the fitted margins, with lower-tail dependence.

# Kendall's tau and tail dependence of the one-parameter families ---------

.debye1 <- function(t) {
  if (abs(t) < 1e-8) return(1)
  stats::integrate(function(s) ifelse(s == 0, 1, s / expm1(s)), 0, t)$value / t
}

.cop_tau <- function(family, rotation, par, par2 = NA) {
  # rotated (90, 270) families: the parameter of the unrotated copula (it
  # is negative in the VineCopula convention, positive in rvinecopulib's)
  if (rotation %in% c(90, 270)) par <- abs(par)
  tau <- switch(family,
    indep = 0,
    gaussian = , t = 2 / pi * asin(par),
    clayton = par / (par + 2),
    gumbel = 1 - 1 / par,
    frank = 1 - 4 / par * (1 - .debye1(par)),
    joe = {
      # Joe (1997): 1 - 4 * sum_k 1 / (k (theta k + 2) (theta (k - 1) + 2))
      k <- seq_len(5000)
      1 - 4 * sum(1 / (k * (par * k + 2) * (par * (k - 1) + 2)))
    },
    NA_real_)
  if (rotation %in% c(90, 270)) -tau else tau
}

.cop_tails <- function(family, rotation, par, par2 = NA) {
  lo <- up <- 0
  if (family == "t") {
    lo <- up <- 2 * stats::pt(-sqrt((par2 + 1) * (1 - par) / (1 + par)),
                              par2 + 1)
  } else if (rotation %in% c(0, 180)) {
    a <- switch(family, clayton = 2^(-1 / par), 0)          # lower corner
    b <- switch(family, gumbel = , joe = 2 - 2^(1 / par), 0) # upper corner
    if (rotation == 0) { lo <- a; up <- b } else { lo <- b; up <- a }
  }
  c(lambda_L = lo, lambda_U = up)
}

.gjrm_code <- function(family, rotation) {
  base <- switch(family, gaussian = "N", t = "T", clayton = "C",
                 gumbel = "G", joe = "J", frank = "F", indep = "indep", NA)
  if (family %in% c("clayton", "gumbel", "joe")) paste0(base, rotation) else
    base
}

# log densities for the ML grid -----------------------------------------------

.ldens <- function(family, par, u, v) {
  switch(family,
    gaussian = {
      x <- stats::qnorm(u); y <- stats::qnorm(v)
      -0.5 * log(1 - par^2) -
        (par^2 * (x^2 + y^2) - 2 * par * x * y) / (2 * (1 - par^2))
    },
    clayton = log1p(par) - (1 + par) * (log(u) + log(v)) -
      (2 + 1 / par) * log(u^(-par) + v^(-par) - 1),
    gumbel = {
      x <- -log(u); y <- -log(v)
      S <- x^par + y^par
      A <- S^(1 / par)
      -A - log(u) - log(v) + (par - 1) * (log(x) + log(y)) +
        (-2 + 2 / par) * log(S) + log1p((par - 1) / A)
    },
    frank = {
      e <- -expm1(-par)
      log(abs(par * e)) - par * (u + v) -
        2 * log(abs(e - (-expm1(-par * u)) * (-expm1(-par * v))))
    })
}

.grid_families <- list(
  gaussian = c(0, -0.99, 0.99), clayton = c(0, 1e-4, 30),
  clayton180 = c(180, 1e-4, 30), gumbel = c(0, 1, 20),
  gumbel180 = c(180, 1, 20), frank = c(0, -40, 40))

.bicop_grid <- function(u, v, w, families = names(.grid_families),
                        indep = TRUE) {
  w <- w / mean(w)
  # independence is the baseline of the selection, not of a single-family
  # fit (indep = FALSE: the AIC of the Gaussian copula itself)
  best <- if (indep) list(family = "indep", rotation = 0, par = 0,
                          par2 = NA, loglik = 0, npars = 0, aic = 0) else
    list(aic = Inf)
  for (fm in families) {
    spec <- .grid_families[[fm]]
    fam <- sub("180$", "", fm)
    rot <- spec[1]
    uu <- if (rot == 180) 1 - u else u
    vv <- if (rot == 180) 1 - v else v
    nll <- function(p) {
      l <- .ldens(fam, p, uu, vv)
      if (any(!is.finite(l))) return(1e100)
      -sum(w * l)
    }
    o <- stats::optimize(nll, spec[2:3])
    ll <- -o$objective
    aic <- -2 * ll + 2
    if (aic < best$aic)
      best <- list(family = fam, rotation = rot, par = o$minimum, par2 = NA,
                   loglik = ll, npars = 1, aic = aic)
  }
  best
}

.bicop_rvine <- function(u, v, w, family_set) {
  f <- rvinecopulib::bicop(cbind(u, v), family_set = family_set,
                           selcrit = "aic", weights = w / mean(w),
                           keep_data = FALSE)
  fam <- f$family
  par <- as.numeric(f$parameters)
  list(family = fam, rotation = f$rotation,
       par = if (length(par)) par[1] else 0,
       par2 = if (length(par) > 1) par[2] else NA,
       loglik = f$loglik, npars = f$npars,
       aic = -2 * f$loglik + 2 * f$npars)
}

.bicop_vine <- function(u, v, w, familyset) {
  f <- VineCopula::BiCopSelect(u, v, familyset = familyset,
                               selectioncrit = "AIC", weights = w / mean(w),
                               rotations = FALSE)
  map <- c("0" = "indep", "1" = "gaussian", "2" = "t", "3" = "clayton",
           "4" = "gumbel", "5" = "frank", "6" = "joe")
  code <- f$family
  rot <- if (code >= 30) 270 else if (code >= 20) 90 else if (code >= 10)
    180 else 0
  # rotated 90/270 families have negative parameters in VineCopula: store
  # the parameter of the unrotated copula, as rvinecopulib does
  list(family = unname(map[as.character(code %% 10)]), rotation = rot,
       par = if (rot %in% c(90, 270)) abs(f$par) else f$par,
       par2 = if (code %% 10 == 2) f$par2 else NA,
       loglik = f$logLik, npars = f$npars %||% (1 + (code %% 10 == 2)),
       aic = f$AIC)
}

.emp_tail <- function(u, v, w, q) sum(w * (u < q & v < q)) / sum(w) / q

#' Local copula selection and lower-tail dependence
#'
#' Selects the copula family separately for each region, each country or a
#' set of flagged regions, on the probability integral transforms (PIT) of
#' the fitted MPLPMS margins (Section 5.2.3 of the companion article). The
#' MPLPMS imposes one family (Gaussian, without tail dependence) on all
#' 103 regions; local selection shows where another form of dependence fits
#' better and, in particular, where joint extremes in the lower tail (a
#' shock compressing food and non-food spending at once) are more frequent
#' than the Gaussian copula implies.
#'
#' The PIT pairs \eqn{(u_1, u_2)} come from [mplpms_pit()]; since the
#' margins condition on the covariates and on the regional effects, the
#' pairs of a unit are its copula data. For each unit with at least `min_n`
#' households the family is selected by AIC (survey weights, normalised to
#' mean 1, enter the likelihood) with one of three engines:
#' * `"rvinecopulib"`: `rvinecopulib::bicop()` over `families`
#'   (rotations included);
#' * `"VineCopula"`: `VineCopula::BiCopSelect()` over the same families;
#' * `"grid"`: a built-in maximum-likelihood fit of the Gaussian, Clayton,
#'   survival Clayton, Gumbel, survival Gumbel and Frank copulas (the
#'   one-parameter GJRM families), with independence as the baseline.
#' `"auto"` uses the first available.
#'
#' For every unit the result gives the family, its GJRM code (to refit with
#' [mplpms()]), Kendall's tau, the lower- and upper-tail dependence
#' coefficients \eqn{\lambda_L, \lambda_U}{lambda_L, lambda_U} of the
#' selected family (Clayton \eqn{2^{-1/\theta}}{2^(-1/theta)}; survival
#' Gumbel and Joe \eqn{2 - 2^{1/\theta}}{2 - 2^(1/theta)}; t
#' \eqn{2 t_{\nu+1}(-\sqrt{(\nu+1)(1-\rho)/(1+\rho)})}{2 t(nu+1)(-sqrt((nu
#' + 1)(1 - rho)/(1 + rho)))}; 0 for the Gaussian and Frank copulas), the
#' AIC gain over the Gaussian copula and the model-free lower-tail
#' concentration \eqn{P(U_1 < q, U_2 < q)/q}{P(U1 < q, U2 < q) / q} at
#' `q = 0.05` and `0.10` (for the Gaussian copula with tau 0.35 it is about
#' 0.28 at q = 0.10 and tends to 0 as q goes to 0).
#'
#' @param x An `mplpms` fit or an [mplpms_pit()] data frame.
#' @param by Unit column: `"region_id"` (default), `"country"` or any
#'   column of `x`.
#' @param flagged Optional vector of units (values of `by`, e.g. the
#'   regions of [spc_register()]). Only those units are fitted, plus two
#'   pooled rows: `"flagged set"` and `"other units"`.
#' @param families Candidate families (rvinecopulib names: `"gaussian"`,
#'   `"t"`, `"clayton"`, `"gumbel"`, `"frank"`, `"joe"`).
#' @param engine `"auto"`, `"rvinecopulib"`, `"VineCopula"` or `"grid"`.
#' @param min_n Smallest number of households of a unit.
#' @param weighted Use the survey weights.
#' @return An object of class `spc_local_copula`: a data frame with one row
#'   per unit: `unit`, `n`, `family`, `rotation`, `gjrm_code`, `par`,
#'   `par2`, `tau`, `lambda_L`, `lambda_U`, `aic`, `aic_gaussian`,
#'   `delta_aic_gaussian` (AIC of the Gaussian copula minus that of the
#'   selected family; positive when the selected family fits better),
#'   `emp_lambda05`, `emp_lambda10`. Attributes `by`, `engine`. Its
#'   `plot()` method draws the lower-tail dependence chart (or a map).
#' @seealso [mplpms_pit()], [margin_diagnostics()], [mplpms_compare()]
#' @export
#' @examples
#' # copula data with Clayton (lower-tail) dependence in region "A"
#' set.seed(3)
#' n <- 600
#' th <- 2
#' u <- runif(n); t <- runif(n)
#' v <- ((t^(-th / (1 + th)) - 1) * u^(-th) + 1)^(-1 / th)  # Clayton draw
#' pit <- data.frame(region_id = rep(c("A", "B"), each = n),
#'                   u1 = c(u, runif(n)), u2 = c(v, runif(n)), weight = 1)
#' lc <- local_copula(pit, engine = "grid")
#' lc[, c("unit", "family", "tau", "lambda_L", "emp_lambda10")]
#' plot(lc)
local_copula <- function(x, by = "region_id", flagged = NULL,
                         families = c("gaussian", "t", "clayton", "gumbel",
                                      "frank", "joe"),
                         engine = c("auto", "rvinecopulib", "VineCopula",
                                    "grid"),
                         min_n = 100, weighted = TRUE) {
  engine <- match.arg(engine)
  if (engine == "auto")
    engine <- if (requireNamespace("rvinecopulib", quietly = TRUE))
      "rvinecopulib" else if (requireNamespace("VineCopula", quietly = TRUE))
        "VineCopula" else "grid"
  if (engine == "rvinecopulib") .need("rvinecopulib")
  if (engine == "VineCopula") .need("VineCopula")
  d <- .as_pit(x)
  if (!by %in% names(d)) stop("Column '", by, "' not found.", call. = FALSE)
  w <- if (weighted && "weight" %in% names(d)) d$weight else rep(1, nrow(d))
  eps <- 1e-10
  u1 <- pmin(pmax(d$u1, eps), 1 - eps)
  u2 <- pmin(pmax(d$u2, eps), 1 - eps)
  unit <- as.character(d[[by]])
  groups <- split(seq_len(nrow(d)), unit)
  if (!is.null(flagged)) {
    flagged <- as.character(flagged)
    miss <- setdiff(flagged, names(groups))
    if (length(miss))
      warning("Flagged unit(s) not in the data: ",
              paste(utils::head(miss, 10), collapse = ", "), call. = FALSE)
    fl <- intersect(flagged, names(groups))
    groups <- c(groups[fl],
                list(`flagged set` = which(unit %in% fl),
                     `other units` = which(!unit %in% fl)))
  }
  vc_codes <- c(gaussian = 1, t = 2, clayton = 3, gumbel = 4, frank = 5,
                joe = 6)
  vc_set <- unlist(lapply(families, function(f) {
    k <- vc_codes[[f]]
    if (f %in% c("gaussian", "t", "frank")) k else k + c(0, 10, 20, 30)
  }))
  grid_set <- intersect(names(.grid_families),
                        c(families, paste0(families, "180")))
  if (!"gaussian" %in% grid_set) grid_set <- c("gaussian", grid_set)
  rows <- list()
  for (g in names(groups)) {
    i <- groups[[g]]
    if (length(i) < min_n) next
    a <- u1[i]; b <- u2[i]; wi <- w[i]
    sel <- switch(engine,
      rvinecopulib = .bicop_rvine(a, b, wi, families),
      VineCopula = .bicop_vine(a, b, wi, vc_set),
      grid = .bicop_grid(a, b, wi, grid_set))
    ga <- switch(engine,
      rvinecopulib = .bicop_rvine(a, b, wi, "gaussian"),
      VineCopula = .bicop_vine(a, b, wi, 1),
      grid = .bicop_grid(a, b, wi, "gaussian", indep = FALSE))
    tl <- .cop_tails(sel$family, sel$rotation, sel$par, sel$par2)
    rows[[length(rows) + 1]] <- data.frame(
      unit = g, n = length(i), family = sel$family,
      rotation = sel$rotation, gjrm_code = .gjrm_code(sel$family,
                                                      sel$rotation),
      par = sel$par, par2 = sel$par2,
      tau = .cop_tau(sel$family, sel$rotation, sel$par, sel$par2),
      lambda_L = tl[["lambda_L"]], lambda_U = tl[["lambda_U"]],
      aic = sel$aic, aic_gaussian = ga$aic,
      delta_aic_gaussian = ga$aic - sel$aic,
      emp_lambda05 = .emp_tail(a, b, wi, 0.05),
      emp_lambda10 = .emp_tail(a, b, wi, 0.10),
      stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows)
  if (is.null(out)) stop("No unit has at least ", min_n, " households.",
                         call. = FALSE)
  rownames(out) <- NULL
  structure(out, class = c("spc_local_copula", "data.frame"), by = by,
            engine = engine)
}

#' @export
print.spc_local_copula <- function(x, ...) {
  if (is.null(attr(x, "engine"))) return(NextMethod())
  d <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  .catw("<spc_local_copula> ", .nn(nrow(d), "unit"), " by '", attr(x, "by"),
        "' (engine ", attr(x, "engine"), ")\n")
  tb <- table(paste0(d$family, ifelse(d$rotation != 0,
                                      paste0(" (", d$rotation, ")"), "")))
  .catw("  families selected: ",
        paste(names(tb), tb, sep = " ", collapse = "; "), "\n")
  .catw("  units with lower-tail dependence (lambda_L > 0): ",
        sum(d$lambda_L > 0), "; median tau ",
        signif(stats::median(d$tau), 3), "\n")
  invisible(x)
}

#' @param type `"chart"` (lambda_L by unit, ordered, coloured by family,
#'   with the model-free tail concentration at q = 0.10 as open circles) or
#'   `"map"` (choropleth of lambda_L; needs `geometry`).
#' @param geometry `sf` layer for `type = "map"` (default
#'   [bloc_geometry()]).
#' @param id Identifier column of `geometry`.
#' @param top Number of units shown in the chart (largest lambda_L first).
#' @param y Ignored.
#' @param ... Ignored.
#' @rdname local_copula
#' @export
plot.spc_local_copula <- function(x, y = NULL, type = c("chart", "map"),
                                  geometry = NULL, id = "region_id",
                                  top = 40, ...) {
  .need("ggplot2", "for the lower-tail dependence chart")
  type <- match.arg(type)
  d <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  if (type == "map") {
    geometry <- geometry %||% bloc_geometry()
    geometry$.value <- d$lambda_L[match(as.character(geometry[[id]]),
                                        d$unit)]
    return(ggplot2::ggplot(geometry) +
      ggplot2::geom_sf(ggplot2::aes(fill = .data$.value), colour = "grey30",
                       linewidth = 0.15) +
      ggplot2::scale_fill_viridis_c(name = "lambda_L", na.value = "grey90") +
      ggplot2::theme_void())
  }
  d <- d[order(-d$lambda_L, -d$emp_lambda10), , drop = FALSE]
  d <- utils::head(d, top)
  d$unit <- factor(d$unit, levels = rev(d$unit))
  d$family_lab <- paste0(d$family, ifelse(d$rotation != 0,
                                          paste0(" ", d$rotation), ""))
  ggplot2::ggplot(d, ggplot2::aes(y = .data$unit)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = .data$lambda_L,
                                       yend = .data$unit), colour = "grey70") +
    ggplot2::geom_point(ggplot2::aes(x = .data$lambda_L,
                                     colour = .data$family_lab), size = 2) +
    ggplot2::geom_point(ggplot2::aes(x = .data$emp_lambda10), shape = 1,
                        colour = "grey30") +
    ggplot2::labs(x = "Lower-tail dependence (points: selected family; circles: empirical at q = 0.10)",
                  y = NULL, colour = "Family") +
    ggplot2::theme_minimal()
}
