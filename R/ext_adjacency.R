# Layer 9, Section 5.2.4 of the companion article: sensitivity of the
# regional effects to the neighbourhood graph of the MRF smoother.

.adj_graph <- function(type, geometry, k, d) {
  if (identical(type, "legacy")) {
    a <- list(xt = list(nb = .waemu_legacy_nb), type = "legacy")
    a$links <- sum(lengths(.waemu_legacy_nb)) / 2
    return(a)
  }
  a <- mplpms_adjacency(geometry, type = type, k = k, d = d)
  list(xt = a$xt, type = type,
       links = sum(lengths(a$xt$nb)) / 2)
}

.top_overlap <- function(a, b, ids, m, top = TRUE) {
  o <- if (top) order(-a) else order(a)
  p <- if (top) order(-b) else order(b)
  length(intersect(ids[o][seq_len(m)], ids[p][seq_len(m)]))
}

#' Sensitivity of the regional effects to the adjacency graph
#'
#' Re-estimates the regional effects under alternative neighbourhood graphs
#' of the Markov random field smoother and compares the regional maps by
#' rank correlation (Section 5.2.4 of the companion article): queen and
#' rook contiguity, contiguity within national borders, distance bands and
#' k nearest neighbours (see [region_adjacency()]; islands are linked to
#' their nearest region as in [mplpms_adjacency()]), and, for WAEMU, the
#' scrambled graph of the published fit (`"legacy"`, audit finding A9).
#'
#' The compared quantity is the **regional total effect**, the country
#' random effect plus the spatial effect of the region, because under
#' within-country contiguity the MRF absorbs the country levels; the
#' spatial effect alone is also reported. Two engines:
#' * `"gam"` (default): each mean equation (log food, log non-food) is
#'   fitted on its own with `mgcv::bam()` (Gaussian on the log scale, which
#'   is the log-normal margin), using the survey weights normalised to mean
#'   1. Fast enough for the full sample.
#' * `"mplpms"`: the full copula regression [mplpms()] with a reduced
#'   formula (the regional smoother in the mean and dependence equations,
#'   not in the scale equations), on a subsample `n`; it adds the
#'   dependence equation.
#'
#' @param profile An [as_profile()] / [legacy_profile()] object.
#' @param types Graph types; `reference` must be among them.
#' @param reference Graph against which the others are compared.
#' @param engine `"gam"` or `"mplpms"`.
#' @param geometry `sf` layer of the regions (default [bloc_geometry()]).
#' @param covariates Covariates of the mean equations (`"year"` and
#'   `"wave"` enter as factors, `"hage"` as a smooth).
#' @param k,d Parameters of the `"knn"` and `"distance"` graphs.
#' @param n Optional subsample size ([subsample_profile()]).
#' @param top Size of the top and bottom sets compared.
#' @param region,country Region and country columns.
#' @param seed Seed of the subsample.
#' @param ... Further arguments for [mplpms()] (engine `"mplpms"`).
#' @return An object of class `spc_adjacency_sensitivity`: a list with
#'   `effects` (long: `type`, `parameter`, `region_id`, `region_effect`,
#'   `total`), `comparison` (per type and parameter: Spearman and Pearson
#'   correlations of the total effects with the reference, Spearman of the
#'   spatial effects, the largest absolute difference, and the overlaps of
#'   the `top` highest and lowest regions), `graphs` (links per type) and
#'   `settings`.
#' @seealso [region_adjacency()], [mplpms_adjacency()], [mplpms()]
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("mgcv", quietly = TRUE)) {
#'   set.seed(6)
#'   sim <- mplpms_simulate(n = 1500, n_regions = 12, ncol = 4)
#'   as <- adjacency_sensitivity(sim$data, types = c("rook", "queen", "knn"),
#'                               reference = "rook",
#'                               geometry = sim$geometry,
#'                               covariates = c("year", "x1", "x2"), k = 3)
#'   as$comparison
#' }
#' }
adjacency_sensitivity <- function(profile,
                                  types = c("queen", "rook",
                                            "within_country", "distance",
                                            "knn"),
                                  reference = types[1],
                                  engine = c("gam", "mplpms"),
                                  geometry = bloc_geometry(),
                                  covariates = c("year", "wave", "Residency",
                                                 "hgender2", "hage", "heduc2",
                                                 "hhsize"),
                                  k = 4, d = NULL, n = NULL, top = 10,
                                  region = "region_id", country = "country",
                                  seed = 1, ...) {
  engine <- match.arg(engine)
  if (!reference %in% types)
    stop("'reference' must be one of 'types'.", call. = FALSE)
  if (!is.null(n)) profile <- subsample_profile(profile, n, seed = seed)
  graphs <- lapply(types, .adj_graph, geometry = geometry, k = k, d = d)
  names(graphs) <- types
  rec <- .mplpms_recode_profile(profile, "auto")
  dat <- rec$data
  cv <- covariates[vapply(covariates, function(v)
    v %in% names(dat) && length(unique(dat[[v]][!is.na(dat[[v]])])) > 1,
    logical(1))]
  ids <- as.character(geometry[[region]])
  dat <- dat[as.character(dat[[region]]) %in% ids, , drop = FALSE]
  reg_cty <- unique(data.frame(r = as.character(dat[[region]]),
                               c = as.character(dat[[country]]),
                               stringsAsFactors = FALSE))
  reg_cty <- reg_cty[!duplicated(reg_cty$r), ]
  eff <- list()
  stats_tab <- list()
  for (ty in types) {
    xt <- graphs[[ty]]$xt
    if (engine == "gam") {
      .need("mgcv", "for adjacency_sensitivity(engine = \"gam\")")
      e <- .adj_gam(dat, cv, xt, region, country, reg_cty)
    } else {
      .need_gjrm()
      e <- .adj_mplpms(dat, cv, xt, region, country, ...)
    }
    e$effects$type <- ty
    eff[[ty]] <- e$effects
    stats_tab[[ty]] <- data.frame(type = ty, links = graphs[[ty]]$links,
                                  e$stats, stringsAsFactors = FALSE)
  }
  eff <- do.call(rbind, eff)
  rownames(eff) <- NULL
  ref <- eff[eff$type == reference, ]
  cmp <- list()
  for (ty in setdiff(types, reference)) for (pa in unique(eff$parameter)) {
    a <- ref[ref$parameter == pa, ]
    b <- eff[eff$type == ty & eff$parameter == pa, ]
    b <- b[match(a$region_id, b$region_id), ]
    ok <- is.finite(a$total) & is.finite(b$total)
    m <- min(top, sum(ok))
    cmp[[length(cmp) + 1]] <- data.frame(
      type = ty, reference = reference, parameter = pa, regions = sum(ok),
      spearman_total = stats::cor(a$total[ok], b$total[ok],
                                  method = "spearman"),
      pearson_total = stats::cor(a$total[ok], b$total[ok]),
      spearman_region = suppressWarnings(stats::cor(
        a$region_effect[ok], b$region_effect[ok], method = "spearman")),
      max_abs_diff = max(abs(a$total[ok] - b$total[ok])),
      top_overlap = .top_overlap(a$total[ok], b$total[ok],
                                 a$region_id[ok], m, TRUE),
      bottom_overlap = .top_overlap(a$total[ok], b$total[ok],
                                    a$region_id[ok], m, FALSE),
      top = m, stringsAsFactors = FALSE)
  }
  cmp <- do.call(rbind, cmp)
  rownames(cmp) <- NULL
  structure(list(effects = eff, comparison = cmp,
                 graphs = do.call(rbind, stats_tab),
                 settings = list(engine = engine, reference = reference,
                                 n = nrow(dat), covariates = cv,
                                 subsample = attr(profile, "subsample"))),
            class = "spc_adjacency_sensitivity")
}

.adj_gam <- function(dat, cv, xt, region, country, reg_cty) {
  lev <- names(xt$nb %||% xt$polys)
  d <- dat
  d[[region]] <- factor(as.character(d[[region]]), levels = lev)
  d[[country]] <- factor(d[[country]])
  for (v in cv) if (is.character(d[[v]]) || v %in% c("year", "wave"))
    d[[v]] <- factor(d[[v]])
  w <- if ("weight" %in% names(d)) d$weight else rep(1, nrow(d))
  d$.w <- w / mean(w)
  rhs <- c(vapply(cv, function(v) if (v == "hage") "s(hage)" else v, ""),
           paste0("s(", country, ", bs = \"re\")"),
           paste0("s(", region, ", bs = \"mrf\", xt = xt)"))
  out <- list(); st <- list()
  env <- new.env(parent = environment())
  assign("xt", xt, envir = env)
  nd <- d[rep(1, nrow(reg_cty)), , drop = FALSE]
  nd[[region]] <- factor(reg_cty$r, levels = lev)
  nd[[country]] <- factor(reg_cty$c, levels = levels(d[[country]]))
  for (y in c("food", "nonfood")) {
    d$.ly <- log(d[[y]])
    fo <- stats::as.formula(paste(".ly ~", paste(rhs, collapse = " + ")),
                            env = env)
    g <- mgcv::bam(fo, data = d, weights = d$.w, discrete = TRUE,
                   method = "fREML")
    tm <- stats::predict(g, newdata = nd, type = "terms")
    cr <- grep(paste0("^s\\(", country, "\\)"), colnames(tm))
    rr <- grep(paste0("^s\\(", region, "\\)"), colnames(tm))
    pa <- if (y == "food") "mu1" else "mu2"
    out[[y]] <- data.frame(parameter = pa, region_id = reg_cty$r,
                           region_effect = as.numeric(tm[, rr]),
                           total = as.numeric(tm[, rr]) +
                             if (length(cr)) as.numeric(tm[, cr]) else 0,
                           stringsAsFactors = FALSE)
    s <- summary(g)$s.table
    st[[y]] <- data.frame(parameter = pa,
                          edf_region = s[grep(paste0("^s\\(", region),
                                              rownames(s)), "edf"],
                          aic = stats::AIC(g))
  }
  st <- do.call(rbind, st)
  wide <- data.frame(edf_region_mu1 = st$edf_region[1],
                     edf_region_mu2 = st$edf_region[2],
                     aic_mu1 = st$aic[1], aic_mu2 = st$aic[2])
  list(effects = do.call(rbind, out), stats = wide)
}

.adj_mplpms <- function(dat, cv, xt, region, country, ...) {
  fm <- suppressMessages(mplpms_formula(dat, mean_covariates = cv,
                                        disp_covariates = intersect(
                                          cv, c("year", "wave", "Residency")),
                                        region = region, country = country,
                                        xt = xt))
  fm <- .drop_terms(fm, c("sigma1", "sigma2"), region)
  args <- list(...)
  args$recode <- "none"
  fit <- do.call(mplpms, c(list(dat, formula = fm), args))
  rg <- mplpms_regional(fit)
  sm <- mplpms_smooths(fit, age = "hage", country = country)
  e <- rg$effects
  cty <- unique(data.frame(r = as.character(fit$frame[[region]]),
                           c = as.character(fit$frame[[country]]),
                           stringsAsFactors = FALSE))
  ce <- sm$country
  add <- if (is.null(ce)) 0 else
    ce$estimate[match(paste(e$parameter, cty$c[match(e$region_id, cty$r)]),
                      paste(ce$parameter, ce$country))]
  add[is.na(add)] <- 0
  out <- data.frame(parameter = e$parameter, region_id = e$region_id,
                    region_effect = e$estimate, total = e$estimate + add,
                    stringsAsFactors = FALSE)
  list(effects = out,
       stats = data.frame(aic = stats::AIC(fit),
                          regular = fit$regularity$regular,
                          time_min = fit$time))
}

#' @export
print.spc_adjacency_sensitivity <- function(x, ...) {
  .catw("<spc_adjacency_sensitivity> engine '", x$settings$engine,
        "', reference graph '", x$settings$reference, "'\n")
  c2 <- x$comparison
  c2[, c("spearman_total", "pearson_total", "spearman_region",
         "max_abs_diff")] <- lapply(c2[, c("spearman_total", "pearson_total",
                                           "spearman_region",
                                           "max_abs_diff")], signif, 3)
  print(c2[, c("type", "parameter", "spearman_total", "spearman_region",
               "max_abs_diff", "top_overlap", "bottom_overlap", "top")],
        row.names = FALSE)
  invisible(x)
}
