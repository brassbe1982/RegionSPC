#' Phase I indices by region, country or bloc
#'
#' Computes the Phase I inequality and poverty indices of every group and
#' survey year of a profile, their design-based standard errors and their
#' growth between two years.
#'
#' **Corrected defaults** (`legacy = FALSE`):
#' * survey weights: `weight` (the household weight), multiplied by
#'   `hhsize` when `unit = "person"` so that the indices describe persons;
#' * each household is compared with its **own** country and year poverty
#'   line (`poverty_line`, or `<welfare>_line` when [welfare_measure()]
#'   created one);
#' * FGT labels are standard: `fgt0` headcount ratio, `fgt1` poverty gap,
#'   `fgt2` severity;
#' * growth `"simple"`, \eqn{100 (I_2 - I_1)/I_1}, as stated in Table 4 of
#'   the companion article;
#' * the weighted Gini (also inside Sen and Sen-Shorrocks-Thon) is the
#'   scale-invariant Langel-Tillé estimator, not the `convey::svygini()`
#'   form; see [gini_index()];
#' * zero or negative welfare is excluded only from the indices that need
#'   positive welfare (Atkinson, generalised entropy, Watts); the Gini, Sen,
#'   Sen-Shorrocks-Thon and FGT indices keep those households (a household
#'   with zero consumption is poor);
#' * standard errors by linearisation (influence functions of the
#'   estimators, variance by [survey::svyrecvar()] with clusters nested in
#'   strata; the design is `svydesign(ids = ~cluster, strata = ~strata,
#'   weights = ~weight, nest = TRUE)`, strata being country x year x survey
#'   region x milieu by default, and a cluster being a (stratum, cluster)
#'   pair, so cluster codes may repeat across strata); each group is a
#'   domain of the whole design, as in
#'   `convey::svyfgt()` (with single-cluster strata and
#'   `lonely_psu = "adjust"`, `convey::svygini()` on a subset design centres
#'   lonely clusters on the subset only, which changes the SE slightly), or by
#'   a Rao-Wu rescaled cluster bootstrap within
#'   strata (`se = "bootstrap"`).
#'
#' **Legacy mode** (`legacy = TRUE`) reproduces the published Phase I tables
#' exactly (audit findings A1 to A4): unweighted, per household, welfare
#' `total / hhsize` (`CapSpendg`), the Burkina Faso poverty lines 194,628.8
#' (2018) and 247,806 (2021) for every region and country, `foster0` =
#' `ineq::Foster(parameter = 0)` (the mean over all households of the inverse
#' poverty gap ratio of the poor: not a poverty measure), `foster1` =
#' `ineq::Foster(parameter = 1)` (the headcount ratio), Atkinson with
#' \eqn{\epsilon = 0.5}, `Gini(corr = FALSE)`, and midpoint growth. Column
#' names are those of the published tables (`Atkinson_2018`, `Gini_2018`,
#' ..., `foster1_change`).
#'
#' @param profile An [as_profile()] object.
#' @param by `"region"` (country x region), `"country"`, `"bloc"`, or the
#'   name(s) of other profile column(s) defining groups.
#' @param welfare Name of the welfare column; `NULL` (default) uses nominal
#'   consumption per capita, `total / hhsize`, the measure of the companion
#'   article. For the official-measure robustness check, create the World
#'   Bank's real consumption per capita with
#'   `welfare_measure(profile, concept = "pcexp", name = "real_pc")` and pass
#'   `welfare = "real_pc"`; with the default person weights this reproduces
#'   the official national headcount rates of the EHCVM.
#' @param unit `"person"` (default) or `"household"`.
#' @param indices Indices to compute; default all of `"gini"`,
#'   `"atkinson"`, `"ge0"`, `"ge1"` (Theil), `"ge2"`, `"watts"`, `"sen"`,
#'   `"sst"`, `"fgt0"`, `"fgt1"`, `"fgt2"`.
#' @param epsilon Atkinson inequality aversion.
#' @param legacy Reproduce the published (legacy) computation.
#' @param se `"linearization"` (default), `"bootstrap"` or `"none"`.
#' @param growth `"simple"` (default) or `"midpoint"`; see [growth_rate()].
#' @param years The two years to compare (base first); default the first
#'   and last years of the profile.
#' @param line Name of the poverty-line column (overrides the default).
#' @param weights Logical; `FALSE` gives unweighted indices.
#' @param B Number of bootstrap replicates.
#' @param seed Optional random seed for the bootstrap.
#' @param legacy_lines Named vector of the legacy poverty lines by year.
#' @param layout `"wide"` (default) or `"long"`; see [spc_layout()].
#' @param lonely_psu Rule for strata with a single cluster, as the
#'   `survey.lonely.psu` option of `survey`: `"adjust"` (default; centre
#'   at the grand mean), `"certainty"`, `"remove"`, `"average"` or
#'   `"fail"`. Used by the linearisation; the bootstrap treats such strata
#'   as certainty units (no variance contribution).
#' @return An object of class `spc_index_table` (a data frame) with
#'   attributes `long` (the long table: group columns, `year`, `index`,
#'   `value`, `se`, `n`, `pop` and, in corrected mode, `df`: the design
#'   degrees of freedom of the estimate, clusters minus strata of the group,
#'   used by [confint.spc_index_table()] and [spc_signals()] for t-based
#'   intervals and p-values), `by`, `years`, `growth`, `legacy`, `se`,
#'   `unit` and `layout`. In the wide layout a growth rate that is undefined
#'   (zero base value, e.g. no poor household in the base year) is `NA`,
#'   never `Inf` or `NaN`; see [spc_layout()].
#' @seealso [growth_rate()], [gini_index()], [spc_layout()]
#' @export
#' @examples
#' p <- as_profile(waemu_synthetic)
#' tab <- spc_indices(p, by = "country", indices = c("gini", "fgt0", "watts"))
#' tab
#' summary(tab)
#' spc_layout(tab, "long")[1:6, ]
#' # legacy (published) computation
#' spc_indices(p, by = "country", legacy = TRUE)
spc_indices <- function(profile, by = "region", welfare = NULL,
                        unit = c("person", "household"), indices = NULL,
                        epsilon = 0.5, legacy = FALSE,
                        se = c("linearization", "bootstrap", "none"),
                        growth = c("simple", "midpoint"), years = NULL,
                        line = NULL, weights = TRUE, B = 200, seed = NULL,
                        legacy_lines = c("2018" = 194628.8, "2021" = 247806),
                        layout = c("wide", "long"),
                        lonely_psu = "adjust") {
  stopifnot(is.data.frame(profile))
  unit <- match.arg(unit)
  se <- match.arg(se)
  growth <- match.arg(growth)
  layout <- match.arg(layout)
  p <- as.data.frame(profile)

  if (legacy) {
    x <- p$total / p$hhsize
    z <- unname(legacy_lines[as.character(p$year)])
    if (anyNA(z))
      stop("No legacy poverty line for year(s): ",
           paste(unique(p$year[is.na(z)]), collapse = ", "), call. = FALSE)
    w <- rep(1, nrow(p))
    indices <- c("atkinson", "gini", "watts", "sen", "foster0", "fgt0")
    epsilon <- 0.5
    growth <- "midpoint"
    se <- "none"
    unit <- "household"
    wname <- "CapSpendg"
  } else {
    wname <- welfare %||% "total/hhsize"
    x <- if (is.null(welfare)) p$total / p$hhsize else {
      if (!welfare %in% names(p)) stop("Welfare column '", welfare,
                                       "' not found.", call. = FALSE)
      as.numeric(p[[welfare]])
    }
    lname <- line %||% (if (!is.null(welfare) &&
                            paste0(welfare, "_line") %in% names(p))
                          paste0(welfare, "_line") else "poverty_line")
    z <- as.numeric(p[[lname]])
    w <- if (weights) p$weight else rep(1, nrow(p))
    if (unit == "person") w <- w * p$hhsize
    indices <- indices %||% .all_indices
    bad <- setdiff(indices, .all_indices)
    if (length(bad)) stop("Unknown index: ", paste(bad, collapse = ", "),
                          call. = FALSE)
  }

  # groups -----------------------------------------------------------------
  gcols <- switch(by[1], region = c("country", "region"), country = "country",
                  bloc = character(), by)
  if (length(gcols) && !all(gcols %in% names(p)))
    stop("Grouping column(s) not found: ",
         paste(setdiff(gcols, names(p)), collapse = ", "), call. = FALSE)
  gkey <- if (length(gcols)) do.call(paste, c(lapply(gcols, function(g)
    as.character(p[[g]])), sep = "\r")) else rep(attr(profile, "bloc") %||%
                                                 "bloc", nrow(p))
  gyr <- paste(gkey, p$year, sep = "\n")

  ok <- is.finite(x) & is.finite(z) & z > 0 & is.finite(w) & w > 0
  # zero or negative welfare is dropped only from the indices that need
  # positive welfare; a household with zero consumption still counts as poor
  ipos <- intersect(indices, c("atkinson", "ge0", "ge1", "ge2", "watts"))
  okp <- ok & x > 0
  if (any(!ok)) {
    warning(sum(!ok), " household(s) with missing welfare, line or weight, ",
            "or a non-positive line or weight, excluded.", call. = FALSE)
  }
  if (length(ipos) && any(ok & !okp)) {
    warning(sum(ok & !okp), " household(s) with zero or negative welfare ",
            "excluded from ", paste(ipos, collapse = ", "), ".", call. = FALSE)
  }
  lev <- unique(gyr[ok])
  # natural order of the groups, column by column ("Region 9" before
  # "Region 10"), then year
  lk <- strsplit(sub("\n.*$", "", lev), "\r", fixed = TRUE)
  lcols <- lapply(seq_len(max(1L, length(gcols))), function(j)
    vapply(lk, function(v) if (length(v) >= j) v[j] else "", ""))
  lev <- lev[do.call(.natural_order,
                     c(lcols, list(as.integer(sub("^.*\n", "", lev)))))]
  gi <- match(gyr, lev)
  G <- length(lev)
  est <- sem <- nn <- NN <- dfm <- matrix(NA_real_, G, length(indices),
                                          dimnames = list(NULL, indices))
  fams <- list(list(idx = setdiff(indices, ipos), sel = which(ok)),
               list(idx = ipos, sel = which(okp)))
  for (f in fams) {
    if (!length(f$idx)) next
    sel <- f$sel
    eng <- .idx_engine(x[sel], z[sel], w[sel], gi[sel], G, f$idx, epsilon,
                       lin = (se == "linearization"))
    est[, f$idx] <- eng$est
    nn[, f$idx] <- eng$n
    NN[, f$idx] <- eng$N
    # standard errors and their design degrees of freedom --------------------
    if (se != "none")
      dfm[, f$idx] <- .design_df(p, sel, gi[sel], G)
    if (se == "linearization") {
      sem[, f$idx] <- .se_linearization(p, eng$lin, sel, gi[sel], G, w,
                                        f$idx, lonely_psu)
    } else if (se == "bootstrap") {
      sem[, f$idx] <- .se_bootstrap(p, x, z, w, gi, sel, G, f$idx, epsilon,
                                    B, seed)
    }
  }

  # long table ---------------------------------------------------------------
  gk <- sub("\n.*$", "", lev)
  yr <- as.integer(sub("^.*\n", "", lev))
  gdf <- if (length(gcols)) {
    parts <- do.call(rbind, strsplit(gk, "\r", fixed = TRUE))
    d <- as.data.frame(parts, stringsAsFactors = FALSE)
    names(d) <- gcols
    d
  } else data.frame(bloc = gk, stringsAsFactors = FALSE)
  gcols_out <- names(gdf)
  long <- do.call(rbind, lapply(seq_along(indices), function(k)
    data.frame(gdf, year = yr, index = indices[k], value = est[, k],
               se = sem[, k], n = as.integer(nn[, k]), pop = NN[, k],
               stringsAsFactors = FALSE)))
  # design degrees of freedom of each estimate (corrected mode only: legacy
  # tables keep their published layout)
  if (!legacy) long$df <- as.numeric(dfm)
  if (legacy) {
    long$index <- c(atkinson = "Atkinson", gini = "Gini", watts = "watts",
                    sen = "sen", foster0 = "foster0",
                    fgt0 = "foster1")[long$index]
  }
  rownames(long) <- NULL
  yrs <- sort(unique(yr))
  years <- years %||% if (length(yrs) > 1) yrs[c(1, length(yrs))] else yrs
  .new_index_table(long, gcols_out, years, growth, legacy, se, unit, wname,
                   epsilon, layout)
}

.new_index_table <- function(long, gcols, years, growth, legacy, se, unit,
                             welfare, epsilon, layout) {
  out <- structure(long, class = c("spc_index_table", "data.frame"),
                   long = long, group_cols = gcols, years = years,
                   growth = growth, legacy = legacy, se = se, unit = unit,
                   welfare = welfare, epsilon = epsilon, layout = "long")
  spc_layout(out, layout)
}

.wide_from_long <- function(long, gcols, years, growth, legacy) {
  idx <- unique(long$index)
  key <- do.call(paste, c(lapply(gcols, function(g) long[[g]]), sep = "\r"))
  ukey <- unique(key)
  wide <- long[match(ukey, key), gcols, drop = FALSE]
  rownames(wide) <- NULL
  getv <- function(i, y, what = "value") {
    s <- long$index == i & long$year == y
    long[[what]][s][match(ukey, key[s])]
  }
  cols <- list()
  for (i in idx) {
    for (y in years) cols[[paste0(i, "_", y)]] <- getv(i, y)
    if (length(years) == 2)
      cols[[paste0(i, "_change")]] <- .growth_or_na(getv(i, years[1]),
                                                    getv(i, years[2]),
                                                    growth)
    if (!legacy && any(!is.na(long$se[long$index == i])))
      for (y in years) cols[[paste0(i, "_se_", y)]] <- getv(i, y, "se")
  }
  if (legacy && length(years) == 2) {
    y1 <- years[1]; y2 <- years[2]
    ord <- c(paste0(c("Atkinson", "Gini"), "_", y1),
             paste0(c("Atkinson", "Gini"), "_", y2),
             "Atkinson_change", "Gini_change",
             paste0(c("watts", "sen", "foster0", "foster1"), "_", y1),
             paste0(c("watts", "sen", "foster0", "foster1"), "_", y2),
             paste0(c("watts", "sen", "foster0", "foster1"), "_change"))
    cols <- cols[ord]
  }
  for (y in years) {
    s <- long$year == y & long$index == idx[1]
    cols[[paste0("n_", y)]] <- long$n[s][match(ukey, key[s])]
  }
  cbind(wide, as.data.frame(cols, check.names = FALSE))
}

# growth rate of the wide tables: NA (never Inf or NaN) when it is undefined,
# i.e. a zero base value (simple rate) or two zero values (midpoint rate)
.growth_or_na <- function(x, y, type) {
  g <- growth_rate(x, y, type)
  g[!is.finite(g)] <- NA_real_
  g
}

#' Switch an index table between wide and long layouts
#'
#' @param x An `spc_index_table` from [spc_indices()].
#' @param layout `"wide"` (one row per group; columns `<index>_<year>`,
#'   `<index>_change`, `<index>_se_<year>`, `n_<year>`) or `"long"` (one row
#'   per group, year and index). The growth rate `<index>_change` is `NA`
#'   where it is undefined: a zero base value (simple rate, e.g. a region
#'   with no poor household in the base year) or two zero values (midpoint
#'   rate); it is never `Inf` or `NaN`. [spc_signals()] flags these cases
#'   in `growth_flag` and still evaluates the S3 rule on the change.
#' @return An `spc_index_table` in the requested layout.
#' @export
#' @examples
#' tab <- spc_indices(as_profile(waemu_synthetic), by = "country",
#'                    indices = "gini", se = "none")
#' spc_layout(tab, "long")
spc_layout <- function(x, layout = c("wide", "long")) {
  stopifnot(inherits(x, "spc_index_table"))
  layout <- match.arg(layout)
  a <- attributes(x)
  long <- a$long
  d <- if (layout == "long") long else
    .wide_from_long(long, a$group_cols, a$years, a$growth, a$legacy)
  keep <- c("long", "group_cols", "years", "growth", "legacy", "se", "unit",
            "welfare", "epsilon")
  out <- d
  for (k in keep) attr(out, k) <- a[[k]]
  attr(out, "layout") <- layout
  class(out) <- c("spc_index_table", "data.frame")
  out
}

#' @export
as.data.frame.spc_index_table <- function(x, row.names = NULL,
                                          optional = FALSE, ...,
                                          layout = NULL) {
  if (!is.null(layout)) x <- spc_layout(x, layout)
  out <- x
  attributes(out)[c("long", "group_cols", "years", "growth", "legacy", "se",
                    "unit", "welfare", "epsilon", "layout")] <- NULL
  class(out) <- "data.frame"
  out
}

#' @export
print.spc_index_table <- function(x, n = 10, digits = 4, ...) {
  a <- attributes(x)
  long <- a$long
  .catw("<spc_index_table> ",
        if (isTRUE(a$legacy)) "LEGACY (published) " else "",
        .nn(length(unique(long$index)), "index", "indices"), " x ",
        .nn(nrow(unique(long[, a$group_cols, drop = FALSE])), "group"),
        " x ", .nn(length(unique(long$year)), "year"), "\n",
        "  by: ", paste(a$group_cols, collapse = " x "), "; unit: ", a$unit,
        "; welfare: ", a$welfare, "\n",
        "  growth: ", a$growth, " (", paste(a$years, collapse = " -> "),
        "); se: ", a$se, "\n")
  df <- as.data.frame(x)
  num <- vapply(df, is.numeric, logical(1))
  df[num] <- lapply(df[num], function(v) signif(v, digits))
  print(utils::head(df, n), row.names = FALSE)
  if (nrow(df) > n) cat("  ... ", nrow(df) - n, " more rows\n", sep = "")
  invisible(x)
}

#' @export
summary.spc_index_table <- function(object, ...) {
  long <- attr(object, "long")
  s <- do.call(rbind, lapply(split(long, list(long$index, long$year),
                                   drop = TRUE), function(d)
    data.frame(index = d$index[1], year = d$year[1], groups = nrow(d),
               mean = mean(d$value, na.rm = TRUE),
               sd = stats::sd(d$value, na.rm = TRUE),
               min = min(d$value, na.rm = TRUE),
               median = stats::median(d$value, na.rm = TRUE),
               max = max(d$value, na.rm = TRUE),
               mean_se = if (all(is.na(d$se))) NA_real_ else
                 mean(d$se, na.rm = TRUE), stringsAsFactors = FALSE)))
  s <- s[order(match(s$index, unique(long$index)), s$year), ]
  rownames(s) <- NULL
  class(s) <- c("summary.spc_index_table", "data.frame")
  attr(s, "legacy") <- attr(object, "legacy")
  s
}

#' @export
print.summary.spc_index_table <- function(x, digits = 4, ...) {
  .catw("Summary of index values across groups",
        if (isTRUE(attr(x, "legacy"))) " (legacy computation)", "\n")
  d <- x
  class(d) <- "data.frame"
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], function(v) signif(v, digits))
  print(d, row.names = FALSE)
  invisible(x)
}
