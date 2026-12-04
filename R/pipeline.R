# Layer 13: the monitoring workflow. run_monitoring() chains the layers of
# the package into one small results object (an spc_bundle) that holds
# aggregates only, so that it can be saved, shared and passed to the
# Quarto reports of layer 12.

.bundle_steps <- c("indices", "signals", "register", "anova", "mplpms",
                   "link", "policy")

.corrected_indices <- c("atkinson", "gini", "watts", "sen", "fgt0", "fgt1",
                        "fgt2")

.legacy_indices <- c("Atkinson", "Gini", "watts", "sen", "foster0",
                     "foster1")

# legacy (published) index name -> corrected index name; foster0 is not a
# poverty measure (audit finding A2) and has no corrected counterpart
.legacy_to_corrected <- c(Atkinson = "atkinson", Gini = "gini",
                          watts = "watts", sen = "sen", foster1 = "fgt0",
                          foster0 = NA_character_)

#' Run the monitoring pipeline into a results bundle
#'
#' Chains the layers of the package for one bloc and two profiles: Phase I
#' indices by region and by country ([spc_indices()]), signals S1/S2/S3 and
#' their calibrated versions ([spc_signals()]), the register of flagged
#' regions ([spc_register()], Table 9), the cross-national tests
#' ([spc_anova()]), an optional Phase II (MPLPMS) extract, the region-by-
#' region link of the two phases ([spc_link()], Table 8) and the policy map
#' ([policy_map()], Table 10). The result is an `spc_bundle`: aggregates
#' only (no household record), small enough to be saved with
#' [save_bundle()] and passed to [render_report()].
#'
#' **Phase II.** A full MPLPMS fit of a bloc can take hours, so
#' `run_monitoring()` never fits one: pass a stored result in `mplpms_fit`,
#' either an [mplpms()] fit (its regional effects, dependence and table row
#' are extracted with [mplpms_regional()], [mplpms_probs()] and
#' [mplpms_table()]), an [mplpms_regional()] object, a list with an element
#' `regional` (the extract written by the WAEMU scripts, with optional
#' `table`, `probs_mean`, `probs_pl`, `smooths`, ...), or the path of an
#' rds file holding one of these. Without it, the steps `"mplpms"` and
#' `"link"` are skipped (recorded in `meta$skipped`) and the policy map
#' holds the bloc-level rules only.
#'
#' **Modes.** `legacy = FALSE` (default) uses the corrected computation:
#' survey weights, persons, the poverty line of each country and year,
#' design-based standard errors, simple growth rates and the calibrated
#' flags. `legacy = TRUE` reproduces the published Phase I tables (audit
#' findings A1 to A4; see [spc_indices()]); its register uses every legacy
#' index, as Table 9 does. [compare_legacy()] diffs two bundles.
#'
#' Steps depend on each other (`signals` needs `indices`, `register` needs
#' `signals`, `link` needs `register` and `mplpms`); the missing
#' prerequisites of a requested step are added.
#'
#' @param spec A [bloc_spec()] (default [bloc_waemu()]); its name, country
#'   names, currency and poverty lines are stored in the bundle, and its
#'   geometry is used for the maps. `NULL` describes the bloc from the
#'   profile only.
#' @param profiles An [as_profile()] object holding the two profiles (survey
#'   years) to compare, e.g. from [harmonise_profiles()] or
#'   [legacy_profile()]; a data frame is passed to [as_profile()].
#' @param steps Steps to run, any of `"indices"`, `"signals"`,
#'   `"register"`, `"anova"`, `"mplpms"`, `"link"`, `"policy"`.
#' @param legacy Reproduce the published computation.
#' @param mplpms_fit Optional stored Phase II result (see Details).
#' @param indices Phase I indices; default `atkinson`, `gini`, `watts`,
#'   `sen`, `fgt0`, `fgt1`, `fgt2` (corrected) or the six published columns
#'   (legacy).
#' @param register_indices Indices of the register and of the tests;
#'   default `indices` without `fgt2` (corrected) or all legacy indices.
#' @param top_n Units kept per chart in the register (Table 9 keeps 5).
#' @param geometry Optional `sf` region layer (`country`, `region`,
#'   `region_id`); default [bloc_geometry()] of `spec` when available.
#' @param policy Path of the YAML policy map; default the WAEMU map
#'   shipped with the package (see [policy_map()]).
#' @param centre,alpha Centre line and significance level of
#'   [spc_signals()].
#' @param verbose Print progress messages.
#' @param ... Further arguments to [spc_indices()] (e.g. `welfare`,
#'   `unit`, `se`); ignored in legacy mode.
#' @return An object of class `spc_bundle` (see [spc_bundle()]).
#' @seealso [spc_bundle()], [save_bundle()], [compare_legacy()],
#'   [render_report()]
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 4,
#'                      ea_per_region = 6, hh_per_ea = 8,
#'                      population_seed = 1, seed = 2, truth = FALSE)
#' p <- as_profile(sim, region_id = "region_id", strata = "strata")
#' b <- run_monitoring(NULL, p, geometry = attr(sim, "truth")$geometry,
#'                     steps = c("indices", "signals", "register", "anova"))
#' b
#' summary(b)
#' plot(b, "map", index = "fgt0")
run_monitoring <- function(spec = bloc_waemu(), profiles,
                           steps = c("indices", "signals", "register",
                                     "anova", "mplpms", "link", "policy"),
                           legacy = FALSE, mplpms_fit = NULL, indices = NULL,
                           register_indices = NULL, top_n = 5,
                           geometry = NULL, policy = NULL,
                           centre = "mean", alpha = 0.05, verbose = FALSE,
                           ...) {
  steps <- match.arg(steps, .bundle_steps, several.ok = TRUE)
  if (!inherits(profiles, "spc_profile")) profiles <- as_profile(profiles)
  if (!is.null(spec) && !inherits(spec, "bloc_spec"))
    stop("'spec' must be a bloc_spec or NULL.", call. = FALSE)
  # prerequisites
  if (any(c("link") %in% steps)) steps <- union(steps, c("register", "mplpms"))
  if (any(c("register") %in% steps)) steps <- union(steps, "signals")
  if (any(c("signals", "anova") %in% steps)) steps <- union(steps, "indices")
  steps <- intersect(.bundle_steps, steps)
  say <- function(...) if (verbose) message(...)
  t0 <- Sys.time()
  skipped <- character()

  indices <- indices %||% if (legacy) .legacy_indices else .corrected_indices
  register_indices <- register_indices %||%
    if (legacy) indices else setdiff(indices, "fgt2")

  ix <- sig <- reg <- tests <- ex <- lk <- pol <- NULL
  if ("indices" %in% steps) {
    say("Phase I indices")
    ix <- if (legacy) {
      list(region = spc_indices(profiles, by = "region", legacy = TRUE),
           country = spc_indices(profiles, by = "country", legacy = TRUE))
    } else {
      list(region = spc_indices(profiles, by = "region", indices = indices,
                                ...),
           country = spc_indices(profiles, by = "country", indices = indices,
                                 ...))
    }
  }
  if ("signals" %in% steps) {
    say("signals")
    sig <- lapply(ix, function(t) suppressMessages(
      spc_signals(t, centre = centre, alpha = alpha)))
  }
  if ("register" %in% steps) {
    say("register")
    reg <- list(rule = spc_register(sig$region, top_n = top_n,
                                    indices = intersect(register_indices,
                                                        unique(sig$region$index))))
    if (isTRUE(attr(sig$region, "calibrated")))
      reg$calibrated <- spc_register(
        sig$region, top_n = top_n, calibrated = TRUE,
        indices = intersect(register_indices, unique(sig$region$index)))
  }
  if ("anova" %in% steps) {
    say("cross-national tests")
    yrs <- attr(ix$region, "years")
    ai <- intersect(register_indices, unique(attr(ix$region, "long")$index))
    tests <- tryCatch({
      out <- list(
        level = suppressWarnings(spc_anova(ix$region, ai,
                                           profile = yrs[length(yrs)])),
        change = suppressWarnings(spc_anova(ix$region, ai,
                                            profile = "change")))
      lapply(out, .strip_anova)
    }, error = function(e) {
      skipped <<- c(skipped, paste0("anova: ", conditionMessage(e)))
      NULL
    })
  }
  if ("mplpms" %in% steps) {
    if (is.null(mplpms_fit)) {
      skipped <- c(skipped, "mplpms: no stored fit or extract given")
    } else {
      say("Phase II extract")
      ex <- .as_mplpms_extract(mplpms_fit)
    }
  }
  units <- .bundle_units(profiles, ix)
  if ("link" %in% steps) {
    if (is.null(ex)) {
      skipped <- c(skipped, "link: no Phase II extract")
    } else {
      say("link (Table 8)")
      lk <- tryCatch(
        spc_link(sig$region, ex$regional, register = reg$rule,
                 map = units[, c("region_id", "country", "region")]),
        error = function(e) {
          skipped <<- c(skipped, paste0("link: ", conditionMessage(e)))
          NULL
        })
    }
  }
  if ("policy" %in% steps) {
    if (!requireNamespace("yaml", quietly = TRUE)) {
      skipped <- c(skipped, "policy: package 'yaml' not installed")
    } else {
      say("policy map (Table 10)")
      pf <- policy %||% system.file("policy", "waemu_policy.yaml",
                                    package = "RegionSPC")
      pol <- list(rules = policy_map(policy = pf))
      src <- if (!is.null(lk)) lk else if (!is.null(reg))
        as.data.frame(reg$rule) else NULL
      if (!is.null(src)) pol$units <- policy_map(src, policy = pf)
      pol$file <- basename(pf)
    }
  }
  geometry <- geometry %||% .bundle_geometry(spec)

  meta <- list(
    mode = if (legacy) "legacy" else "corrected",
    steps = steps, skipped = skipped,
    settings = list(indices = indices, register_indices = register_indices,
                    top_n = top_n, centre = centre, alpha = alpha,
                    years = attr(ix$region, "years"),
                    growth = attr(ix$region, "growth"),
                    unit = attr(ix$region, "unit"),
                    welfare = attr(ix$region, "welfare"),
                    se = attr(ix$region, "se")),
    profile = .profile_summary(profiles),
    elapsed_sec = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  spc_bundle(spec = spec, indices = ix, signals = sig, register = reg,
             tests = tests, mplpms = ex, link = lk, policy = pol,
             geometry = geometry, units = units, meta = meta)
}

#' Build a results bundle from its parts
#'
#' Assembles an `spc_bundle`, the results object of [run_monitoring()]
#' read by [render_report()], from parts computed separately. Every part is
#' optional; aggregates only should be passed (the bundle is meant to be
#' shared and holds no household record).
#'
#' @param spec Optional [bloc_spec()]; only its name, countries, poverty
#'   lines, currency and notes are kept.
#' @param indices List with `region` and `country` [spc_indices()] tables.
#' @param signals List with `region` and `country` [spc_signals()] objects.
#' @param register List with `rule` (and optionally `calibrated`)
#'   [spc_register()] objects.
#' @param tests List with `level` and `change` [spc_anova()] results.
#' @param mplpms Optional Phase II extract (see [run_monitoring()]).
#' @param link Optional [spc_link()] table.
#' @param policy Optional list with `rules` ([policy_map()] with no
#'   argument) and `units` ([policy_map()] of the link table).
#' @param geometry Optional `sf` region layer.
#' @param units Optional data frame of regions (`region_id`, `country`,
#'   `region`, households by year).
#' @param meta List of metadata (`mode`, `steps`, `settings`, ...);
#'   versions and the creation date are added.
#' @return An object of class `spc_bundle`: a list with the elements above
#'   and `meta`, which holds `mode` (`"corrected"` or `"legacy"`), the
#'   steps run and skipped, the settings, a summary of the profiles
#'   (households by country and year), the package and R versions and the
#'   creation date. Methods: `print()`, `summary()`, `plot()`.
#' @seealso [run_monitoring()], [save_bundle()]
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
#'                      ea_per_region = 6, hh_per_ea = 8,
#'                      population_seed = 1, seed = 2, truth = FALSE)
#' p <- as_profile(sim, region_id = "region_id", strata = "strata")
#' tab <- spc_indices(p, indices = c("gini", "fgt0"))
#' b <- spc_bundle(indices = list(region = tab),
#'                 signals = list(region = spc_signals(tab)))
#' b
spc_bundle <- function(spec = NULL, indices = NULL, signals = NULL,
                       register = NULL, tests = NULL, mplpms = NULL,
                       link = NULL, policy = NULL, geometry = NULL,
                       units = NULL, meta = list()) {
  chk <- function(x, cls, what) {
    if (is.null(x)) return(invisible())
    if (!is.list(x) || inherits(x, cls))
      stop("'", what, "' must be a list of ", cls, " objects.", call. = FALSE)
    ok <- vapply(x, function(z) is.null(z) || inherits(z, cls), TRUE)
    if (!all(ok))
      stop("'", what, "' must be a list of ", cls, " objects.", call. = FALSE)
  }
  chk(indices, "spc_index_table", "indices")
  chk(signals, "spc_signals", "signals")
  chk(register, "spc_register", "register")
  chk(tests, "spc_anova", "tests")
  if (!is.null(link) && !inherits(link, "spc_link"))
    stop("'link' must be an spc_link object.", call. = FALSE)
  if (!is.null(mplpms)) mplpms <- .as_mplpms_extract(mplpms)
  if (!is.null(geometry) && !inherits(geometry, "sf"))
    stop("'geometry' must be an sf object.", call. = FALSE)
  if (!is.null(tests)) tests <- lapply(tests, .strip_anova)
  if (!is.null(spec) && !inherits(spec, "bloc_spec"))
    stop("'spec' must be a bloc_spec.", call. = FALSE)
  if (is.null(units) && !is.null(indices$region))
    units <- .bundle_units(NULL, indices)
  sp <- .bundle_spec(spec, units, indices)
  meta$mode <- meta$mode %||% if (isTRUE(attr(indices$region %||%
                                                indices$country, "legacy")))
    "legacy" else "corrected"
  meta$steps <- meta$steps %||% c(
    if (!is.null(indices)) "indices", if (!is.null(signals)) "signals",
    if (!is.null(register)) "register", if (!is.null(tests)) "anova",
    if (!is.null(mplpms)) "mplpms", if (!is.null(link)) "link",
    if (!is.null(policy)) "policy")
  meta$versions <- c(
    RegionSPC = as.character(utils::packageVersion("RegionSPC")),
    R = paste(R.version$major, R.version$minor, sep = "."),
    survey = as.character(utils::packageVersion("survey")),
    bundle_format = "1")
  meta$created <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  structure(list(spec = sp, indices = indices, signals = signals,
                 register = register, tests = tests, mplpms = mplpms,
                 link = link, policy = policy, geometry = geometry,
                 units = units, meta = meta),
            class = "spc_bundle")
}

#' Save and read a results bundle
#'
#' `save_bundle()` writes an [spc_bundle()] to an rds file (xz-compressed
#' by default); `read_bundle()` reads it back and checks its class.
#'
#' @param bundle An `spc_bundle`.
#' @param file Path of the rds file.
#' @param compress Compression passed to [saveRDS()].
#' @return `save_bundle()`: the path, invisibly. `read_bundle()`: the
#'   `spc_bundle`.
#' @seealso [run_monitoring()], [render_report()]
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 3,
#'                      ea_per_region = 6, hh_per_ea = 8,
#'                      population_seed = 1, seed = 2, truth = FALSE)
#' p <- as_profile(sim, region_id = "region_id", strata = "strata")
#' b <- run_monitoring(NULL, p, steps = "signals")
#' f <- save_bundle(b, tempfile(fileext = ".rds"))
#' identical(read_bundle(f)$meta$mode, "corrected")
save_bundle <- function(bundle, file, compress = "xz") {
  if (!inherits(bundle, "spc_bundle"))
    stop("'bundle' must be an spc_bundle.", call. = FALSE)
  saveRDS(bundle, file, compress = compress)
  invisible(file)
}

#' @rdname save_bundle
#' @export
read_bundle <- function(file) {
  if (!file.exists(file)) stop("File not found: ", file, call. = FALSE)
  b <- readRDS(file)
  if (!inherits(b, "spc_bundle"))
    stop("'", file, "' does not hold an spc_bundle.", call. = FALSE)
  b
}

#' @export
print.spc_bundle <- function(x, ...) {
  m <- x$meta
  yrs <- m$settings$years %||% attr(x$indices$region, "years")
  .catw("<spc_bundle> ", x$spec$name %||% "bloc", ", ", m$mode, " mode",
        if (length(yrs)) paste0(", profiles ", paste(yrs, collapse = " and ")),
        "\n")
  if (!is.null(x$units))
    .catw("  units: ", .nn(nrow(x$units), "region"), " in ",
          .nn(length(unique(x$units$country)), "country", "countries"), "\n")
  if (!is.null(m$profile$households))
    .catw("  households: ", format(sum(m$profile$households$n),
                                   big.mark = ","), "\n")
  .catw("  steps: ", paste(m$steps, collapse = ", "), "\n")
  if (length(m$skipped))
    .catw("  skipped: ", paste(m$skipped, collapse = "; "), "\n")
  if (!is.null(x$indices$region))
    .catw("  indices: ", paste(unique(attr(x$indices$region, "long")$index),
                               collapse = ", "), "\n")
  if (!is.null(x$register$rule))
    .catw("  register: ", .nn(nrow(x$register$rule), "region"), " (top ",
          m$settings$top_n %||% "?", " per chart), ",
          sum(x$register$rule$priority == 3), " with priority 3\n",
          if (!is.null(x$register$calibrated))
            paste0("  calibrated register: ",
                   .nn(nrow(x$register$calibrated), "region"), "\n"))
  if (!is.null(x$mplpms))
    .catw("  Phase II: ", x$mplpms$name %||% "extract",
          if (!is.null(x$mplpms$table$tau))
            paste0(", tau = ", signif(x$mplpms$table$tau[1], 3)), "\n")
  if (!is.null(x$link)) {
    tb <- table(x$link$reading)
    .catw("  link: ", .nn(nrow(x$link), "region"), " (",
          paste(names(tb), tb, collapse = ", "), ")\n")
  }
  if (!is.null(x$policy$units))
    .catw("  policy: ", .nn(nrow(x$policy$units), "unit-instrument pair"),
          "\n")
  .catw("  created ", m$created, " (RegionSPC ", m$versions[["RegionSPC"]],
        ")\n")
  invisible(x)
}

#' @export
summary.spc_bundle <- function(object, ...) {
  out <- list(mode = object$meta$mode, bloc = object$spec$name,
              years = object$meta$settings$years,
              households = object$meta$profile$households)
  if (!is.null(object$signals$region))
    out$signals <- summary(object$signals$region)
  if (!is.null(object$register$rule)) {
    r <- as.data.frame(object$register$rule)
    out$register <- r[, intersect(c("country", "region", "priority",
                                    "signals"), names(r))]
  }
  if (!is.null(object$tests))
    out$tests <- do.call(rbind, lapply(object$tests, function(a) a$anova))
  if (!is.null(object$mplpms$table)) out$mplpms <- object$mplpms$table
  if (!is.null(object$link))
    out$link <- as.data.frame(table(reading = object$link$reading),
                              stringsAsFactors = FALSE)
  class(out) <- "summary.spc_bundle"
  out
}

#' @export
print.summary.spc_bundle <- function(x, ...) {
  .catw("Monitoring bundle: ", x$bloc %||% "bloc", ", ", x$mode, " mode, ",
        paste(x$years, collapse = " vs "), "\n")
  if (!is.null(x$households)) {
    cat("\nHouseholds by country and year:\n")
    print(stats::xtabs(n ~ country + year, data = x$households))
  }
  if (!is.null(x$signals)) {
    cat("\nRegional signals:\n")
    print(x$signals, row.names = FALSE)
  }
  if (!is.null(x$register)) {
    cat("\nRegister (first 10 regions):\n")
    print(utils::head(x$register[, c("country", "region", "priority")], 10),
          row.names = FALSE)
  }
  if (!is.null(x$tests)) {
    cat("\nCross-national ANOVA:\n")
    print(x$tests, row.names = FALSE, digits = 4)
  }
  if (!is.null(x$mplpms)) {
    cat("\nPhase II:\n")
    print(x$mplpms[, intersect(c("model", "copula", "n", "AIC", "tau",
                                 "tau_lower", "tau_upper", "regular"),
                               names(x$mplpms))], row.names = FALSE)
  }
  if (!is.null(x$link)) {
    cat("\nLink readings:\n")
    print(x$link, row.names = FALSE)
  }
  invisible(x)
}

#' Plot a results bundle
#'
#' Draws one figure of an [spc_bundle()] on demand (figures are not stored
#' in the bundle).
#'
#' @param x An `spc_bundle`.
#' @param type `"map"` (regional choropleth with signal outlines,
#'   [plot_spc_map()]), `"national"` (national map), `"chart"` (control
#'   chart, [plot_control_chart()]), `"funnel"` ([plot_funnel()]),
#'   `"register"` ([plot_register()]) or `"mplpms"` (regional Phase II
#'   quantity, [plot_mplpms_map()]).
#' @param index Index (default the headcount ratio: `fgt0`, or `foster1`
#'   in legacy mode).
#' @param profile A year or `"change"`; default the latest year.
#' @param param Phase II quantity for `type = "mplpms"`.
#' @param ... Further arguments to the plotting function.
#' @return A `ggplot` object.
#' @export
#' @examples
#' b <- read_bundle(system.file("extdata", "waemu_bundle_corrected.rds",
#'                              package = "RegionSPC"))
#' plot(b, "map", index = "fgt0", profile = 2021)
#' plot(b, "chart", index = "watts")
#' plot(b, "mplpms", param = "tau")
plot.spc_bundle <- function(x, type = c("map", "national", "chart", "funnel",
                                        "register", "mplpms"),
                            index = NULL, profile = NULL, param = "tau",
                            ...) {
  type <- match.arg(type)
  yrs <- x$meta$settings$years %||% attr(x$indices$region, "years")
  profile <- profile %||% yrs[length(yrs)]
  index <- index %||% .headcount_name(x)
  need <- function(el, what) if (is.null(el))
    stop("The bundle has no ", what, ".", call. = FALSE)
  switch(type,
    map = {
      need(x$signals$region, "regional signals")
      plot_spc_map(x$signals$region, index, profile = profile,
                   signals = x$signals$region,
                   geometry = .need_geometry(x), ...)
    },
    national = {
      need(x$signals$country, "national signals")
      plot_spc_map(x$signals$country, index, profile = profile,
                   signals = x$signals$country,
                   geometry = bloc_geometry_national(
                     spec = .spec_stub(x), geometry = .need_geometry(x)),
                   labels = TRUE, ...)
    },
    chart = {
      need(x$signals$region, "regional signals")
      plot_control_chart(x$signals$region, index, profile)
    },
    funnel = {
      need(x$indices$region, "regional indices")
      plot_funnel(x$indices$region, index,
                  if (identical(as.character(profile), "change"))
                    yrs[length(yrs)] else profile, ...)
    },
    register = {
      need(x$register$rule, "register")
      plot_register(x$register$rule)
    },
    mplpms = {
      need(x$mplpms$regional, "Phase II extract")
      plot_mplpms_map(x$mplpms$regional, param,
                      geometry = x$geometry %||% x$mplpms$regional$geometry,
                      ...)
    })
}

#' Compare a legacy and a corrected bundle (errata)
#'
#' Diffs every Phase I index value and growth rate, every signal, every
#' register entry and every cross-national test of two [spc_bundle()]s,
#' one computed with `legacy = TRUE` (the published computation) and one
#' with the corrected defaults, plus the Phase II summary when both carry
#' an extract. This is the data of the errata report
#' (`render_report(type = "errata")`).
#'
#' Legacy indices are matched to their corrected counterparts by name:
#' `Atkinson` -> `atkinson`, `Gini` -> `gini`, `watts`, `sen`, and
#' `foster1` (the headcount ratio) -> `fgt0`. The legacy `foster0` column
#' is not a poverty measure (audit finding A2) and has no counterpart; it is
#' listed in `dropped`.
#'
#' @param bundle_legacy An `spc_bundle` from
#'   `run_monitoring(legacy = TRUE)`.
#' @param bundle_corrected An `spc_bundle` from `run_monitoring()`.
#' @return An object of class `spc_errata`: a list of data frames
#'   * `indices`: one row per level (region, country), unit, index and
#'     quantity (`year` is a profile year or `"growth"`), with `legacy`,
#'     `corrected`, `diff` (corrected minus legacy), `rel_diff_pct` and,
#'     for growth rates, `sign_change` (the direction of change reverses);
#'   * `signals`: one row per level, unit and index, with the S2 flags of
#'     each profile, S3 and the priority in each mode and `changed`;
#'   * `register`: one row per region in either register, with the
#'     priority in each mode and `status` (`"kept"`, `"dropped"`,
#'     `"added"`);
#'   * `anova`: one row per index and profile, with F and p in each mode
#'     and `changed` (the 5% conclusion differs);
#'   * `mplpms`: the Phase II table rows of the two extracts (or `NULL`);
#'   * `link`: the reading of each region in the two link tables (or
#'     `NULL`);
#'   * `summary`: counts of compared and changed items by component;
#'   * `dropped`: legacy indices without a counterpart.
#' @seealso [run_monitoring()], [render_report()]
#' @export
#' @examples
#' sim <- simulate_bloc(n_countries = 2, regions_per_country = 4,
#'                      ea_per_region = 6, hh_per_ea = 8,
#'                      population_seed = 1, seed = 2, truth = FALSE)
#' p <- as_profile(sim, region_id = "region_id", strata = "strata")
#' st <- c("indices", "signals", "register", "anova")
#' bl <- run_monitoring(NULL, p, steps = st, legacy = TRUE)
#' bc <- run_monitoring(NULL, p, steps = st)
#' er <- compare_legacy(bl, bc)
#' er
#' head(er$indices)
compare_legacy <- function(bundle_legacy, bundle_corrected) {
  if (!inherits(bundle_legacy, "spc_bundle") ||
      !inherits(bundle_corrected, "spc_bundle"))
    stop("Both arguments must be spc_bundle objects.", call. = FALSE)
  if (!identical(bundle_legacy$meta$mode, "legacy"))
    warning("'bundle_legacy' is not in legacy mode.", call. = FALSE)
  if (!identical(bundle_corrected$meta$mode, "corrected"))
    warning("'bundle_corrected' is not in corrected mode.", call. = FALSE)
  L <- bundle_legacy
  C <- bundle_corrected
  out <- list()

  # indices and growth rates ---------------------------------------------
  out$indices <- do.call(rbind, lapply(c("region", "country"), function(lev) {
    sl <- L$signals[[lev]]
    sc <- C$signals[[lev]]
    if (is.null(sl) || is.null(sc)) return(NULL)
    .errata_values(sl, sc, lev)
  }))
  # signals -------------------------------------------------------------
  out$signals <- do.call(rbind, lapply(c("region", "country"), function(lev) {
    sl <- L$signals[[lev]]
    sc <- C$signals[[lev]]
    if (is.null(sl) || is.null(sc)) return(NULL)
    .errata_flags(sl, sc, lev)
  }))
  # register --------------------------------------------------------------
  if (!is.null(L$register$rule) && !is.null(C$register$rule)) {
    rl <- as.data.frame(L$register$rule)
    rc <- as.data.frame(C$register$rule)
    k <- function(d) paste(d$country, d$region, sep = "\r")
    u <- unique(rbind(rl[, c("country", "region")],
                      rc[, c("country", "region")]))
    u$in_legacy <- k(u) %in% k(rl)
    u$in_corrected <- k(u) %in% k(rc)
    u$priority_legacy <- rl$priority[match(k(u), k(rl))]
    u$priority_corrected <- rc$priority[match(k(u), k(rc))]
    u$signals_legacy <- rl$signals[match(k(u), k(rl))]
    u$signals_corrected <- rc$signals[match(k(u), k(rc))]
    if (!is.null(C$register$calibrated)) {
      rcal <- as.data.frame(C$register$calibrated)
      u$in_calibrated <- k(u) %in% k(rcal)
    }
    u$status <- ifelse(u$in_legacy & u$in_corrected, "kept",
                       ifelse(u$in_legacy, "dropped", "added"))
    u <- u[order(match(u$status, c("kept", "dropped", "added")),
                 -pmax(u$priority_legacy, u$priority_corrected,
                       na.rm = TRUE), u$country, u$region), ]
    rownames(u) <- NULL
    out$register <- u
  }
  # cross-national tests ------------------------------------------------
  if (!is.null(L$tests) && !is.null(C$tests)) {
    out$anova <- do.call(rbind, lapply(intersect(names(L$tests),
                                                 names(C$tests)),
      function(k) {
        al <- L$tests[[k]]$anova
        ac <- C$tests[[k]]$anova
        if (is.null(al) || is.null(ac)) return(NULL)
        al$index <- unname(.legacy_to_corrected[al$index])
        al <- al[!is.na(al$index), ]
        m <- merge(al[, c("index", "profile", "F", "p")],
                   ac[, c("index", "profile", "F", "p")],
                   by = c("index", "profile"),
                   suffixes = c("_legacy", "_corrected"))
        m$significant_legacy <- m$p_legacy < 0.05
        m$significant_corrected <- m$p_corrected < 0.05
        m$changed <- m$significant_legacy != m$significant_corrected
        m
      }))
  }
  # Phase II ------------------------------------------------------------
  if (!is.null(L$mplpms$table) && !is.null(C$mplpms$table)) {
    cols <- c("model", "copula", "margins", "n", "AIC", "BIC", "logLik",
              "edf", "sigma1", "sigma2", "theta", "tau", "tau_lower",
              "tau_upper", "regular")
    tl <- L$mplpms$table
    tc <- C$mplpms$table
    cc <- intersect(cols, intersect(names(tl), names(tc)))
    out$mplpms <- rbind(cbind(mode = "legacy", tl[1, cc, drop = FALSE]),
                        cbind(mode = "corrected", tc[1, cc, drop = FALSE]))
    rownames(out$mplpms) <- NULL
  }
  if (!is.null(L$link) && !is.null(C$link)) {
    k <- function(d) paste(d$country, d$region, sep = "\r")
    ll <- as.data.frame(L$link)
    lc <- as.data.frame(C$link)
    u <- unique(rbind(ll[, c("country", "region")], lc[, c("country",
                                                          "region")]))
    u$reading_legacy <- ll$reading[match(k(u), k(ll))]
    u$reading_corrected <- lc$reading[match(k(u), k(lc))]
    rownames(u) <- NULL
    out$link <- u
  }
  out$dropped <- names(.legacy_to_corrected)[is.na(.legacy_to_corrected)]
  cnt <- function(d, ch) if (is.null(d)) c(0L, 0L) else
    c(nrow(d), sum(ch, na.rm = TRUE))
  ii <- out$indices
  s <- rbind(
    indices = cnt(ii[ii$year != "growth", ], abs(ii$rel_diff_pct[
      ii$year != "growth"]) > 0.01),
    growth_rates = cnt(ii[ii$year == "growth", ],
                       ii$sign_change[ii$year == "growth"]),
    signals = cnt(out$signals, out$signals$changed),
    register = cnt(out$register, out$register$status != "kept"),
    anova = cnt(out$anova, out$anova$changed))
  out$summary <- data.frame(component = rownames(s), compared = s[, 1],
                            changed = s[, 2], row.names = NULL)
  out$summary$criterion <- c("relative difference above 0.01%",
                             "direction of change reversed",
                             "any S2/S3 flag or the priority differs",
                             "entered or left the register",
                             "5% conclusion differs")
  structure(out, class = "spc_errata",
            created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            bloc = C$spec$name %||% L$spec$name)
}

#' @export
print.spc_errata <- function(x, ...) {
  .catw("<spc_errata> legacy vs corrected, ", attr(x, "bloc") %||% "bloc",
        "\n")
  print(x$summary, row.names = FALSE)
  if (!is.null(x$register)) {
    tb <- table(factor(x$register$status, c("kept", "dropped", "added")))
    .catw("Register: ", paste(names(tb), tb, collapse = ", "), "\n")
  }
  if (length(x$dropped))
    .catw("Legacy indices without a counterpart: ",
          paste(x$dropped, collapse = ", "), "\n")
  invisible(x)
}

# ---------------------------------------------------------------------------
# helpers

.headcount_name <- function(x) {
  if (identical(x$meta$mode, "legacy")) "foster1" else "fgt0"
}

.strip_anova <- function(a) {
  if (is.null(a)) return(NULL)
  a$fits <- NULL
  a
}

# Phase II extract from a fit, a regional object, a list or a path
.as_mplpms_extract <- function(x) {
  if (is.character(x) && length(x) == 1) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    x <- readRDS(x)
  }
  if (inherits(x, "mplpms")) {
    ex <- list(name = "mplpms", settings = x$settings)
    ex$table <- tryCatch(mplpms_table(list(x), n.sim = 100),
                         error = function(e) NULL)
    ex$regional <- mplpms_regional(x)
    ex$probs_mean <- tryCatch(mplpms_probs(x, "bloc_mean"),
                              error = function(e) NULL)
    ex$probs_mean$households <- NULL
    x <- ex
  } else if (inherits(x, "mplpms_regional")) {
    x <- list(name = "regional", regional = x)
  }
  if (!is.list(x) || !inherits(x$regional, "mplpms_regional"))
    stop("'mplpms_fit' must be an mplpms fit, an mplpms_regional object, ",
         "a list with an element 'regional', or the path of an rds file ",
         "holding one of these.", call. = FALSE)
  keep <- c("name", "table", "settings", "formula", "regional",
            "regional_year", "probs_mean", "probs_mean_year", "probs_pl",
            "smooths", "summary_P")
  x <- x[intersect(keep, names(x))]
  # the starting values of a multistart fit are not needed in reports
  if (!is.null(x$settings$starts)) x$settings$starts <- NULL
  x
}

.bundle_units <- function(profile, ix) {
  u <- NULL
  if (!is.null(profile)) {
    d <- as.data.frame(profile)
    cols <- intersect(c("region_id", "country", "region"), names(d))
    u <- unique(d[, cols, drop = FALSE])
    if (!"region_id" %in% names(u))
      u$region_id <- seq_len(nrow(u))
    u$region_id <- as.character(u$region_id)
    u <- u[!duplicated(paste(u$country, u$region, sep = "\r")), ]
  }
  if (!is.null(ix$region)) {
    lg <- attr(ix$region, "long")
    if (is.null(u)) {
      u <- unique(lg[, c("country", "region")])
      u$region_id <- as.character(seq_len(nrow(u)))
    }
    # households and estimated population by year (aggregates)
    n1 <- unique(lg[, intersect(c("country", "region", "year", "n", "pop"),
                                names(lg))])
    n1 <- n1[!duplicated(paste(n1$country, n1$region, n1$year)), ]
    for (y in unique(n1$year)) {
      s <- n1[n1$year == y, ]
      k <- match(paste(u$country, u$region), paste(s$country, s$region))
      u[[paste0("n_", y)]] <- s$n[k]
      if ("pop" %in% names(s)) u[[paste0("pop_", y)]] <- s$pop[k]
    }
  }
  if (is.null(u)) return(NULL)
  # natural order: "Region 9" before "Region 10"
  first <- c("region_id", "country", "region")
  u <- u[.natural_order(u$country, u$region),
         c(first, setdiff(names(u), first))]
  rownames(u) <- NULL
  u
}

.profile_summary <- function(profile) {
  d <- as.data.frame(profile)
  hh <- stats::aggregate(list(n = rep(1L, nrow(d))),
                         by = list(country = d$country, year = d$year),
                         FUN = sum)
  if (!is.null(d$weight))
    hh$households_weighted <- stats::aggregate(
      d$weight, by = list(d$country, d$year), FUN = sum)$x
  pl <- if ("poverty_line" %in% names(d))
    unique(d[, c("country", "year", "poverty_line")]) else NULL
  if (!is.null(pl)) pl <- pl[!duplicated(paste(pl$country, pl$year)), ]
  list(households = hh, poverty_lines = pl)
}

.bundle_spec <- function(spec, units, indices) {
  if (!is.null(spec)) {
    return(list(name = spec$name, countries = spec$countries,
                poverty_lines = spec$poverty_lines,
                currency = spec$currency, legacy = spec$legacy,
                notes = spec$notes))
  }
  cc <- if (!is.null(units)) sort(unique(units$country)) else
    sort(unique(attr(indices$country %||% indices$region, "long")$country))
  list(name = "bloc",
       countries = data.frame(country = cc, name = cc,
                              stringsAsFactors = FALSE),
       poverty_lines = NULL, currency = NA_character_)
}

.bundle_geometry <- function(spec) {
  if (is.null(spec)) return(NULL)
  g <- tryCatch(suppressWarnings(suppressMessages(bloc_geometry(spec))),
                error = function(e) NULL)
  if (is.null(g)) return(NULL)
  g[, intersect(c("region_id", "country", "region"), names(g))]
}

.need_geometry <- function(x) {
  if (is.null(x$geometry))
    stop("The bundle has no geometry; give 'geometry' to run_monitoring().",
         call. = FALSE)
  x$geometry
}

# a minimal bloc_spec-like list for bloc_geometry_national()
.spec_stub <- function(x) {
  list(name = paste0(x$spec$name %||% "bloc", " (bundle)"),
       countries = x$spec$countries)
}

# corrected-name long table of values and growth rates from signals
.signal_values <- function(sig, legacy) {
  d <- as.data.frame(sig)
  yrs <- as.character(attr(sig, "years"))
  idx <- if (legacy) unname(.legacy_to_corrected[d$index]) else d$index
  keepc <- intersect(c("country", "region"), names(d))
  out <- list()
  for (y in yrs) {
    r <- d[, keepc, drop = FALSE]
    r$index <- idx
    r$year <- y
    r$value <- d[[paste0("value_", y)]]
    out[[y]] <- r
  }
  r <- d[, keepc, drop = FALSE]
  r$index <- idx
  r$year <- "growth"
  r$value <- d$growth
  out$growth <- r
  out <- do.call(rbind, out)
  out[!is.na(out$index), ]
}

.errata_values <- function(sl, sc, level) {
  vl <- .signal_values(sl, TRUE)
  vc <- .signal_values(sc, FALSE)
  keys <- intersect(c("country", "region"), names(vc))
  m <- merge(vl, vc, by = c(keys, "index", "year"),
             suffixes = c("_legacy", "_corrected"))
  names(m)[names(m) == "value_legacy"] <- "legacy"
  names(m)[names(m) == "value_corrected"] <- "corrected"
  m$diff <- m$corrected - m$legacy
  m$rel_diff_pct <- ifelse(is.finite(m$legacy) & m$legacy != 0,
                           100 * m$diff / abs(m$legacy), NA_real_)
  m$sign_change <- ifelse(m$year == "growth",
                          sign(m$legacy) * sign(m$corrected) < 0, NA)
  m$legacy_index <- names(.legacy_to_corrected)[
    match(m$index, .legacy_to_corrected)]
  if (!"region" %in% names(m)) m$region <- NA_character_
  m$level <- level
  m <- m[, c("level", "country", "region", "index", "legacy_index", "year",
             "legacy", "corrected", "diff", "rel_diff_pct", "sign_change")]
  m[.natural_order(m$index, m$year, m$country, m$region), ]
}

.errata_flags <- function(sl, sc, level) {
  f <- function(sig, legacy) {
    d <- as.data.frame(sig)
    yrs <- as.character(attr(sig, "years"))
    keepc <- intersect(c("country", "region"), names(d))
    r <- d[, keepc, drop = FALSE]
    r$index <- if (legacy) unname(.legacy_to_corrected[d$index]) else d$index
    for (y in yrs) r[[paste0("S2_", y)]] <- d[[paste0("S2_", y)]] %in% TRUE
    r$S3 <- d$S3 %in% TRUE
    r$priority <- d$priority
    r[!is.na(r$index), ]
  }
  fl <- f(sl, TRUE)
  fc <- f(sc, FALSE)
  keys <- intersect(c("country", "region"), names(fc))
  m <- merge(fl, fc, by = c(keys, "index"),
             suffixes = c("_legacy", "_corrected"))
  fcols <- setdiff(names(fl), c(keys, "index"))
  neq <- function(a, b) !((is.na(a) & is.na(b)) |
                            (!is.na(a) & !is.na(b) & a == b))
  ch <- Reduce(`|`, lapply(fcols, function(k)
    neq(m[[paste0(k, "_legacy")]], m[[paste0(k, "_corrected")]])))
  m$changed <- ch
  if (!"region" %in% names(m)) m$region <- NA_character_
  m$level <- level
  m <- m[, c("level", "country", "region", "index",
             setdiff(names(m), c("level", "country", "region", "index")))]
  m[.natural_order(m$index, m$country, m$region), ]
}
