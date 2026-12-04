#' Register of flagged regions (Table 9)
#'
#' Builds the monitoring register of Phase I: for each chart (an index and
#' an S2 profile, or an index and its S3 growth), the units with the most
#' extreme flagged values, aggregated into one row per unit with the signals
#' triggered, a rule text and a priority. This is the register of Table 9 of
#' the companion article, generated from the rules instead of by judgement.
#'
#' Entries are ranked within each chart: S2 entries by the index value, S3
#' entries by the growth rate (a rise from a zero base, whose growth rate is
#' undefined, ranks first). The priority of a unit is the largest priority of
#' its indices (among `indices`) in `signals` (3: S2 in the latest profile and
#' S3 on the same poverty index; 2: the same on an inequality index; 1: a
#' single signal), computed from the calibrated flags when
#' `calibrated = TRUE`. It describes the unit, not only the charts in which
#' it ranks in the top `top_n`, so the `rule` text names every index on which
#' the unit records S2 (latest profile) and S3, the basis of priorities 2 and
#' 3, even when that index did not make the cut of its charts; `signals`
#' lists the chart entries only.
#'
#' @param signals An [spc_signals()] object.
#' @param top_n Number of units kept per chart; `NULL` keeps every flagged
#'   unit.
#' @param rules Rules generating entries: any of `"S2"` and `"S3"`.
#' @param profiles Profiles (years) whose S2 flags generate entries; default
#'   both profiles of `signals`.
#' @param indices Indices used; default all indices of `signals`.
#' @param calibrated Use the probabilistic flags (`S2cal`, `S3cal`) instead
#'   of the article's rules.
#' @return An object of class `spc_register`: a data frame with one row per
#'   flagged unit and columns of the unit (e.g. `country`, `region`),
#'   `signals` (compact list such as `"S2 2018: Watts, Sen; S3: Gini"`),
#'   `rule` (text with the rule in brackets, as in Table 9), `priority`,
#'   `n_entries` and `best_rank` (best rank of the unit within a chart). The
#'   attribute `entries` holds the long table of chart entries.
#' @seealso [spc_signals()], [plot_register()]
#' @export
#' @examples
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' sig <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0")))
#' reg <- spc_register(sig, top_n = 3)
#' reg
#' head(attr(reg, "entries"))
spc_register <- function(signals, top_n = 5, rules = c("S2", "S3"),
                         profiles = NULL, indices = NULL,
                         calibrated = FALSE) {
  if (!inherits(signals, "spc_signals"))
    stop("'signals' must be an spc_signals object.", call. = FALSE)
  rules <- match.arg(rules, c("S2", "S3"), several.ok = TRUE)
  a <- attributes(signals)
  if (calibrated && !isTRUE(a$calibrated))
    stop("'signals' has no calibrated flags.", call. = FALSE)
  years <- a$years
  profiles <- profiles %||% years
  if (!all(as.character(profiles) %in% as.character(years)))
    stop("'profiles' must be among ", paste(years, collapse = ", "), ".",
         call. = FALSE)
  gcols <- a$group_cols
  d <- as.data.frame(signals)
  indices <- indices %||% unique(d$index)
  d <- d[d$index %in% indices, , drop = FALSE]
  d$.key <- .unit_key(d, gcols)
  s2n <- if (calibrated) "S2cal_" else "S2_"
  s3n <- if (calibrated) "S3cal" else "S3"

  ent <- list()
  for (i in indices) {
    di <- d[d$index == i, , drop = FALSE]
    if ("S2" %in% rules) for (y in profiles) {
      f <- di[[paste0(s2n, y)]] %in% TRUE
      e <- di[f, , drop = FALSE]
      e <- e[order(-e[[paste0("value_", y)]]), , drop = FALSE]
      if (!is.null(top_n)) e <- utils::head(e, top_n)
      if (nrow(e)) ent[[length(ent) + 1]] <- data.frame(
        e[, gcols, drop = FALSE], .key = e$.key, index = i,
        type = e$type, rule = "S2", profile = as.character(y),
        value = e[[paste0("value_", y)]], rank = seq_len(nrow(e)),
        stringsAsFactors = FALSE)
    }
    if ("S3" %in% rules && s3n %in% names(di)) {
      f <- di[[s3n]] %in% TRUE
      e <- di[f, , drop = FALSE]
      gr <- ifelse(is.na(e$growth) & e$change > 0, Inf, e$growth)
      e <- e[order(-gr), , drop = FALSE]
      if (!is.null(top_n)) e <- utils::head(e, top_n)
      if (nrow(e)) ent[[length(ent) + 1]] <- data.frame(
        e[, gcols, drop = FALSE], .key = e$.key, index = i,
        type = e$type, rule = "S3", profile = "change", value = e$growth,
        rank = seq_len(nrow(e)), stringsAsFactors = FALSE)
    }
  }
  entries <- if (length(ent)) do.call(rbind, ent) else {
    z <- d[0, gcols, drop = FALSE]
    cbind(z, data.frame(.key = character(), index = character(),
                        type = character(), rule = character(),
                        profile = character(), value = numeric(),
                        rank = integer(), stringsAsFactors = FALSE))
  }
  pcol <- if (calibrated) "priority_cal" else "priority"
  ylast <- as.character(years[length(years)])
  keys <- unique(entries$.key)
  reg <- do.call(rbind, lapply(keys, function(k) {
    e <- entries[entries$.key == k, , drop = FALSE]
    dk <- d[d$.key == k, , drop = FALSE]
    # S2 (latest profile) and S3 on the same index: the basis of priorities
    # 2 and 3, taken from all the unit's flags (not only its top-n entries)
    s2l <- dk[[paste0(s2n, ylast)]] %in% TRUE
    s3 <- if (s3n %in% names(dk)) dk[[s3n]] %in% TRUE else
      rep(FALSE, nrow(dk))
    both <- unique(dk$index[s2l & s3])
    data.frame(e[1, gcols, drop = FALSE],
               signals = .register_signals(e),
               rule = .register_text(e, both,
                                     stats::setNames(dk$type, dk$index)),
               priority = max(c(0L, dk[[pcol]]), na.rm = TRUE),
               n_entries = nrow(e), best_rank = min(e$rank),
               stringsAsFactors = FALSE)
  }))
  if (is.null(reg)) {
    reg <- cbind(d[0, gcols, drop = FALSE],
                 data.frame(signals = character(), rule = character(),
                            priority = integer(), n_entries = integer(),
                            best_rank = integer()))
  }
  reg <- reg[order(-reg$priority, -reg$n_entries, reg$best_rank), ,
             drop = FALSE]
  rownames(reg) <- NULL
  entries$.key <- NULL
  structure(reg, class = c("spc_register", "data.frame"), entries = entries,
            years = years, group_cols = gcols, top_n = top_n,
            calibrated = calibrated, legacy = isTRUE(a$legacy),
            level = a$level)
}

.register_signals <- function(e) {
  grp <- paste(e$rule, ifelse(e$rule == "S2", e$profile, ""))
  grp <- trimws(grp)
  u <- unique(grp)
  paste(vapply(u, function(g)
    paste0(g, ": ", paste(.index_label(unique(e$index[grp == g])),
                          collapse = ", ")), ""), collapse = "; ")
}

# `both`: indices with S2 (latest profile) and S3; `types`: index types
# named by index
.register_text <- function(e, both, types) {
  parts <- character()
  lab <- function(ix) paste(.index_label(unique(ix)), collapse = ", ")
  for (ty in c("poverty", "inequality")) {
    noun <- if (ty == "poverty") "poverty" else "consumption inequality"
    b <- both[types[both] %in% ty]
    if (length(b))
      parts <- c(parts, paste0("High and rising ", noun, " (", lab(b),
                               ") [S2 and S3 (", ty, ")]"))
    s2 <- e[e$type == ty & e$rule == "S2" & !(e$index %in% b), , drop = FALSE]
    for (y in unique(s2$profile))
      parts <- c(parts, paste0(if (ty == "poverty") "Poverty" else
        "Inequality", " above the centre line in ", y, " (",
        lab(s2$index[s2$profile == y]), ") [S2 (", ty, ")]"))
    s3 <- e[e$type == ty & e$rule == "S3" & !(e$index %in% b), , drop = FALSE]
    if (nrow(s3))
      parts <- c(parts, paste0("Rising ", noun, " (", lab(s3$index),
                               ") [S3 (", ty, ")]"))
  }
  paste(parts, collapse = "; ")
}

#' @export
print.spc_register <- function(x, n = 20, ...) {
  a <- attributes(x)
  .catw("<spc_register> ", if (a$legacy) "LEGACY " else "",
        .nn(nrow(x), a$level, .plural(a$level)), " flagged",
        if (!is.null(a$top_n)) paste0(" (top ", a$top_n, " per chart)"),
        if (a$calibrated) "; calibrated flags" else "", "\n")
  d <- utils::head(as.data.frame(x), n)
  if (nrow(d)) {
    # one line per unit, its signals on the next line(s), wrapped at 70
    # characters (a signals column would push the table past the width)
    tb <- utils::capture.output(print(d[, c(a$group_cols, "priority"),
                                        drop = FALSE],
                                      row.names = FALSE, right = FALSE))
    tb <- sub(" +$", "", tb)
    if (length(tb) == nrow(d) + 1L) {
      cat(tb[1], "\n", sep = "")
      for (i in seq_len(nrow(d))) {
        cat(tb[i + 1L], "\n", sep = "")
        .catw("    signals: ", d$signals[i], "\n")
      }
    } else {
      print(d[, c(a$group_cols, "priority", "signals")], row.names = FALSE,
            right = FALSE)
    }
  }
  if (nrow(as.data.frame(x)) > n)
    cat("  ... ", nrow(as.data.frame(x)) - n, " more rows\n", sep = "")
  invisible(x)
}

#' @export
as.data.frame.spc_register <- function(x, ...) {
  attributes(x)[c("entries", "years", "group_cols", "top_n", "calibrated",
                  "legacy", "level")] <- NULL
  class(x) <- "data.frame"
  x
}
