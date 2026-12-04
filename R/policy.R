# Layer 10: from monitoring signals to policy instruments and their
# monitoring indicators (Table 10 of the companion article).

.policy_triggers <- c("bloc", "flagged", "priority3", "persistent_poverty",
                      "rising_poverty", "top_growth", "structural",
                      "high_dispersion", "high_dependence", "low_dependence")

#' Read a policy map
#'
#' Reads and checks an editable YAML policy map (see [policy_map()]).
#'
#' @param policy Path of a YAML file; default the WAEMU map shipped in
#'   `inst/policy/waemu_policy.yaml` (Table 10 of the companion article).
#' @return A data frame with one row per rule: `id`, `finding`, `trigger`,
#'   `target`, `instrument`, `lead_actor`, `indicator`, `sdg` (comma-
#'   separated goals), `indices`, `top`; attributes `bloc` and `source`.
#' @export
#' @examples
#' if (requireNamespace("yaml", quietly = TRUE)) {
#'   pm <- read_policy_map()
#'   pm[, c("id", "trigger", "sdg")]
#' }
read_policy_map <- function(policy = system.file("policy",
                                                 "waemu_policy.yaml",
                                                 package = "RegionSPC")) {
  .need("yaml", "to read the policy map")
  if (!nzchar(policy) || !file.exists(policy))
    stop("Policy file not found: ", policy, call. = FALSE)
  # eval.expr = FALSE: a `!expr` tag is never evaluated, whatever the
  # option yaml.eval.expr says (the policy file is data, not code)
  y <- yaml::read_yaml(policy, eval.expr = FALSE)
  if (is.null(y$rules) || !length(y$rules))
    stop("The policy file has no 'rules'.", call. = FALSE)
  need <- c("id", "finding", "trigger", "target", "instrument",
            "lead_actor", "indicator", "sdg")
  rows <- lapply(y$rules, function(r) {
    miss <- setdiff(need, names(r))
    if (length(miss))
      stop("Rule '", r$id %||% "?", "' lacks: ", paste(miss, collapse = ", "),
           call. = FALSE)
    if (!is.character(r$trigger) || length(r$trigger) != 1 ||
        !r$trigger %in% .policy_triggers)
      stop("Rule '", r$id, "': unknown trigger '",
           paste(format(r$trigger), collapse = " "), "'. Use one ",
           "of ", paste(.policy_triggers, collapse = ", "), ".",
           call. = FALSE)
    data.frame(id = r$id, finding = r$finding, trigger = r$trigger,
               target = r$target, instrument = r$instrument,
               lead_actor = r$lead_actor, indicator = r$indicator,
               sdg = paste(unlist(r$sdg), collapse = ", "),
               indices = paste(unlist(r$indices %||% character()),
                               collapse = ", "),
               top = as.numeric(r$top %||% NA), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (anyDuplicated(out$id)) stop("Rule ids must be unique.", call. = FALSE)
  attr(out, "bloc") <- y$bloc
  attr(out, "source") <- y$source
  out
}

.trigger_hits <- function(rule, x) {
  n <- nrow(x)
  col <- function(v, default = NA) if (v %in% names(x)) x[[v]] else
    rep(default, n)
  switch(rule$trigger,
    flagged = rep(TRUE, n),
    priority3 = col("priority") %in% 3,
    persistent_poverty = col("persistent_poverty") %in% TRUE,
    rising_poverty = col("rising_poverty") %in% TRUE,
    top_growth = {
      ix <- trimws(strsplit(rule$indices, ",")[[1]])
      top <- if (is.na(rule$top)) 1 else rule$top
      h <- rep(FALSE, n)
      for (i in ix) h <- h | col(paste0("growth_rank_", i)) %in% seq_len(top)
      h
    },
    structural = col("reading") %in% "structural",
    high_dispersion = col("sigma_quartile") %in% 4,
    high_dependence = col("tau_quartile") %in% 4,
    low_dependence = col("tau_quartile") %in% 1,
    rep(FALSE, n))
}

#' Map monitoring signals to policy instruments (Table 10)
#'
#' Turns the regions flagged by the monitoring scheme into a table of
#' policy instruments, lead actors and monitoring indicators, tagged with
#' the UN Sustainable Development Goals, following the signal -> instrument
#' -> indicator logic of Table 10 of the companion article. The rules live
#' in an editable YAML file (the WAEMU map is shipped in
#' `inst/policy/waemu_policy.yaml`; see [read_policy_map()]); each rule
#' has a trigger evaluated on the columns of an [spc_link()] table:
#' * `bloc`: a bloc-level finding (e.g. the education premia), listed once
#'   for the bloc;
#' * `flagged`: every flagged region;
#' * `priority3`, `persistent_poverty`, `rising_poverty`: Phase I signals
#'   (priority 3; S2 on a poverty index in both profiles; S3 on a poverty
#'   index);
#' * `top_growth`: the growth of one of the rule's `indices` ranks among
#'   the `top` largest of all regions (`growth_rank_<index>` of [spc_link()]:
#'   the growth rate by default);
#' * `structural`: an adverse regional effect that persists after
#'   conditioning in Phase II, a significantly lower mean or higher
#'   dispersion (`reading == "structural"`; see [spc_link()]);
#' * `high_dispersion`: the regional scale effect is in the top quartile;
#' * `high_dependence`, `low_dependence`: the regional tau is in the top or
#'   bottom quartile.
#' Row 7 of the published Table 10 (dependence) is split into the two
#' dependence rules, one instrument for each end of the range.
#'
#' Triggers are matched against this fixed list, never evaluated as code,
#' and the YAML file is read with `eval.expr = FALSE`, so an `!expr` tag in
#' an edited or shared policy file cannot run R code.
#'
#' @param x Optional [spc_link()] table (or a data frame with its columns,
#'   e.g. an [spc_register()] for `priority3` and `flagged`). `NULL`
#'   returns the policy table itself.
#' @param policy Path of the YAML policy map.
#' @return An object of class `spc_policy_map`: a data frame with one row
#'   per region and matching rule (`unit` is `"<bloc> (bloc)"` for bloc
#'   rules), with `country`, `region`, `rule`, `finding`, `instrument`,
#'   `lead_actor`, `indicator`, `sdg`, `target`. With `x = NULL`, the rules
#'   (Table 10).
#' @seealso [spc_link()], [read_policy_map()]
#' @export
#' @examples
#' if (requireNamespace("yaml", quietly = TRUE)) {
#'   policy_map()[, c("id", "trigger", "sdg")]       # Table 10
#'   lk <- data.frame(country = c("MLI", "TGO"), region = c("Kidal", "Savanes"),
#'                    priority = c(3, 3), growth_rank_watts = c(1, 9),
#'                    persistent_poverty = c(FALSE, TRUE),
#'                    reading = c("structural", "compositional"),
#'                    tau_quartile = c(1, 4), sigma_quartile = c(2, 4))
#'   pm <- policy_map(lk)
#'   pm[, c("unit", "rule", "sdg")]
#' }
policy_map <- function(x = NULL,
                       policy = system.file("policy", "waemu_policy.yaml",
                                            package = "RegionSPC")) {
  rules <- read_policy_map(policy)
  if (is.null(x)) {
    class(rules) <- c("spc_policy_map", "data.frame")
    return(rules)
  }
  d <- as.data.frame(x, stringsAsFactors = FALSE)
  class(d) <- "data.frame"
  if (!all(c("country", "region") %in% names(d)))
    stop("'x' needs 'country' and 'region' columns (see spc_link()).",
         call. = FALSE)
  bloc <- attr(rules, "bloc") %||% "bloc"
  keep <- c("id", "finding", "instrument", "lead_actor", "indicator", "sdg",
            "target")
  out <- list()
  for (k in seq_len(nrow(rules))) {
    r <- rules[k, ]
    if (r$trigger == "bloc") {
      out[[length(out) + 1]] <- data.frame(
        unit = paste0(bloc, " (bloc)"), country = NA_character_,
        region = NA_character_, r[, keep], stringsAsFactors = FALSE)
      next
    }
    h <- .trigger_hits(r, d)
    if (!any(h)) next
    out[[length(out) + 1]] <- data.frame(
      unit = paste0(d$region[h], " (", d$country[h], ")"),
      country = d$country[h], region = d$region[h],
      r[rep(1, sum(h)), keep], stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, out)
  names(out)[names(out) == "id"] <- "rule"
  rownames(out) <- NULL
  structure(out, class = c("spc_policy_map", "data.frame"),
            source = attr(rules, "source"))
}

#' @export
print.spc_policy_map <- function(x, ...) {
  d <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  if ("unit" %in% names(d)) {
    .catw("<spc_policy_map> ", .nn(nrow(d), "unit-instrument pair"),
          " for ", .nn(length(unique(d$unit)), "unit"), "\n")
    print(utils::head(d[, c("unit", "rule", "sdg")], 20), row.names = FALSE)
  } else {
    .catw("<spc_policy_map> ", .nn(nrow(d), "rule"), "\n")
    print(d[, c("id", "trigger", "sdg")], row.names = FALSE)
  }
  invisible(x)
}
