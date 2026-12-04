# Helpers for the Phase I signal, register, test and plot tests (phase P3).

# A hand-built index table: `vals` and `ses` are lists of numeric vectors by
# year (one value per unit), for one index.
mk_tab <- function(index = "fgt0", vals, ses = NULL, pop = NULL,
                   units = NULL, years = c(2018L, 2021L), growth = "simple",
                   legacy = FALSE, by = c("country", "region")) {
  R <- if (is.list(vals[[1]])) length(vals[[1]][[1]]) else length(vals[[1]])
  units <- units %||% data.frame(
    country = rep(c("AAA", "BBB"), times = c(ceiling(R / 2), floor(R / 2))),
    region = paste0("r", seq_len(R)), stringsAsFactors = FALSE)
  units <- units[, by, drop = FALSE]
  long <- do.call(rbind, lapply(seq_along(index), function(k) {
    do.call(rbind, lapply(seq_along(years), function(j) {
      data.frame(units, year = years[j], index = index[k],
                 value = if (length(index) > 1) vals[[k]][[j]] else vals[[j]],
                 se = if (is.null(ses)) NA_real_ else if (length(index) > 1)
                   ses[[k]][[j]] else ses[[j]],
                 n = 100L, pop = if (is.null(pop)) 1000 else pop,
                 stringsAsFactors = FALSE)
    }))
  }))
  RegionSPC:::.new_index_table(long, by, years, growth, legacy,
                               if (is.null(ses)) "none" else "linearization",
                               "person", "total/hhsize", 0.5, "long")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

p3_profile <- local({
  cache <- NULL
  function() {
    if (is.null(cache))
      cache <<- suppressWarnings(harmonise_profiles(
        read_ehcvm_welfare_df(waemu_synthetic)))
    cache
  }
})

geoms <- function(p) unname(vapply(p$layers, function(l) class(l$geom)[1], ""))

# priority 3 <=> S2 and S3 on a poverty index; 2 <=> on an inequality index
# only: the rule text must state the basis of the priority
check_rule_priority <- function(r) {
  pov <- grepl("[S2 and S3 (poverty)]", r$rule, fixed = TRUE)
  ineq <- grepl("[S2 and S3 (inequality)]", r$rule, fixed = TRUE)
  expect_equal(r$priority == 3L, pov)
  expect_equal(r$priority == 2L, ineq & !pov)
}
