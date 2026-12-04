# Locations of the (user-supplied) WAEMU data used by the full replication
# tests. They are skipped when the files are absent (e.g. on CRAN).
derived_dir <- function() {
  Sys.getenv("REGIONSPC_DATA",
             "05_Data-and-results/derived")
}
raw_dir <- function() {
  Sys.getenv("REGIONSPC_RAW",
             "Data and Scripts")
}
derived_file <- function(f) file.path(derived_dir(), f)
raw_file <- function(f) file.path(raw_dir(), f)
have_derived <- function() file.exists(derived_file("waemu_households_legacy.rds"))

legacy_households <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- readRDS(derived_file("waemu_households_legacy.rds"))
    cache
  }
})

legacy_index_cols <- function(nm) {
  grep("^(Atkinson|Gini|watts|sen|foster0|foster1)_(2018|2021|change)$", nm,
       value = TRUE)
}
