# Shared set-up of the RegionSPC report templates (sourced by every .qmd).
# A development copy is loaded from REGIONSPC_SRC when render_report() sets
# it; otherwise the installed package is used.
local({
  src <- Sys.getenv("REGIONSPC_SRC")
  if (nzchar(src)) {
    if (requireNamespace("pkgload", quietly = TRUE)) {
      suppressMessages(pkgload::load_all(src, quiet = TRUE, helpers = FALSE,
                                         attach_testthat = FALSE))
    } else {
      suppressMessages(devtools::load_all(src, quiet = TRUE))
    }
  } else {
    suppressPackageStartupMessages(library(RegionSPC))
  }
})

knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,
                      fig.align = "center", dpi = 150, fig.width = 8,
                      fig.height = 5.5)

rpt <- getNamespace("RegionSPC")
ctx <- rpt$.rpt_context(params$bundle, params$lang, legacy = params$legacy,
                        country = params$country, region = params$region)
B <- ctx$B
s <- function(key, ...) rpt$.s(ctx, key, ...)
bullets <- function(x) rpt$.bullets(x)
has <- function(what) rpt$.rpt_has(ctx, what)

# table output inside a chunk with results = "asis"
out <- function(d) {
  if (is.null(d) || !nrow(d)) {
    cat(s("none_available"), "\n\n")
  } else {
    cat(rpt$.kable(d), sep = "\n")
    cat("\n\n")
  }
  invisible()
}
# paragraph inside a chunk with results = "asis"
para <- function(...) cat("\n\n", ..., "\n\n", sep = "")
heading <- function(level, text) cat("\n\n", strrep("#", level), " ", text,
                                     "\n\n", sep = "")
fig <- function(p) {
  if (!is.null(p)) {
    print(p)
    if (isTRUE(knitr::opts_current$get("results") == "asis")) cat("\n\n")
  }
  invisible()
}
`%||%` <- function(a, b) if (is.null(a)) b else a
