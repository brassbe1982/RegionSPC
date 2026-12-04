# Builds the bundled data sets of RegionSPC from the geometry-free derived
# files of the legacy WAEMU analysis. Run from the package root with
#   REGIONSPC_DATA=<derived folder> Rscript data-raw/make_data.R
# No household microdata are bundled: waemu_crosswalk and waemu_poverty_lines
# are region- or country-level tables, and waemu_synthetic
# is simulated.

dd <- Sys.getenv("REGIONSPC_DATA",
  "05_Data-and-results/derived")
hh <- readRDS(file.path(dd, "waemu_households_legacy.rds"))
idx <- read.csv(file.path(dd, "region_index_map.csv"), encoding = "UTF-8",
                stringsAsFactors = FALSE)

# ---- crosswalk: survey region code -> monitoring region ------------------
cw <- unique(hh[, c("GID_0", "region", "NAME_2", "NAME_1", "region_2")])
names(cw) <- c("country", "code", "region", "admin1", "region_id")
cw$region_id <- as.integer(cw$region_id)
cw <- cw[order(cw$region_id, cw$code), ]
cw$note <- ""
cw$note[cw$country == "MLI" & cw$code == 10] <- "Taoudenit (10) merged into Timbuktu (6), as in the legacy script"
cw$note[cw$country == "MLI" & cw$code == 11] <- "Menaka (11) merged into Gao (7), as in the legacy script"
cw$note[cw$country == "TGO" & cw$code == 6] <- "Lome commune (6) merged into Maritime (1), as in the legacy script"
stopifnot(nrow(cw) == 106, length(unique(cw$region_id)) == 103)
rownames(cw) <- NULL
waemu_crosswalk <- cw

# ---- poverty lines (zref unique per country x year) ---------------------
pl <- unique(hh[, c("GID_0", "year", "zref")])
stopifnot(!anyDuplicated(pl[, 1:2]))
names(pl) <- c("country", "year", "poverty_line")
pl$year <- as.integer(pl$year)
pl <- pl[order(pl$country, pl$year), ]
rownames(pl) <- NULL
waemu_poverty_lines <- pl

# ---- regions geometry -----------------------------------------------------
# waemu_regions is built from openly licensed boundaries (geoBoundaries and
# Natural Earth) by data-raw/waemu_regions_open.R; see inst/COPYRIGHTS. The
# former layer derived from GADM 3.6 (whose licence forbids redistribution)
# is no longer built or distributed.

# ---- synthetic households with the WAEMU structure ----------------------
set.seed(20261204)
make_syn <- function() {
  ctry <- c("BFA", "CIV", "TGO")
  out <- list()
  for (cc in ctry) for (yr in c(2018L, 2021L)) {
    regs <- cw[cw$country == cc & !duplicated(cw$region_id), ]
    for (k in seq_len(nrow(regs))) {
      ncl <- 3L
      for (g in seq_len(ncl)) {
        m <- 8L
        z <- pl$poverty_line[pl$country == cc & pl$year == yr]
        mil <- sample(1:2, 1, prob = c(0.4, 0.6))
        reff <- stats::rnorm(1, 0, 0.25) + 0.15 * (regs$region_id[k] %% 3)
        hs <- pmax(1L, stats::rpois(m, 4.5))
        pc <- z * exp(0.25 + reff + 0.3 * (mil == 1) + stats::rnorm(1, 0, 0.15) +
                        stats::rnorm(m, 0, 0.55))
        dtot <- pc * hs
        fshare <- stats::plogis(stats::rnorm(m, 0.3, 0.4))
        dsp <- round(stats::runif(1, 0.9, 1.1), 4)
        dtp <- round(stats::runif(1, 0.97, 1.03), 4)
        out[[length(out) + 1]] <- data.frame(
          country = cc, year = yr, hhid = NA_real_,
          grappe = g + 100L * k, menage = seq_len(m),
          vague = sample(1:2, 1), region = regs$code[k], milieu = mil,
          hhweight = round(stats::runif(1, 80, 900) * stats::runif(m, 0.9, 1.1), 3),
          hhsize = hs,
          eqadu1 = round(hs * stats::runif(m, 0.7, 0.9), 3),
          eqadu2 = round(hs * stats::runif(m, 0.65, 0.85), 3),
          hgender = sample(1:2, m, TRUE, prob = c(0.8, 0.2)),
          hage = sample(20:80, m, TRUE),
          heduc = sample(1:9, m, TRUE, prob = c(.55, .01, .18, .1, .01, .06, .02, .02, .05)),
          hdiploma = sample(0:10, m, TRUE, prob = c(.7, .11, .06, .015, .01, .03, .015, .015, .01, .01, .005)),
          dali = dtot * fshare, dnal = dtot * (1 - fshare), dtot = dtot,
          pcexp = dtot / (hs * dsp * dtp), zref = z,
          def_spa = dsp, def_temp = dtp, stringsAsFactors = FALSE)
      }
    }
  }
  s <- do.call(rbind, out)
  s$hhid <- s$grappe * 100 + s$menage
  s
}
waemu_synthetic <- make_syn()
rownames(waemu_synthetic) <- NULL
print(dim(waemu_synthetic))

u8 <- function(df) { for (n in names(df)) if (is.character(df[[n]])) df[[n]] <- enc2utf8(df[[n]]); df }
waemu_crosswalk <- u8(waemu_crosswalk)

usethis_save <- function(...) {
  nm <- as.character(substitute(list(...)))[-1]
  for (n in nm) save(list = n, file = file.path("data", paste0(n, ".rda")),
                     compress = "xz", envir = parent.frame())
}
usethis_save(waemu_crosswalk, waemu_poverty_lines, waemu_synthetic)
print(file.size(list.files("data", full.names = TRUE)))
