## Submission

This is a new submission (RegionSPC 0.1.0).

RegionSPC implements statistical process control for monitoring household
consumption, poverty and inequality across the regions of a regional bloc
(survey-weighted indices, control charts and calibrated limits, and a
bivariate copula regression with a spatial smoother), with the West African
Economic and Monetary Union as the built-in case study.

## Test environments

* local Windows 11, R 4.6.2 (x86_64-w64-mingw32/x64): `R CMD check --as-cran`
  on the built tarball.
* win-builder (devel and release): [pending]
* macOS builder (release): [pending]
* GitHub Actions (windows, macOS, ubuntu x release, devel, oldrel-1):
  [pending; workflow in .github/workflows/R-CMD-check.yaml]
* R-hub: [pending]

## R CMD check results

Local Windows, R 4.6.2, `R CMD check --as-cran` on the built tarball, in
CRAN mode (`NOT_CRAN` unset), with CRAN's incoming checks (remote URL checks
included) and the PDF manual:

    0 errors | 0 warnings | 1 note   (Status: 1 NOTE; 4 min 59 s)

* checking CRAN incoming feasibility ... NOTE
  - New submission.
  - Possibly invalid URLs (404): https://github.com/brassbe1982/RegionSPC,
    its /issues and /actions pages, and
    https://github.com/brassbe1982/RegionSPCapp. The repositories will be
    public before submission; [pending: re-run the check once they exist].

The local MiKTeX installation can write a file 'lastMiKTeXException' to the
temporary directory while the PDF manual is built. It does not come from
the package, so the local check excluded that one file name from the
temp-directory detritus check (`_R_CHECK_THINGS_IN_TEMP_DIR_EXCLUDE_` set to
`^lastMiKTeXException$`); nothing else was excluded. [pending: confirm on
win-builder that the detritus check is clean.]

## Data and licences

* The package code is MIT licensed.
* The bundled region boundaries (`waemu_regions`, and the copies of that
  layer inside the two example results bundles in `inst/extdata`) are
  third-party data. The layer combines geoBoundaries layers (public domain,
  CC BY 4.0 and CC BY 3.0 IGO), OpenStreetMap-based geoBoundaries layers
  for Guinea-Bissau and Togo (ODbL 1.0) and Natural Earth data (public
  domain). Because it adapts ODbL data, the layer as a whole is made
  available under the ODbL 1.0; the maintainer has approved this. The
  licences, attributions and share-alike notice are in `inst/COPYRIGHTS`,
  referenced from the `Copyright:` field of DESCRIPTION.
* No survey microdata are included. `waemu_synthetic` is simulated, and the
  example bundles in `inst/extdata` hold aggregates only (regional and
  national indices and model summaries).

## Timing

* Examples: every example that fits a copula regression is wrapped in
  `\donttest{}`; the others run in under 5 seconds each.
* Vignettes use the synthetic data and stored results and never fit a
  copula model at build time (precomputed results are small rds files in
  `vignettes/precomputed/`); they build in a few seconds.
* Tests: the long model fits are skipped on CRAN (`skip_on_cran()`).
  In the local `--as-cran` check: examples 21 s, examples with
  `--run-donttest` 107 s, tests 44 s (1,499 expectations run, 39 blocks
  skipped on CRAN), vignette re-building 21 s, whole check about 5 minutes.

## Other notes

* No compiled code.
* `design_bootstrap()` uses at most 2 cores by default;
  `mplpms_compare()` is serial unless the user sets `parallel`. Examples,
  tests and vignettes use at most 2 cores.
* The package writes only to `tempdir()` in examples, tests and vignettes.
  `fit_cache()` writes to a user-supplied path or, by default, to
  `tools::R_user_dir("RegionSPC", "cache")`, and only when the user calls
  it.
* 'GJRM' (and other heavy packages) are in Suggests and used conditionally.
