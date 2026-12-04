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
* win-builder R-release (R 4.6.2, Windows Server 2022): Status 1 NOTE (New
  submission; possibly misspelled words in DESCRIPTION, all proper names,
  method names such as CUSUM and EWMA, and the French survey title
  'Enquete Harmonisee sur les Conditions de Vie des Menages').
* win-builder R-devel (2026-11-17 r90926, Windows Server 2022): Status 1 NOTE
  (the same New submission and spelling NOTE as R-release).
* macOS builder (R 4.6.1 Patched, aarch64-apple-darwin23): Status OK.
* GitHub Actions: windows and ubuntu (release, devel, oldrel-1) and macOS
  (release, oldrel-1): all 8 jobs pass (0 errors, 0 warnings). macOS R-devel
  is not in the matrix because the runner has no CRAN binaries for R-devel
  and cannot build the dependencies Matrix and sf from source.

## R CMD check results

Local Windows, R 4.6.2, `R CMD check --as-cran` on the built tarball, in
CRAN mode (`NOT_CRAN` unset), with CRAN's incoming checks (remote URL checks
included) and the PDF manual:

    0 errors | 0 warnings | 1 note   (Status: 1 NOTE; about 4 minutes)

* checking CRAN incoming feasibility ... NOTE
  - New submission.
  The GitHub URLs in DESCRIPTION resolve (the repositories are public).

The local MiKTeX installation can write a file 'lastMiKTeXException' to the
temporary directory while the PDF manual is built. It does not come from
the package, so the local check excluded that one file name from the
temp-directory detritus check (`_R_CHECK_THINGS_IN_TEMP_DIR_EXCLUDE_` set to
`^lastMiKTeXException$`); nothing else was excluded. On win-builder, with
no exclusion, the check reports no problems (win-builder does not run the
temp-directory detritus check).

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
  In the local `--as-cran` check: examples 17 s, examples with
  `--run-donttest` 89 s, tests 18 s, vignette re-building 16 s, whole
  check about 4 minutes.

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
