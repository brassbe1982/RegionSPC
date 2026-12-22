# Changelog

## RegionSPC 0.1.0

First release. RegionSPC monitors household consumption, poverty and
inequality across the regions of a regional bloc with statistical
process control, in two phases (survey-weighted indices and control
charts; a bivariate copula regression with a spatial smoother). It is
the companion software of *Application of Advanced Statistical Process
Control methodologies to Regional Consumption Process Monitoring:
Evidence from the WAEMU bloc* (Niankara, under review). WAEMU is the
built-in case study, with corrected defaults and an exact replication
mode (`legacy = TRUE`) for the published results.

### Bloc specification and data

- [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md),
  [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md),
  [`read_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md)
  and
  [`write_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md)
  describe a bloc: countries and their administrative level, the region
  crosswalk (including merges such as Ménaka into Gao), poverty lines by
  country and year, currency and deflators. Nothing else in the package
  is WAEMU-specific.
- Ingest and harmonisation:
  [`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md),
  [`read_ehcvm_welfare_df()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md),
  [`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md),
  [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  (any household table),
  [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  and
  [`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)
  (the published RData, without the per-row polygons: finding A5).
  - Recodes are driven by explicit code-to-label tables from the EHCVM
    dictionary
    ([`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md));
    [`recode_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/recode_legacy.md)
    keeps the published positional recodes and
    [`recode_audit()`](https://brassbe1982.github.io/RegionSPC/reference/recode_audit.md)
    tabulates the differences (finding A7: the CEPE and BAC diploma
    labels were swapped, and the institutional sector and
    socio-professional labels shifted). Out-of-dictionary codes become
    their own “Other” level.
  - Strata are built from country, survey region and milieu; clusters
    are nested within strata.
  - [`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
    warns when a file’s poverty line differs from the specification
    (Burkina Faso 2021: 247,806 against 247,861.5).
- [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md):
  nominal or real (`pcexp`) consumption, per capita or per adult
  equivalent, food or non-food, with spatial and temporal deflators and
  an optional cross-country price table.
- Data sets: `waemu_regions` (103 regions), `waemu_crosswalk`,
  `waemu_poverty_lines` and `waemu_synthetic` (simulated households with
  the EHCVM layout). No survey microdata ship with the package.
- `inst/extdata` holds the WAEMU results bundles in both modes
  (aggregates only), used by the vignettes and examples. Their Phase II
  extracts carry the regional totals of
  [`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md),
  recomputed from the full-data Gaussian fits.

### Geography

- `waemu_regions` is built from openly licensed boundaries:
  geoBoundaries gbOpen layers (ADM1; ADM2 for Côte d’Ivoire) and Natural
  Earth admin-1 for Niger, matched to the 103 monitoring regions through
  an explicit name table. The layer as a whole is under the ODbL 1.0;
  attribution and licences are in `inst/COPYRIGHTS`. No GADM geometry is
  distributed.
- `bloc_geometry(source = c("open", "legacy_polys", "user"))`,
  [`bloc_geometry_national()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry_national.md),
  [`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)
  (queen, rook, within-country, distance, k nearest neighbours, polygon
  list),
  [`polys_from_sf()`](https://brassbe1982.github.io/RegionSPC/reference/polys_from_sf.md)
  and
  [`polys_audit()`](https://brassbe1982.github.io/RegionSPC/reference/polys_audit.md).
  - `source = "legacy_polys"` rebuilds the published GADM layer from the
    user’s own `WAEMU.polys`, relabelling each polygon by location: the
    names of that list follow the GADM file order, not the region index,
    so the published MRF graph linked the wrong regions (finding A9).
  - Queen contiguity on the open layer has 234 links; every region has a
    neighbour.

### Phase I: indices, signals and charts

- [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  computes the Gini (Langel-Tillé estimator, invariant to the scale of
  the weights), Atkinson, generalised entropy, Watts, Sen,
  Sen-Shorrocks-Thon and FGT(0, 1, 2) indices by region, country, bloc
  or any grouping, for every profile.
  - Corrected defaults: survey weights times household size
    (person-level indices), each country’s own poverty line, standard
    FGT labels, simple growth rates and design-based standard errors
    (linearised, or Rao-Wu cluster bootstrap), with t-quantile intervals
    on the design degrees of freedom
    ([`confint()`](https://rdrr.io/r/stats/confint.html)).
  - `legacy = TRUE` reproduces the published index tables to within
    2e-11: unweighted, per household, Burkina Faso’s line for every
    country (finding A1), the
    [`ineq::Foster`](https://rdrr.io/pkg/ineq/man/pov.html) exponents
    (A2), and midpoint growth (A4).
  - Zero or negative welfare is excluded only from the indices that need
    logarithms; growth from a zero base is `NA` with a flag, never
    `Inf`.
  - Individual index functions
    ([`gini_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
    and others),
    [`growth_rate()`](https://brassbe1982.github.io/RegionSPC/reference/growth_rate.md),
    and decompositions
    [`ge_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/ge_decompose.md),
    [`fgt_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/fgt_decompose.md),
    [`datt_ravallion()`](https://brassbe1982.github.io/RegionSPC/reference/datt_ravallion.md)
    and
    [`dfl_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/dfl_decompose.md).
- [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  applies rules S1/S2/S3 of the article with a selectable centre line,
  and calibrated flags S2*/S3* (one-sided design-based tests with
  Benjamini-Hochberg control across regions) and a priority score.
- Limits:
  [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md),
  [`spc_limits_sequential()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_sequential.md)
  (Shewhart, EWMA and CUSUM over three or more profiles with a Phase I
  baseline) and
  [`spc_arl()`](https://brassbe1982.github.io/RegionSPC/reference/spc_arl.md)
  (average run lengths; matches textbook ARL0 values).
- [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
  builds the register of flagged regions (Table 9), with rule text and
  priority; with the published rules it recovers all 30 published Table
  9 regions among those flagged.
- [`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md):
  classical ANOVA and Tukey HSD (reproducing the published tests),
  Welch’s test and Games-Howell comparisons
  ([`games_howell()`](https://brassbe1982.github.io/RegionSPC/reference/games_howell.md)).
- Graphics (ggplot2; leaflet optional):
  [`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md),
  [`plot_control_chart()`](https://brassbe1982.github.io/RegionSPC/reference/plot_control_chart.md),
  [`plot_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/plot_funnel.md),
  [`plot_lorenz()`](https://brassbe1982.github.io/RegionSPC/reference/plot_lorenz.md),
  [`plot_profile_hist()`](https://brassbe1982.github.io/RegionSPC/reference/plot_profile_hist.md),
  [`plot_register()`](https://brassbe1982.github.io/RegionSPC/reference/plot_register.md)
  and
  [`paper_figures()`](https://brassbe1982.github.io/RegionSPC/reference/paper_figures.md)
  (Figures 5 to 20 in both modes).

### Phase II: the MPLPMS copula regression

- [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)
  builds the five equations (location and scale of food and non-food
  consumption, copula dependence) with a country random effect and a
  Markov random field smoother over regions.
- [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  wraps [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html) (‘GJRM’
  is suggested) with corrected defaults:
  - survey weights normalised to mean 1 (finding A6: the published fit
    used the expansion weights as frequency weights, which inflates the
    AIC and BIC about 375-fold and shrinks the standard errors about
    19-fold);
  - dictionary recodes (A7);
  - queen contiguity of the open layer, restricted to the regions
    present in the profile, with any region left without a neighbour
    linked to its nearest region
    ([`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md));
  - `legacy = TRUE` uses raw weights, the legacy recodes and the
    built-in legacy neighbour graph, and reproduces Table 7 (AIC
    2,569,826,379, tau 0.348);
  - multistart, regularity checks
    ([`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md),
    judged on Kendall’s tau within each family’s range) and the usual
    methods (`print`, `summary`, `AIC`, `BIC`, `logLik`, `nobs`, `coef`,
    `vcov`).
- [`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)
  and
  [`mplpms_table()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_table.md):
  the Table 7 analogue over a grid of copulas and margins, regular fits
  ranked first, with sigma, theta and tau intervals of the household
  average (`interval = "mean"`) or as printed by GJRM’s
  [`summary()`](https://rdrr.io/r/base/summary.html)
  (`interval = "gjrm_summary"`).
- [`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md):
  per region and equation the raw MRF effect (matched by name, never by
  position), the identified regional total (country effect + MRF) and
  within-country contrast, survey-weighted regional parameters and
  percentage effects.
  [`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md)
  maps the regional total by default (`effect = "within"` or `"mrf"` on
  request).
- [`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)
  (joint against independence probabilities at the bloc means,
  poverty-line budgets or custom thresholds, checked against
  [`GJRM::copula.prob()`](https://rdrr.io/pkg/GJRM/man/copula.prob.html);
  extracts and bundles keep only the group averages, and
  [`print()`](https://rdrr.io/r/base/print.html) summarises those),
  [`mplpms_smooths()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_smooths.md),
  [`mplpms_simulate()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_simulate.md)
  and
  [`fit_cache()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
  (fingerprinted, atomic).

### Limitations of the article (Sections 5.2 and 5.3)

See
[`?limitations`](https://brassbe1982.github.io/RegionSPC/reference/limitations.md)
and
[`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md).

- 5.2.1 margins:
  [`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md),
  [`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md),
  [`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md).
- 5.2.2 endogeneity:
  [`endog_check()`](https://brassbe1982.github.io/RegionSPC/reference/endog_check.md)
  (recursive copula model; prints a caution because its default
  instrument is invalid with cluster effects).
- 5.2.3 one copula family:
  [`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md)
  by region, country or flagged set, with tail dependence.
- 5.2.4 neighbourhood graph:
  [`adjacency_sensitivity()`](https://brassbe1982.github.io/RegionSPC/reference/adjacency_sensitivity.md).
- 5.2.5 limits: calibrated signals, funnel and sequential limits, run
  lengths (above).
- 5.2.6 survey design:
  [`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)
  (cluster bootstrap within strata, at most 2 cores by default) and
  [`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md).
- 5.3 region-level readings:
  [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
  (Table 8),
  [`dependence_shift()`](https://brassbe1982.github.io/RegionSPC/reference/dependence_shift.md),
  [`dfl_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/dfl_decompose.md)
  and
  [`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)
  /
  [`read_policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/read_policy_map.md)
  (Table 10, from the editable `inst/policy/waemu_policy.yaml`).

### Simulation and Monte Carlo

- [`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md)
  draws a synthetic bloc with a two-stage survey design, copula-linked
  food and non-food consumption, regional and country effects and known
  injected shifts;
  [`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md)
  gives the population index values.
- `inst/montecarlo/` holds the scripts and summary results of three
  studies: index bias and interval coverage, false alarms, run lengths
  and power of the signalling rules (the published S2 and S3 rules flag
  about half of the in-control regions; the calibrated rules do not),
  and recovery of the copula regression.

### Pipeline and reports

- [`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)
  runs the workflow into an `spc_bundle` (aggregates only) with
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods;
  [`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md),
  [`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md),
  [`read_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md);
  [`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
  diffs a legacy and a corrected bundle (the data of the errata report).
- [`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)
  renders five Quarto templates (bloc, national, regional brief, errata,
  technical) in English or French to html, docx or pdf. The R process
  started by Quarto receives the session’s library paths (`R_LIBS`), so
  the templates load the same RegionSPC as the calling session.

### Documentation

- Vignettes: getting started, WAEMU replication, a new bloc, the
  limitations, and the Phase II model. They use the bundled synthetic
  data and stored results, and never fit a copula model at build time.
- A pkgdown reference index grouped by layer.

### Final review (before release)

- Print methods keep their header and summary lines within 70 characters
  (the regularity check, `mplpms_regional`, `spc_bundle`, index, signal,
  profile, register and limitation objects). The register prints each
  unit on one line with its signals on the next, instead of a wide
  `signals` column.
- Counts take the singular for one item (“1 region flagged”, “calibrated
  register: 1 region”, “1 country”).
- `mplpms_regional()$percent`: the intercepts of the mean equations are
  log levels, not contrasts, so their percentage effects are now `NA`
  (they were `100 (exp(b) - 1)`, about 4e7 %); estimates and standard
  errors are kept. The stored bundles and vignette extracts were updated
  the same way.
- Index, signal and unit tables list groups in natural order: digits in
  region names or codes compare as numbers (“Region 9” before “Region
  10”, code “2” before “10”). Names without digits, such as the WAEMU
  regions, keep their alphabetical order, so no WAEMU table changes.
- The WAEMU bundles in `inst/extdata` were regenerated with this
  version: their Phase II extracts now include the regional totals, so
  Phase II effect maps (`plot(bundle, "mplpms", param = "effect_mu1")`)
  and the regional brief report show the identified regional total
  (country effect + MRF) rather than the raw MRF term. Nothing else in
  the bundles changed.
