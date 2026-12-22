# Package index

## Package

- [`RegionSPC`](https://brassbe1982.github.io/RegionSPC/reference/RegionSPC-package.md)
  [`RegionSPC-package`](https://brassbe1982.github.io/RegionSPC/reference/RegionSPC-package.md)
  : RegionSPC: Statistical Process Control for Regional Household
  Consumption

## Bloc specification

Countries, regions, crosswalks and poverty lines of a regional bloc.

- [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md)
  : Bloc specification
- [`bloc_waemu()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_waemu.md)
  : The WAEMU bloc specification
- [`write_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md)
  [`read_bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/write_bloc_spec.md)
  : Write and read a bloc specification as YAML
- [`poverty_line()`](https://brassbe1982.github.io/RegionSPC/reference/poverty_line.md)
  : Poverty line lookup

## Ingest and harmonise

Reading EHCVM files, the legacy data and any household table.

- [`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)
  : Read an EHCVM household welfare file
- [`harmonise_profiles()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
  [`read_ehcvm_welfare_df()`](https://brassbe1982.github.io/RegionSPC/reference/harmonise_profiles.md)
  : Harmonise EHCVM welfare files into one profile
- [`as_profile()`](https://brassbe1982.github.io/RegionSPC/reference/as_profile.md)
  : Household profile: the generic schema of RegionSPC
- [`legacy_profile()`](https://brassbe1982.github.io/RegionSPC/reference/legacy_profile.md)
  : Profile from the legacy WAEMU analysis data
- [`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)
  [`legacy_split_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md)
  : Import the legacy WAEMU analysis data
- [`recode_ehcvm()`](https://brassbe1982.github.io/RegionSPC/reference/recode_ehcvm.md)
  : Recode EHCVM household-head variables with explicit lookup tables
- [`recode_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/recode_legacy.md)
  : Reproduce the legacy recodes exactly
- [`recode_audit()`](https://brassbe1982.github.io/RegionSPC/reference/recode_audit.md)
  : Audit of legacy versus corrected recodes
- [`ehcvm_codebook()`](https://brassbe1982.github.io/RegionSPC/reference/ehcvm_codebook.md)
  : EHCVM code book
- [`ehcvm_core_columns()`](https://brassbe1982.github.io/RegionSPC/reference/ehcvm_core_columns.md)
  : Columns of the harmonised EHCVM welfare schema
- [`profile_design()`](https://brassbe1982.github.io/RegionSPC/reference/profile_design.md)
  : Survey design of a profile

## Geography

Region layers and neighbour structures.

- [`bloc_geometry()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry.md)
  : Region geometry of a bloc
- [`bloc_geometry_national()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_geometry_national.md)
  : National geometry of a bloc
- [`region_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/region_adjacency.md)
  : Region adjacency for spatial smoothers
- [`polys_from_sf()`](https://brassbe1982.github.io/RegionSPC/reference/polys_from_sf.md)
  [`sf_from_polys()`](https://brassbe1982.github.io/RegionSPC/reference/polys_from_sf.md)
  : Convert between sf polygons and mgcv polygon lists
- [`polys_audit()`](https://brassbe1982.github.io/RegionSPC/reference/polys_audit.md)
  : Check that an mgcv polygon list is labelled with the right regions

## Welfare measures

- [`welfare_measure()`](https://brassbe1982.github.io/RegionSPC/reference/welfare_measure.md)
  : Household welfare measures

## Phase I indices

Weighted inequality and poverty indices with design-based standard
errors, and decompositions.

- [`spc_indices()`](https://brassbe1982.github.io/RegionSPC/reference/spc_indices.md)
  : Phase I indices by region, country or bloc
- [`gini_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`atkinson_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`ge_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`fgt_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`watts_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`sen_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  [`sst_index()`](https://brassbe1982.github.io/RegionSPC/reference/gini_index.md)
  : Native weighted inequality and poverty indices
- [`growth_rate()`](https://brassbe1982.github.io/RegionSPC/reference/growth_rate.md)
  : Growth rate of an index between two profiles
- [`confint(`*`<spc_index_table>`*`)`](https://brassbe1982.github.io/RegionSPC/reference/confint.spc_index_table.md)
  : Confidence intervals of Phase I indices
- [`spc_layout()`](https://brassbe1982.github.io/RegionSPC/reference/spc_layout.md)
  : Switch an index table between wide and long layouts
- [`ge_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/ge_decompose.md)
  : Generalised entropy (Theil) decomposition into between and within
  groups
- [`fgt_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/fgt_decompose.md)
  : FGT subgroup decomposition
- [`datt_ravallion()`](https://brassbe1982.github.io/RegionSPC/reference/datt_ravallion.md)
  : Datt-Ravallion growth and redistribution decomposition
- [`dfl_decompose()`](https://brassbe1982.github.io/RegionSPC/reference/dfl_decompose.md)
  : DFL reweighting decomposition of an index change

## Signals, limits and tests

Signalling rules, calibrated and sequential limits, the register and
cross-national tests.

- [`spc_signals()`](https://brassbe1982.github.io/RegionSPC/reference/spc_signals.md)
  : Phase I signals S1, S2 and S3
- [`spc_limits_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_funnel.md)
  : Funnel limits for regional indices
- [`spc_limits_sequential()`](https://brassbe1982.github.io/RegionSPC/reference/spc_limits_sequential.md)
  : Sequential control limits over three or more profiles
- [`spc_arl()`](https://brassbe1982.github.io/RegionSPC/reference/spc_arl.md)
  : Average run length of a control rule by simulation
- [`spc_register()`](https://brassbe1982.github.io/RegionSPC/reference/spc_register.md)
  : Register of flagged regions (Table 9)
- [`spc_anova()`](https://brassbe1982.github.io/RegionSPC/reference/spc_anova.md)
  : Cross-national tests of regional index values
- [`games_howell()`](https://brassbe1982.github.io/RegionSPC/reference/games_howell.md)
  : Games-Howell pairwise comparisons

## Plots

- [`plot_spc_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_spc_map.md)
  : Geo-spatial control chart (choropleth map)
- [`plot_control_chart()`](https://brassbe1982.github.io/RegionSPC/reference/plot_control_chart.md)
  : Dot and limit control chart of regional indices
- [`plot_funnel()`](https://brassbe1982.github.io/RegionSPC/reference/plot_funnel.md)
  : Funnel plot
- [`plot_lorenz()`](https://brassbe1982.github.io/RegionSPC/reference/plot_lorenz.md)
  : Weighted Lorenz curves
- [`plot_profile_hist()`](https://brassbe1982.github.io/RegionSPC/reference/plot_profile_hist.md)
  : Histograms of household per-capita expenditure (Figure 3)
- [`plot_register()`](https://brassbe1982.github.io/RegionSPC/reference/plot_register.md)
  : Plot a register of flagged regions
- [`paper_figures()`](https://brassbe1982.github.io/RegionSPC/reference/paper_figures.md)
  : Regenerate the Phase I figures of the article (Figures 5 to 20)

## Phase II (MPLPMS)

The bivariate copula regression with a spatial smoother.

- [`mplpms_formula()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_formula.md)
  : Model formulas of the MPLPMS
- [`mplpms()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms.md)
  : Fit the MPLPMS (bivariate copula regression)
- [`mplpms_adjacency()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_adjacency.md)
  : Adjacency for the MPLPMS spatial smoother, with an island fix
- [`mplpms_compare()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_compare.md)
  : Compare copula families and margins of the MPLPMS
- [`mplpms_table()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_table.md)
  : Model-comparison table from fitted MPLPMS objects
- [`is_regular()`](https://brassbe1982.github.io/RegionSPC/reference/is_regular.md)
  : Regularity checks of a fitted copula regression
- [`mplpms_regional()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_regional.md)
  : Regional results of the MPLPMS
- [`mplpms_smooths()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_smooths.md)
  : Smooth functions of the MPLPMS: age and country effects
- [`mplpms_probs()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_probs.md)
  : Joint deprivation probabilities from the MPLPMS
- [`plot_mplpms_map()`](https://brassbe1982.github.io/RegionSPC/reference/plot_mplpms_map.md)
  : Map regional MPLPMS results
- [`fit_cache()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
  [`fit_cache_path()`](https://brassbe1982.github.io/RegionSPC/reference/fit_cache.md)
  : Cache a fitted model on disk

## Limitations of the article

Functions for Sections 5.2 and 5.3 of the companion article.

- [`limitations`](https://brassbe1982.github.io/RegionSPC/reference/limitations.md)
  [`RegionSPC-limitations`](https://brassbe1982.github.io/RegionSPC/reference/limitations.md)
  : Closing the limitations of the companion article
- [`mplpms_pit()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_pit.md)
  : Probability integral transforms of a fitted MPLPMS
- [`margin_diagnostics()`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md)
  [`plot(`*`<spc_margin_diag>`*`)`](https://brassbe1982.github.io/RegionSPC/reference/margin_diagnostics.md)
  : Subgroup diagnostics of the MPLPMS margins
- [`margin_select_subgroup()`](https://brassbe1982.github.io/RegionSPC/reference/margin_select_subgroup.md)
  : Compare marginal families by subgroup
- [`endog_check()`](https://brassbe1982.github.io/RegionSPC/reference/endog_check.md)
  : Endogeneity check of education or participation (recursive copula)
- [`local_copula()`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md)
  [`plot(`*`<spc_local_copula>`*`)`](https://brassbe1982.github.io/RegionSPC/reference/local_copula.md)
  : Local copula selection and lower-tail dependence
- [`adjacency_sensitivity()`](https://brassbe1982.github.io/RegionSPC/reference/adjacency_sensitivity.md)
  : Sensitivity of the regional effects to the adjacency graph
- [`design_bootstrap()`](https://brassbe1982.github.io/RegionSPC/reference/design_bootstrap.md)
  : Cluster bootstrap of the MPLPMS over enumeration areas
- [`subsample_profile()`](https://brassbe1982.github.io/RegionSPC/reference/subsample_profile.md)
  : Stratified cluster subsample of a profile
- [`dependence_shift()`](https://brassbe1982.github.io/RegionSPC/reference/dependence_shift.md)
  : Region-specific change in food/non-food dependence

## Link and policy

Phase I-Phase II correspondence (Table 8) and the policy map (Table 10).

- [`spc_link()`](https://brassbe1982.github.io/RegionSPC/reference/spc_link.md)
  : Link Phase I signals and Phase II regional estimates (Table 8)
- [`policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/policy_map.md)
  : Map monitoring signals to policy instruments (Table 10)
- [`read_policy_map()`](https://brassbe1982.github.io/RegionSPC/reference/read_policy_map.md)
  : Read a policy map

## Simulation

- [`simulate_bloc()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_bloc.md)
  : Simulate a regional bloc of household consumption surveys
- [`simulate_truth()`](https://brassbe1982.github.io/RegionSPC/reference/simulate_truth.md)
  : Population values of the indices of a simulated bloc
- [`mplpms_simulate()`](https://brassbe1982.github.io/RegionSPC/reference/mplpms_simulate.md)
  : Simulate data for the MPLPMS

## Reports and pipeline

Results bundles, the errata comparison and Quarto reports.

- [`run_monitoring()`](https://brassbe1982.github.io/RegionSPC/reference/run_monitoring.md)
  : Run the monitoring pipeline into a results bundle
- [`spc_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/spc_bundle.md)
  : Build a results bundle from its parts
- [`save_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md)
  [`read_bundle()`](https://brassbe1982.github.io/RegionSPC/reference/save_bundle.md)
  : Save and read a results bundle
- [`plot(`*`<spc_bundle>`*`)`](https://brassbe1982.github.io/RegionSPC/reference/plot.spc_bundle.md)
  : Plot a results bundle
- [`compare_legacy()`](https://brassbe1982.github.io/RegionSPC/reference/compare_legacy.md)
  : Compare a legacy and a corrected bundle (errata)
- [`render_report()`](https://brassbe1982.github.io/RegionSPC/reference/render_report.md)
  : Render a monitoring report

## Data

- [`waemu_regions`](https://brassbe1982.github.io/RegionSPC/reference/waemu_regions.md)
  : WAEMU monitoring regions
- [`waemu_crosswalk`](https://brassbe1982.github.io/RegionSPC/reference/waemu_crosswalk.md)
  : WAEMU region crosswalk
- [`waemu_poverty_lines`](https://brassbe1982.github.io/RegionSPC/reference/waemu_poverty_lines.md)
  : WAEMU poverty lines
- [`waemu_synthetic`](https://brassbe1982.github.io/RegionSPC/reference/waemu_synthetic.md)
  : Synthetic WAEMU households
