#' Closing the limitations of the companion article
#'
#' Section 5.2 of the companion article assesses the assumptions of the
#' monitoring framework, and Section 5.3 specifies the region-level
#' analyses still required. Each one has a function in RegionSPC:
#'
#' | Section | Limitation | Function(s) |
#' |---|---|---|
#' | 5.2.1 | log-normal margins checked on the pooled sample only | [margin_diagnostics()], [margin_select_subgroup()], [mplpms_pit()] |
#' | 5.2.2 | endogeneity of education and participation | [endog_check()] |
#' | 5.2.3 | one copula family for all regions; no lower-tail dependence | [local_copula()] |
#' | 5.2.4 | the MRF neighbourhood graph is a modelling choice | [adjacency_sensitivity()] |
#' | 5.2.5 | economic, not probabilistic, reference values; no run-length properties | [spc_signals()] (`calibrated = TRUE`), [confint.spc_index_table()], [spc_limits_funnel()], [spc_limits_sequential()], [spc_arl()] |
#' | 5.2.6 | clustering and stratification ignored; nominal welfare | [design_bootstrap()], [welfare_measure()] (`concept = "pcexp"`, `deflate`, `price_table`) |
#' | 5.3 | region-level tests of the joint readings of Table 8 | [spc_link()], [dependence_shift()], [dfl_decompose()], [policy_map()] |
#'
#' [subsample_profile()] draws the stratified cluster subsamples on which
#' the new copula fits stay feasible.
#'
#' **Section 5.2.5, probabilistic and sequential limits.** The rules of
#' Table 4 compare indices with the bloc-wide centre line and with their
#' previous value, so their false-alarm rate is not defined. Layer 6 of the
#' package adds calibrated alternatives: one-sided confidence bounds against
#' the centre line with design-based standard errors (`S2cal`, `S3cal`,
#' optionally with Benjamini-Hochberg control; t references on the design
#' degrees of freedom, which matter when a region has few enumeration
#' areas), funnel limits, and
#' Shewhart, EWMA and CUSUM limits for a series of profiles, estimated from
#' baseline profiles, with their average run lengths. The example below is
#' ready for a vignette: it monitors a headcount series of four profiles,
#' with the first two as the Phase I baseline.
#'
#' @name limitations
#' @aliases RegionSPC-limitations
#' @keywords documentation
#' @examples
#' # Section 5.2.5: calibrated and sequential limits
#' p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))
#' tab <- spc_indices(p, indices = c("fgt0", "watts"))
#' sig <- spc_signals(tab, calibrated = TRUE, fdr = TRUE)
#' table(rule = sig$S2_2021, calibrated = sig$S2cal_2021)
#' head(spc_limits_funnel(tab, "fgt0"))
#' # a headcount series over four profiles; 2018 and 2021 are the baseline
#' s <- data.frame(unit = rep(c("A", "B", "C"), each = 4),
#'                 year = rep(c(2018, 2021, 2024, 2027), 3),
#'                 value = c(0.40, 0.41, 0.40, 0.47, 0.30, 0.31, 0.30, 0.30,
#'                           0.50, 0.49, 0.50, 0.51), se = 0.01)
#' spc_limits_sequential(s, method = "cusum", baseline_profiles = c(2018, 2021))
#' # in-control and out-of-control average run lengths of the CUSUM
#' spc_arl(method = "cusum", shift = c(0, 1), nsim = 200, seed = 1)
NULL
