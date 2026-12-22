# RegionSPC

Statistical process control for regional household consumption, in R.

RegionSPC monitors consumption, poverty and inequality across the
regions of a regional bloc in two phases:

- **Phase I**: survey-weighted inequality and poverty indices (Gini,
  Atkinson, generalised entropy, Watts, Sen, Sen-Shorrocks-Thon, FGT)
  with design-based standard errors, geo-spatial control charts, the
  signalling rules of the companion article and their calibrated
  versions, sequential (Shewhart, EWMA, CUSUM) limits and a register of
  flagged regions;
- **Phase II**: a bivariate copula regression of food and non-food
  consumption (via ‘GJRM’) with a Markov random field smoother over the
  regions, which maps location, scale and dependence region by region.

It is bloc-agnostic: everything country-specific lives in a bloc
specification. The West African Economic and Monetary Union (WAEMU) is
the built-in case study, with an exact replication mode
(`legacy = TRUE`) for the published results and corrected defaults.
Results bundles feed ‘Quarto’ policy reports in English and French and
the Shiny platform
[RegionSPCapp](https://github.com/brassbe1982/RegionSPCapp).

## Installation

``` r

# install.packages("remotes")
remotes::install_github("brassbe1982/RegionSPC")
```

## Example

``` r

library(RegionSPC)
p <- harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic))  # simulated
tab <- spc_indices(p, by = "region", indices = c("gini", "watts", "fgt0"))
sig <- spc_signals(tab)
spc_register(sig, top_n = 3)
#> <spc_register> 16 regions flagged (top 3 per chart)
#>  country region            priority
#>  CIV     Moronou           3
#>     signals: S2 2021: Watts, FGT(0) headcount
#>  BFA     Plateau-Central   3
#>     signals: S3: Watts, FGT(0) headcount
#>  BFA     Centre            3
#>     signals: S2 2021: Watts; S3: Watts
#>  CIV     Yamoussoukro      3
#>     signals: S2 2021: FGT(0) headcount
#>  CIV     San-Pédro         3
#>     signals: S2 2021: Watts
#>  CIV     N'zi              3
#>     signals: S2 2021: FGT(0) headcount
#>  BFA     Boucle du Mouhoun 3
#>     signals: S3: FGT(0) headcount
#>  CIV     Bafing            2
#>     signals: S2 2021: Gini; S2 2018: FGT(0) headcount
#>  BFA     Est               2
#>     signals: S2 2021: Gini; S3: Gini
#>  CIV     Iffou             2
#>     signals: S2 2021: Gini; S3: Gini
#>  BFA     Sahel             1
#>     signals: S2 2018: Gini, Watts, FGT(0) headcount
#>  BFA     Haut-Bassins      1
#>     signals: S2 2018: Gini, Watts
#>  CIV     Grands Ponts      1
#>     signals: S3: Watts, FGT(0) headcount
#>  CIV     Marahoué          1
#>     signals: S2 2018: Watts, FGT(0) headcount
#>  CIV     Worodougou        1
#>     signals: S3: Gini
#>  CIV     Agnéby-Tiassa     1
#>     signals: S2 2018: Gini
plot_spc_map(tab, "fgt0", profile = 2021, signals = TRUE)
```

![](reference/figures/README-example-1.png)

The default welfare measure is the one of the companion article, nominal
consumption per capita (`dtot / hhsize`). The World Bank’s official real
per-capita aggregate (`pcexp`, against the official lines `zref`) stays
available as the official-measure robustness check; with person weights
it reproduces the official national headcount rates:

``` r

spc_indices(welfare_measure(p, concept = "pcexp", name = "real_pc"), by = "country", welfare = "real_pc")
```

`waemu_synthetic` is simulated; no survey microdata ship with the
package. The EHCVM data are available from the World Bank Microdata
Library and are read with
[`read_ehcvm_welfare()`](https://brassbe1982.github.io/RegionSPC/reference/read_ehcvm_welfare.md)
or
[`import_legacy_rdata()`](https://brassbe1982.github.io/RegionSPC/reference/import_legacy_rdata.md).

## Documentation

- [`vignette("getting-started")`](https://brassbe1982.github.io/RegionSPC/articles/getting-started.md):
  profile, indices, signals, register, maps, bundle and report.
- [`vignette("waemu-replication")`](https://brassbe1982.github.io/RegionSPC/articles/waemu-replication.md):
  reproducing the published WAEMU results and the corrected ones, with a
  summary of the audit findings.
- [`vignette("new-bloc")`](https://brassbe1982.github.io/RegionSPC/articles/new-bloc.md):
  another regional bloc with
  [`bloc_spec()`](https://brassbe1982.github.io/RegionSPC/reference/bloc_spec.md).
- [`vignette("limitations")`](https://brassbe1982.github.io/RegionSPC/articles/limitations.md):
  the functions that address the limitations of the article, with the
  Monte Carlo summary.
- [`vignette("phase2-mplpms")`](https://brassbe1982.github.io/RegionSPC/articles/phase2-mplpms.md):
  the Phase II copula model.

The interactive platform is the separate package
[RegionSPCapp](https://github.com/brassbe1982/RegionSPCapp).

## Citation

If you use RegionSPC, please cite the companion article and the
publication on which the framework builds (`citation("RegionSPC")`):

- Niankara, I. *Application of Advanced Statistical Process Control
  methodologies to Regional Consumption Process Monitoring: Evidence
  from the WAEMU bloc*. Manuscript under review.
- Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and
  Alghool, S. (2025). The Impact of Artificial Intelligence on Fresh
  Graduate Labor Demand: A Theoretical and Empirical Analysis with
  Industry and Firm Heterogeneity. *2025 Global Congress on Emerging
  Technologies (GCET)*, IEEE. <doi:10.1109/GCET68529.2025.11450624>

## Licence

The code is released under the MIT licence. The bundled WAEMU region
boundaries (`waemu_regions`, also stored in the example bundles in
`inst/extdata`) are third-party data: the layer as a whole is licensed
under the Open Database License (ODbL) 1.0, and it contains
geoBoundaries layers under CC BY 3.0/4.0 or in the public domain and
Natural Earth data (public domain). Attribution and licence notices are
in `inst/COPYRIGHTS`.

Development of RegionSPC is funded by the BRASS Digital Lab.
