# RegionSPC: Statistical Process Control for Regional Household Consumption

Statistical process control for monitoring household consumption,
poverty and inequality across the regions of a regional bloc. A bloc
specification describes the countries, administrative regions, region
crosswalks and poverty lines; the West African Economic and Monetary
Union (WAEMU) is built in. Household welfare files from the Enquete
Harmonisee sur les Conditions de Vie des Menages (EHCVM) are read,
harmonised across waves and recoded with explicit code-to-label tables.
Phase I indices (the Gini index with the estimator of Langel and Tille
(2013)
[doi:10.1111/j.1467-985X.2012.01048.x](https://doi.org/10.1111/j.1467-985X.2012.01048.x)
, Atkinson, generalised entropy, Watts, Sen, Sen-Shorrocks-Thon and
Foster-Greer-Thorbecke) are computed with survey weights and
design-based linearised or Rao and Wu (1988)
[doi:10.1080/01621459.1988.10478591](https://doi.org/10.1080/01621459.1988.10478591)
cluster-bootstrap standard errors. They feed geo-spatial control charts,
calibrated and sequential (Shewhart, EWMA, CUSUM) limits and a register
of flagged regions. Phase II fits a bivariate copula regression of food
and non-food consumption with a Markov random field smoother over the
regions, through the 'GJRM' package of Marra and Radice (2017)
[doi:10.1016/j.csda.2017.03.004](https://doi.org/10.1016/j.csda.2017.03.004)
. The bundled WAEMU region boundaries come from geoBoundaries (Runfola
et al. 2020)
[doi:10.1371/journal.pone.0231866](https://doi.org/10.1371/journal.pone.0231866)
and Natural Earth. An exact replication mode reproduces the published
results of the companion article, which builds on Niankara et al. (2025)
[doi:10.1109/GCET68529.2025.11450624](https://doi.org/10.1109/GCET68529.2025.11450624)
. Simulation tools, a results bundle and 'Quarto' policy reports in
English and French complete the workflow.

## See also

Useful links:

- <https://github.com/brassbe1982/RegionSPC>

- Report bugs at <https://github.com/brassbe1982/RegionSPC/issues>

## Author

**Maintainer**: Ibrahim Niankara <Ibrahim.niankara@aau.ac.ae>

Authors:

- Ibrahim Niankara <Ibrahim.niankara@aau.ac.ae>

Other contributors:

- BRASS Digital Lab (LLC registered in Burkina Faso, RCCM
  BF-OUA-01-2026-B13-02466;
  https://brassbe1982-bdlweb.share.connect.posit.cloud/) \[funder\]
