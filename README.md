# Denver Air Quality Observatory

An R Shiny portal for observations in Denver and nearby Commerce City. [Open the deployed app](https://01a2c9f5-6804-f9f1-7373-3652f8f572c8.share.connect.posit.cloud/).

**Sole contributor and maintainer: Priyanka.** Data providers retain attribution for their measurements and model products. This independent research resource is not an official City of Denver service.

## What is available

- **Master map:** date, pollutant and network filters across CCND, Love My Air, CDPHE mobile/stationary observations and facility fencelines. Source counts, screened numeric ranges and date coverage accompany each location. Mobile points are aggregated to approximately 100 m cells. Dates follow each source clock; coverage is not necessarily simultaneous.
- **Unusual readings:** CCND H₂S and PM₂.₅ event screening for a chosen period, last seven/30 calendar days, or the latest available week. A flag requires a reading above that station's preceding 30-day 99th percentile, with at least 168 baseline hours across seven dates. Consecutive flagged hours form episodes. Missing data or insufficient history produce an unknown/unassessed result, not a clean-air finding. CSV downloads retain all selected hours and peer context.
- **CCND near Suncor:** a linked station map next to its time series, with the contemporaneous median of at least three other stations.
- **Nearby comparisons:** distance-ranked station pairs, finite matched-hour counts, Pearson/Spearman correlations, optional hour-of-day adjustment, standardized paired time series, and station-minus-peer-median residuals. Cross-pollutant comparisons are exploratory because rolling H₂S and hourly-block PM₂.₅ intervals may not align exactly. No interpolation or significance claims.
- **Ground vs model:** archived NCAR CONUS-AQ 12 km surface dry PM₂.₅ versus CCND ground observations, March 25–31, 2026. All six stations map to one model cell. Hourly clock-label matching or daily common-hour means (18 pairs minimum), bias, MAE, RMSE, correlations, station/cell map and residuals are available. Valid time, initialization time and lead hours are retained. Ground averaging blocks and model diagnostic times are not known to be identical; this is exploratory, not formal forecast verification.
- **Fenceline comparison:** Suncor, Phillips 66 and Sinclair/Holly in the common July–September 2026 quarter; benzene, H₂S and HCN. Daily path summaries of source one-hour products retain detected, censored and other-flag counts, detection limits and units. Different sensitivities preclude ranking facilities by detected-value medians. The source clock/window conventions are not harmonized for hourly correlations.
- **CDPHE mobile:** Q2 2026 Suncor/Phillips 66 and Holly routes, with GPS, time series, qualifiers and source-row provenance. Source clocks remain fixed MST (UTC−07), including summer. Maps omit questionable GPS and display at most 3,000 retained positions; downloads preserve all route/date records. Source inlet delays are not corrected.
- **CDPHE stationary:** 2025 Commerce City and Wheat Ridge VOCs, carbonyls, metals and PAHs, preserving duration, units, quality codes, qualifiers and detection limits.
- **Monitor map / Facility:** Love My Air snapshot screening and Suncor H-25 stack SO₂ mass plus its CEMS equipment inventory. Stack mass is not an ambient concentration.
- **Smoke & events:** Denver County AQI, NOAA HMS overhead smoke and a curated 2017 ozone exceptional-event register. It distinguishes EPA concurrence from state-submitted monitor-days not reviewed in the July 2018 letter. The register is not exhaustive or a current status assessment; it does not remove observations.
- **Models & forecasts:** official NCAR CONUS-AQ/WRF-Chem, WACCM and model-evaluation links with grid/method context. The separate Ground vs model tab uses public NCAR THREDDS numerical subsets for the archived 12 km comparison. Other products remain external links. GDEX account-based custom subsetting and WACCM requests have separate access requirements. The 4 km Colorado chemistry grid and 1.3 km meteorology-only grid are explicitly distinguished.
- **Source catalog / Data and methods:** additional CDPHE repository links, integration status, source URLs, hashes and CSV downloads.

## Coverage and limits

| Dataset | Bundled coverage |
|---|---|
| Love My Air | 28 partner-feed sites; capture 2026-12-30 18:22 UTC; each reading has its own update date; 12 flagged AQI values withheld |
| CCND | Six stations; January–March 2026; 2,159 source clock labels per pollutant |
| Suncor CEMS | January 2026; 744 H-25 hourly SO₂ records |
| CDPHE mobile | 334,179 records over 20 deployment dates, April 1–June 9, 2026 |
| CDPHE stationary | 9,232 parameter records at two sites in 2025 |
| Facility fencelines | 5,229 daily path/parameter summaries, July–September 2026 |
| NCAR WRF-Chem | Surface PM₂.₅, March 25–31, 2026 local dates; 168 valid hourly timestamps; one 12 km cell |
| NOAA HMS | August 4–10, 2025, overlap at Denver CAMP |
| EPA AirData | Denver County daily AQI, 2023–2025 |
| Exceptional-event register | 16 monitor-days from the EPA letter of July 11, 2018 |

**Measurements are historical snapshots, with no automatic refresh or live alerts.** Calendar-week searches may have no coverage. Shared patterns within CCND do not quantify a citywide regional contribution. A statistical flag, overhead smoke and an EPA-concurred exceptional event are different things. Correlations/residuals cannot identify a pollution source. Instrument response, siting, weather and clock/averaging conventions need consideration. Model-minus-observation residuals would include both model and measurement error.

Fenceline non-detects are never replaced with zero. Phillips 66's selected sheet contains valid one-hour records only; absent hours are not assumed valid. Mobile and stationary master-map numeric summaries omit flagged values; the stationary detail view intentionally shows original numeric values alongside qualifiers. AQI and concentration remain separate parameters. The Love My Air roster includes Fort Collins High School outside the initial Denver map extent.

For current public guidance, use [AirNow](https://www.airnow.gov/).

## Run locally

With R 4.5.0 or later, from the repository root:

```r
install.packages(c("shiny", "leaflet"))
shiny::runApp(".")
```

Bundled CSV/RDS data require no API keys or database. OpenStreetMap basemaps need internet. `R/_disable_autoload.R` tells Shiny to let `app.R` initialize modules explicitly after their data and helpers.

## Validate and deploy

```r
install.packages(c("testthat", "withr", "rsconnect"))
source("scripts/test.R")
source("scripts/manifest.R")
source("scripts/deploy.R")
```

Tests cover startup, output rendering, matched/cross-pollutant correlations, missing and constant series, preceding-period event baselines, episode grouping, empty periods, censoring counts and master-map consistency. GitHub Actions runs them on pushes and pull requests.

Deployment uses the existing `pdez90` account on `connect.posit.cloud` and explicitly reuses the existing content ID. Credentials stay outside Git. Only `app.R`, `R/` and `data/` are bundled. Regenerate `manifest.json` after changing runtime files/dependencies. **GitHub pushes do not automatically republish this rsconnect deployment**; run `scripts/deploy.R` afterward. [Posit deployment documentation](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).

## Reproduce the data

Original ingestion is preserved in [pipeline/README.md](pipeline/README.md). Its nine CSV outputs exactly match the supplied archive/checksums. `DenverAir_Pipeline.zip` is attached to release `v0.1.0`.

Additional imports are written in R. From the repository root:

```r
install.packages(c("readxl", "xml2", "digest", "jsonlite", "data.table", "ncdf4", "curl"))
```

```sh
Rscript scripts/build_ccnd_locations.R
Rscript scripts/build_cdphe.R
Rscript scripts/build_fenceline.R
Rscript scripts/build_master.R
Rscript scripts/build_ncar.R
```

The CDPHE and fenceline scripts download missing inputs to ignored raw caches and reject files whose SHA-256 differs from the pinned source manifests. An optional first argument selects an existing raw directory. Revisions require deliberate review, not silent replacement. File modification timestamps are acquisition-time fallbacks, not independent proof of retrieval. The CCND metadata snapshot is saved under `pipeline/metadata/`; present-day coordinates do not verify historical station relocations. The CDPHE repository catalog is a saved link inventory, not a claim that every file was imported. The exceptional-event CSV is manually transcribed from its linked EPA decision letter.

Raw files are unnecessary to run the portal. Downloaded public source packets can be revised or removed upstream; their manifests preserve the expected hashes.

The NCAR builder uses OPeNDAP for grid metadata and small public NCSS NetCDF subsets for hourly values, with two concurrent readers and retry/backoff for provider rate limits. It does not require a login for this public service. Arguments are raw-cache directory, start local date and end local date (defaults: March 25–31, 2026). The `ncar_sources` SHA-256 values identify exact downloaded subsets; server-generated history timestamps can change a subset file's hash without changing its numbers. The full upstream NetCDF files are not downloaded or hashed. NCAR/UCAR model attribution and the GDEX dataset citation remain linked in the app.
