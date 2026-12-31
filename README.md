# Denver Air Quality Observatory

An R Shiny research portal combining air-quality observations from Denver and nearby Commerce City. [Open the deployed Shiny app](https://01a2c9f5-6804-f9f1-7373-3652f8f572c8.share.connect.posit.cloud/).

**Sole contributor and maintainer: Priyanka.**

This is an independent research resource, not an official City of Denver service. The first release uses the historical datasets supplied for this project. **It does not show live conditions or automatically collect new observations.** Data-source organizations retain attribution for their measurements.

## Explore

- **Monitor map:** 28 Love My Air partner-feed locations (including one in Fort Collins) with timestamps and snapshot quality screening. Twelve flagged AQI values are withheld.
- **Neighborhoods:** CCND H₂S and PM₂.₅ at six stations, with a contemporaneous median of at least three other stations; downloadable comparisons.
- **Facility:** Suncor H-25 hourly SO₂ mass and CEMS equipment inventory.
- **Air toxics:** CDPHE benzene samples, quality flags and detection limits.
- **Smoke and AQI:** NOAA HMS overhead-smoke classifications and EPA Denver County daily AQI.
- **Data and methods:** All nine processed tables, original source URLs, retrieval times and raw-file SHA-256 hashes.

## Data coverage

| Source | Coverage in this release |
|---|---|
| Love My Air | Snapshot captured 2026-12-30 at 18:22 UTC; individual readings have their own timestamps |
| CCND | January–March 2026; 2,159 local clock hours per pollutant |
| Suncor CEMS | January 2026; 744 H-25 hourly records |
| CDPHE air toxics | 59 benzene samples from 2025 |
| NOAA HMS | August 4–10, 2025, overlap at Denver CAMP |
| EPA AirData | Denver County daily AQI, 2023–2025 |

A station difference is a screening signal, not source attribution or evidence of a permit violation. CEMS time-zone and interval conventions need verification before matching to neighborhood observations. HMS smoke overhead does not establish surface exposure. The snapshot monitor status is not a claim about current availability. For current public air-quality information, visit [AirNow](https://www.airnow.gov/).

## Run locally

From the repository root, with R 4.5.0 or later:

```r
install.packages(c("shiny", "leaflet"))
shiny::runApp(".")
```

The app uses bundled CSVs and needs no API keys or database. The map basemap requires internet access; analytical tables and plots use local data.

## Validate and publish

```r
install.packages(c("testthat", "withr", "rsconnect"))
source("scripts/test.R")
source("scripts/manifest.R")
source("scripts/deploy.R")
```

`deploy.R` uses the already-configured `pdez90` account on `connect.posit.cloud`. Credentials remain outside this repository. Only `app.R`, `R/` and `data/` are bundled. Commit a regenerated `manifest.json` whenever runtime dependencies change. GitHub Actions validates the app on pushes and pull requests.

This release is deployed using `rsconnect`. GitHub pushes alone do not republish that deployment. To republish it, run `scripts/deploy.R` from the repository root. The script specifies the existing content ID so a fresh checkout updates this app instead of creating a duplicate.

For GitHub-triggered publishing instead, use Posit Connect Cloud's Publish flow, select `pdez90/Denver_aq_portal`, branch `main`, primary file `app.R`, and enable automatic publishing on push. See [Posit's Shiny deployment guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).

## Reproduce the data

The R app is separate from the supplied Python ingestion pipeline. See [pipeline/README.md](pipeline/README.md) for an offline rebuild from the original archive. The large raw workbook is kept in the release archive instead of Git history. Raw data are not needed to run the app.

Planned extensions include current CCND and Love My Air ingestion, independent weather observations, and explicit data-freshness monitoring. These are not implemented in this release.
