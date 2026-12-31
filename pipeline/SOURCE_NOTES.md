# Denver air quality | research release 2026-12-30

## Deploy the dashboard

Only publish the contents of portal/ (also provided as a standalone ZIP). Put app.R, manifest.json and data/ together at the root of a GitHub repository. Sign into https://connect.posit.cloud and choose Publish → Shiny. Select the repository, branch and app.R. Choose whether to publish automatically on push. Review provider redistribution terms and city approval before a public release. Free accounts require public repositories. See https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html

For local use run install.packages("shiny") once in R, then shiny::runApp("portal") from this directory. From the standalone app directory use shiny::runApp("."). Tested with R 4.5.0 and shiny 1.10.0. The manifest was generated with rsconnect. The app has no live data collection, credentials or external database requirement.

## Rebuild the release

Use a working copy. Python 3.12, R and Shiny are needed for the following checks.

    python -m venv .venv
    . .venv/bin/activate
    python -m pip install -r requirements.txt
    python build.py
    sha256sum -c checksums.txt
    Rscript test.R

On macOS use shasum -a 256 -c checksums.txt. The nine CSV files are regenerated offline from raw/. capture.csv ties acquisition times to original file hashes. Preserve it when unzipping. A different snapshot will have different checksums.

To try fresh downloads, copy the project to a new directory without raw/ and run python build.py --fetch. Only missing inputs are downloaded. To refresh just the Denver snapshot move raw/love.json aside in a working copy first. New responses use file modification time as capture time. The live endpoint and HTML forms may change. No scheduler is enabled. Historical dates are deliberately pinned. Inspect revisions and rerun tests before rebuilding the manifest with rsconnect::writeManifest() inside portal/ and publishing. Never sync a partial build.

## Scope and interpretation

* Denver Love My Air partner query, PM2.5 AQI only. Includes different instrument types. The site roster is not a census of schools. LastUpdate is the feed timestamp. A three-hour screen applies at capture and is not proof of current availability.
* CCND https://www.ccnd-air.com/Documents/ Q1 2026. Six stations. On-the-hour H2S rolling and hourly PM2.5. Blank or nonnumeric cells stay missing. March has 743 clock hours after daylight saving. The peer median is a descriptive comparison. Adjacent flagged hours may belong to one episode.
* Suncor https://suncorcems.sensible-edp.com/Historical January 2026 exports. Inventory preserves tags, units, windows and quality. Do not sum rolling series. H25_SO2_E is hourly calculated mass. Verify time zone and hour convention before matching with community readings.
* CDPHE https://www.colorado.gov/airquality/air_toxics_repo.aspx Commerce City 2025 VOCs, benzene only. Inspect README and Qualifier Flags tabs in raw/cdphe.xlsx before analysis. No substitution below detection.
* NOAA HMS daily smoke polygons intersected with the Denver CAMP point longitude −104.987625, latitude 39.751184. A single week illustrates date matching with EPA AirData daily county AQI (08031). Density labels are the union of intersecting plumes across the map day. No inference about ground concentrations or individual exposure. EPA AQI is a county summary, not the CAMP reading. https://aqs.epa.gov/aqsweb/airdata/download_files.html

## Next release for city staff

1. Confirm site ownership, instrument class, calibration, relocation dates, permitted use and valid reporting cadence with each steward. Archive timestamped immutable snapshots and monitor ingestion failures separately from instrument outages.
2. Add CDPHE hourly regulatory and meteorological observations. Store UTC interval bounds and original local labels. Resolve CEMS interval conventions before time joins. Do not duplicate CDPHE monitors mirrored in Love My Air. Add a neighborhood map with a record of monitoring gaps.
3. Pilot an analyst queue with affected stations, start/end, matched background, wind, confidence, owner, due date and resolution. Check false positives against known outages and field logs. Publish aggregate response times and follow-up outcomes. Route official health messaging through existing public channels.
4. Evaluate TEMPO NO2 columns separately from surface concentrations. Add nighttime flare detections only after access and reuse review. Never link a facility to an episode on timing alone.
