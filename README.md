# Denver Air Quality Observatory

An R Shiny portal for observations in Denver and nearby Commerce City. [Open the deployed app](https://01a2c9f5-6804-f9f1-7373-3652f8f572c8.share.connect.posit.cloud/).

**Sole contributor and maintainer: Dr Priyanka deSouza, University of Colorado Denver.** Public contact: [priyanka.desouza@ucdenver.edu](mailto:priyanka.desouza@ucdenver.edu). Data providers retain attribution for their measurements and model products. This independent research resource is not an official City of Denver service.

## Navigation and analyses

Overview highlights findings; five other sections organize tasks; networks are selected within them.

- **Overview:** network-aware findings and a multi-monitor time-series chart open episode/wind, multipollutant and all-site comparisons. Separate network and pollutant selectors include Love My Air, all ten CCND pollutant measures, stationary samples, each fenceline network and mobile routes. Direct buttons open mobile comparisons, ground versus NCAR and Colorado rules. A permanent historical-data notice links to AirNow.
- **Explore:** coverage mode shows all loaded ambient locations for the selected dates; measurement mode filters to one pollutant and unit and colors recorded-value means. Small sets of sites are zoomed to fit with clustering disabled. Networks without matching data are disabled until dates/parameters change. Neutral cluster badges count locations/cells, not concentrations or AQI. Select a pollutant and a marker (or searchable location) to see its native time series or daily summaries, download the records, and open the selected site in Compare. Mobile route and stationary laboratory detail views are available through the same section selector.
- **Compare:** a shared site selector supports CCND, Love My Air and all three facility fencelines, plus CDPHE stationary samples. It matches dates and native intervals. Different pollutants or units are allowed with an exploratory warning, separate time-series panels, and fully labeled scatter axes; subtraction and the 1:1 line are restricted to matching pollutant/unit pairs. Hourly matching uses UTC; daily matching uses reporting dates. Maps, distances, nearest compatible sites, matched time series, Pearson/Spearman correlations and residuals accompany downloads. CCND–fenceline H2S comparisons now have Q1 2026 overlap. Daily fenceline medians include detected values only: their selection bias and different sensitivities prevent ranking facility impacts.
- **Events:** custom dates, last 7/30 calendar days, latest available week/day; 90th/95th/99th percentiles, mean + k SD, median + k scaled MAD, health references and a user threshold. Statistical background is either the site's preceding history or its difference from a compatible reference site. Baseline dates exclude the screen period, minimum counts/dates are enforced, and missing/censored or insufficient data remain unassessed. Contiguous flagged points form episodes. Smoke and regulatory exceptional events are a separate view within Events.
- **Facilities:** visible facility choices include Suncor, Phillips 66, Sinclair/Holly and Cherokee power station. Selecting Cherokee in a concentration/emissions view opens stack emissions / CEMS; map and document views retain their context. Suncor H-25 January 2026 and Cherokee EPA facility 469, units 4/5/6, 2025 unit-hours are loaded. Cherokee retains Part 75 calculated/substitute indicators; it is not an archive of only direct CEMS measurements. No Phillips 66 or Holly stack series, or Cherokee fenceline series, has been loaded; this is explicitly a data gap.
- **Data & methods:** coverage, downloads, source catalogs, quality information and NCAR product links. Priyanka remains the sole contributor/maintainer; data providers retain attribution.

Ground-versus-NCAR is within **Compare**. The imported NCAR CONUS-AQ 12 km surface dry PM2.5 covers March 25–31, 2026; all six CCND sites share one cell. It retains valid/run times, lead hours, units, matched coverage, bias, MAE and RMSE. Love My Air's public history is provider AQI/NowCast, not mass concentration: it can be compared exploratorily with other fixed-site series when dates overlap, but is not inverted to µg/m³ or paired directly with the NCAR field. The UI explains pollutant/date/unit limitations for other networks. The 4 km Colorado model product is not imported.

Health screening uses a **daily PM2.5 reference of 35 µg/m³** with at least 18 hourly values, or **provider PM2.5 AQI >100** on its native labels. Neither determines regulatory attainment or personal exposure. EPA's PM2.5 daily standard uses a three-year average of annual 98th-percentile concentrations at eligible monitors; its annual 9 µg/m³ benchmark does not apply to individual spikes. Averaged AQI is not assigned a health category. CCND H2S also supports the OEHHA acute 42 µg/m³ REL (about 30.1 ppb at the stated 25°C/1 atm reference conversion) and California’s 30 ppb one-hour standard. Chronic, 8-hour, 30-minute, and detected-only daily summaries are not passed through an incompatible screen. [EPA NAAQS](https://www.epa.gov/criteria-air-pollutants/naaqs-table); [AirNow categories](https://www.airnow.gov/aqi/aqi-basics/).

Statistical k-SD/MAD flags are not proof of a plume or local-source contribution. Background can vary with hour, weather and season; pollution distributions are skewed and autocorrelated. Wind-sector analysis, upwind references, instrument QA, sustained episodes and meteorological normalization are appropriate next extensions, but are not implemented source attribution.

## Automatic findings and archive counts

**Overview** recomputes the latest available 7 or 30 days separately for each hourly network. Each site's 95th-percentile threshold uses a selected 30-, 60- or 90-day preceding window, requiring 72 valid readings across three dates. The sensitivity table shows requested versus actually observed baseline dates; longer requested windows may contain partial history. The page reports episodes, exact-UTC coincidences at multiple sites and across pollutants at one site, fixed-peer median departures, and gaps between imported readings. It ranks episode peaks only within a selected network/pollutant/unit group. Opening an episode retains its analysis window and selected baseline settings in Events. Station-specific episodes and consecutive multistation elevation windows are reported separately; neither count is asserted to represent independent atmospheric events. A 95th-percentile screen has roughly 5% expected exceedances under a stable representative distribution, not a 5% event probability or false-alarm rate. Multiple comparisons, ties and autocorrelation are explicitly discussed. Findings and hourly high-reading episode displays default to America/Denver with UTC available; matching keys and UTC downloads are preserved. Readings and settings can be downloaded.

Insufficient baselines remain **not assessed**, including the current Love My Air latest-week screen. Fenceline censored daily summaries, intermittent stationary samples and mobile measurements are not forced into an hourly event screen. Facility notification matching is not assessed because no notification archive is loaded. Gaps are not confirmed outages. Shared patterns and peer differences are exploratory and do not identify sources or quantify a regional contribution.

The homepage metrics are derived from `master_daily.rds`: 5,171,601 source pollutant records, 2,953 distinct rounded mobile geographic cells, 55 fixed/fenceline locations (not deduplicated for colocation), and five monitoring categories. The earlier 5,753 mobile count represents route/instrument cells, including repeated coordinates. The fenceline audit reconciles 2,901,807 source records into 40,664 detected numeric values (1.40%), 2,798,854 below detection (96.45%), and 62,289 missing/other flags (2.15%). Non-detects are retained in coverage, not changed to zero. Data & methods shows this breakdown and a daily/path download.

Mobile route coverage additionally reports distinct sampling dates, rounded cells revisited on different dates and observed fixed-MST hour bins, after pollutant and GPS screening. Fenceline detection frequency is visible alongside the concentration plot, with classified-record and missing-record denominators distinguished.

The About section includes the maintainer’s professional name, university affiliation, public email, citation guidance and an English quick-start guide. Spanish content is deferred at the maintainer’s request. Demographic and cumulative-burden layers, neighborhood monitoring-equity rankings, new satellite imports and notification archives remain future work; this update focuses on interpreting existing datasets.

## Facility evidence, health references and rules

The Overview landing page provides computed findings for the selected network and measurement, an overlay or same-scale panel chart, and investigation links. Explore provides six question shortcuts; expandable help and the About section explain the sections and common terms. Facilities opens on its map and nearby monitors, with direct buttons for enforcement, permits and air toxics rules. The Compare with selector accepts any nearby fixed-site pollutant; different pollutants or units display an exploratory warning and retain separate scales when opened in Compare. Both selected series and dates carry into that view.

Facilities → **Map, plans and nearby measurements** links an EPA registry-point map to a nearby fixed-site time series and carries its selected dates into Compare or Events. Layouts link to Suncor's Q1 2026 report and the Phillips 66 / Holly monitoring plans. A current Cherokee site plan is not loaded; its EPA reference location and CEMS remain available. Coordinates do not represent verified facility boundaries or individual stacks.

**Permits and annual emissions** identifies permit numbers and selected documented control requirements; it keeps TRI annual reported air-release totals separate from permitted limits, stack measurements and ambient concentrations. ECHO returns only the East Plant TRI history for Suncor in this capture, explicitly labeled as partial. **Compliance and enforcement** shows program-specific statuses, windows, formal actions and primary-source context. Cherokee's 2024 coal-ash settlement is a groundwater/waste matter linked to its separate CACJ registry. Penalties repeated across linked case/source IDs are not summed.

Data & methods → **Health references and standards** contains 40 curated entries from OEHHA, EPA NAAQS, EPA IRIS, California CARB, Texas TCEQ and AirNow. Each retains published units, duration, purpose, source and review date. RELs/RfCs are noncancer references, not cancer risk thresholds. In Events, compatibility checks block applying chronic/30-minute/8-hour references to hourly or detected-only daily summaries. The reference catalogue is generated by `python scripts/build_health_references.py` from explicitly transcribed primary-source values.

Data & methods → **Colorado air toxics and rulemaking** distinguishes HB21-1189, HB22-1244, adopted Regulation 24/30 revisions and refinery proposals. The reviewed CDPHE outreach notice lists a tentative May 2027 hearing; final hearing and participation deadlines are not asserted without an official notice. Earlier outreach dates are labeled as past.

Facilities → **Satellite thermal evidence** searches all four facility reference points against a saved NASA FIRMS NOAA-20/21 VIIRS and Landsat active-fire snapshot. The national source files cover December 23–30, 2026. Two detections occur in the stored Denver bounding box; none are within 5 km of these facility points. This is not proof of no flaring: clear-sky overpass coverage is not loaded. No point is classified as a confirmed flare. Sentinel imagery is linked for inspection, not classified; licensed EOG Nightfire data are not connected. `python scripts/build_satellite.py` explicitly refreshes the public 7-day snapshot and records source hashes and date bounds; it is not an automatic feed. Review any new snapshot before deploying it.

EPA DFR responses are saved under `data/echo/` with URL/hash provenance in `data/facility_record_sources.csv`. Missing program records and missing inventory years remain unknown. Current records can be reviewed through the linked agency pages.

## Coverage and limits

| Dataset | Bundled coverage |
|---|---|
| Love My Air | One 28-site network with 4,405 public graph records (3,552 screened numeric); original snapshot retained for quality review only; per-site dates vary, latest valid histories reach December 30, 2026 |
| CCND | Six stations; January–March 2026; Ten pollutant measures, including PM2.5, H2S, BTEX, CO, NO2, SO2 and total VOCs; timing and coverage differ by pollutant |
| Suncor CEMS | January 2026; 744 H-25 hourly SO₂ records |
| CDPHE mobile | 693,400 records across 42 route/instrument deployments, January 8–June 9, 2026 |
| CDPHE stationary | 9,232 parameter records at two sites in 2025 |
| Facility fencelines | 10,325 daily path/parameter summaries, January–March and July–September 2026; Q2 not loaded |
| Cherokee emissions | 26,280 unit-hour rows, units 4/5/6, calendar 2025; missing numeric mass retained |
| NCAR WRF-Chem | Surface PM₂.₅, March 25–31, 2026 local dates; 168 valid hourly timestamps; one 12 km cell |
| NOAA HMS | August 4–10, 2025, overlap at Denver CAMP |
| EPA AirData | Denver County daily AQI, 2023–2025 |
| Exceptional-event register | 16 monitor-days from the EPA letter of July 11, 2018 |

**The app analyzes saved snapshots when opened or filtered. It does not poll providers, monitor in the background, or send email, SMS or push alerts.** Calendar-week searches may have no coverage. Shared patterns within CCND do not quantify a citywide regional contribution. A statistical flag, overhead smoke and an EPA-concurred exceptional event are different things. Correlations/residuals cannot identify a pollution source. Instrument response, siting, weather and clock/averaging conventions need consideration. Model-minus-observation residuals would include both model and measurement error.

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

Tests cover startup, Overview and task navigation, multi-network comparisons, unit incompatibilities, overlapping dates, baseline isolation, SD/MAD/percentile calculations, health averaging requirements, censored/unknown results, episode grouping, and facility views. GitHub Actions runs them on pushes and pull requests.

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
Rscript scripts/build_fenceline.R pipeline/fenceline_raw 1
Rscript scripts/build_lma_history.R
Rscript scripts/build_cems.R
Rscript scripts/build_ccnd_benzene.R
Rscript scripts/build_observations.R
Rscript scripts/build_master.R
Rscript scripts/build_ncar.R
```

The CDPHE and fenceline scripts download missing inputs to ignored raw caches and reject files whose SHA-256 differs from the pinned source manifests. An optional first argument selects an existing raw directory. Revisions require deliberate review, not silent replacement. File modification timestamps are acquisition-time fallbacks, not independent proof of retrieval. The CCND metadata snapshot is saved under `pipeline/metadata/`; present-day coordinates do not verify historical station relocations. The CDPHE repository catalog is a saved link inventory, not a claim that every file was imported. The exceptional-event CSV is manually transcribed from its linked EPA decision letter.

Raw files are unnecessary to run the portal. Downloaded public source packets can be revised or removed upstream; their manifests preserve the expected hashes.

The NCAR builder uses OPeNDAP for grid metadata and small public NCSS NetCDF subsets for hourly values, with two concurrent readers and retry/backoff for provider rate limits. It does not require a login for this public service. Arguments are raw-cache directory, start local date and end local date (defaults: March 25–31, 2026). The `ncar_sources` SHA-256 values identify exact downloaded subsets; server-generated history timestamps can change a subset file's hash without changing its numbers. The full upstream NetCDF files are not downloaded or hashed. NCAR/UCAR model attribution and the GDEX dataset citation remain linked in the app.


Love My Air appears once in Explore, Compare and Events, using the same graph history. The initial site-list snapshot is retained for provenance and quality review only: every usable snapshot site-hour is already represented in the history. It is not counted again in map summaries. The map builder checks this coverage and stops if future inputs introduce an uncovered usable snapshot hour. Reporting dates use America/Denver consistently.

The Love My Air builder archives the public parameter-detail responses and preserves provider AQI/NowCast labels and original negative sentinels. Screening removes negative, missing and offline-color graph values; the feed does not provide complete historic calibration or QA flags. Current site status is not projected backward. Some sites have stale history or no numeric records. Full historical PM2.5 concentrations must be obtained separately from the provider for NCAR comparison.

The Cherokee builder downloads the public EPA Colorado 2025 hourly bulk CSV, then retains facility 469 with all unit-level source columns and indicators. The source hash covers the full state file. Local standard reporting time is MST (UTC−07); missing emissions are not filled with zero. The original full file is unnecessary to run the app.

`build_observations.R` makes fixed-site series with explicit native intervals and methods. Same-site/time stationary replicate samples are reduced to their screened mean, with counts retained; original sample rows remain available in the stationary download. Statistical event screens exclude fenceline days containing censored observations rather than treat a detected-only median as an unbiased background. Shared comparison displays those medians with censoring counts for exploratory review. Mobile route points are not assigned fixed-site temporal correlations or health categories.

## Comparing patterns and candidate episodes

**Compare** exposes four modes directly: two sites / pollutants, all-site shared patterns, mobile comparisons, and ground versus NCAR. Fenceline comparisons automatically use daily matching. The CCND–Suncor shortcut selects first-quarter H2S with compatible units. Larger, darker markers and path-specific shapes make sparse fenceline detections visible; a path selector isolates overlapping paths.

The all-site view computes every compatible fixed-site pair, with Pearson or Spearman correlation, pair counts, distances and median absolute differences. An optional first-difference view uses only consecutive UTC hours or reporting dates, never changes across gaps. A site's shared-background proxy is the simultaneous median of its other selected peers, with at least three peers and 100% peer availability by default. Reduced availability is optional and explicitly changes the peer composition. Signed departures remain in the original units. These descriptive quantities are not physical source fractions or an identified regional/local emissions decomposition. Censored fenceline days are withheld from this analysis; mobile routes are not treated as fixed sites. Geographic appropriateness, instrument calibration, averaging methods and repeated optical paths must be reviewed when choosing peers.

**Events → Timing & wind** shows assessed-denominator event rates by local hour, weekday, date, wind direction and wind speed. Hourly times are converted from UTC to America/Denver for civil-time patterns; daily source dates do not support hourly patterns. Routine airport METAR reports from DEN, BJC and APA are archived from the Iowa Environmental Mesonet, covering the available 2026 records through December 30. Wind matches use the nearest report within ±30 minutes; original report times, offsets, station distance and missing values are retained. Direction is meteorological wind FROM true north. Calm <0.5 m/s and unknown/variable direction are separate from directional samples. Direction bins are 22.5°; speed bins are 0.5–<2, 2–<4, 4–<6 and ≥6 m/s. Rates are withheld below the selected denominator minimum (default five). Airport wind is contextual and may not represent conditions at a monitor or resolve an urban plume. No wind rose is constructed from daily fenceline summaries. Most loaded mobile meteorology carries QW; it is not substituted as fixed-site wind.

**Events → Multiple pollutants** independently screens every imported pollutant at the chosen fixed site against its own preceding percentile baseline, then shows simultaneous flags at exact common timestamps/reporting dates. Unknown and censored values remain unassessed. Separate baseline controls and thresholds are shown. Different pollutant units are never summed. Co-occurrence can identify candidate episodes but does not prove a plume or common source. A link from the all-site departure view opens Events around a candidate time for follow-up.

The NCAR view now includes all six CCND station observations against the single loaded 12 km cell and an all-station download. Hourly model values are common across sites. Daily modeled means can differ because each station is paired on its own available hours; they are plotted separately and identified as matched-hour means.

Reproduce the wind archive with `Rscript scripts/build_wind.R [raw-cache-directory]`. `data/wind_sources.csv` pins the original response SHA-256 and URL. The original timezone, speed in knots and direction columns are preserved in `data/wind.rds` alongside parsed UTC and m/s. [IEM archive documentation](https://mesonet.agron.iastate.edu/request/download.phtml?network=CO_ASOS) and [EPA collocation guidance](https://www.epa.gov/air-sensor-toolbox/air-sensor-collocation) explain relevant provenance and measurement limitations.

## CCND local wind and cross-pollutant exploration

The original Q1 2026 CCND workbook includes one-minute `WS` (MPH) and `WD` (degrees) sheets for all six stations. Earlier imports skipped these sheets. `Rscript scripts/build_ccnd_wind.R /path/to/ccnd.xlsx` verifies the original workbook SHA-256, parses MST/MDT using America/Denver and rejects duplicate/invalid clock labels. Source -1, blank and nonnumeric cells stay missing. `data/ccnd_wind_sources.csv` preserves provenance.

CCND event analyses default to the selected site's own wind, including coincident-pollutant event rows. Each UTC hourly label summarizes the preceding 60 minutes (left inclusive, right exclusive). Scalar speed requires 45 valid minutes; circular direction requires 45 valid speed/direction pairs and speed-weighted resultant >=0.2. Calm mean speeds <0.5 m/s and variable directions are omitted from directional bins. The loaded archive has 2,159 summary labels per station. Wind-quality counts, resultant, time window and source are downloadable. Missing local wind is not filled from airports. Airport stations remain selectable, and are the automatic choice for other networks.

The [CCND QAPP](https://www.ccnd-air.com/lib/files/Suncor%20Quality%20Assurance%20Project%20Plan%20017ET-008224-PP-3%20Final%203.5.24.pdf) specifies magnetic-north alignment; the workbook only labels direction as degrees. Preserve the provider reference, with no declination correction, and do not imply equivalence to true-north METAR directions. A wind summary before a reported label does not resolve differing pollutant block/rolling windows or inlet delays. These are descriptive associations, not source attribution.

Two-site cross-pollutant correlations retain each series' original units. AQI is never inverted to concentration. Different pollutant/unit pairs get separate scales and no arithmetic difference, identity line or equivalence claim. All-site regional/local decomposition still requires one pollutant and unit because it subtracts a peer median.


## Network access and CCND benzene

Overview now uses the same network/measurement, period, baseline and display-clock controls for its cards, monitor chart and detailed findings. Love My Air measurements remain plotted even when preceding history is insufficient for percentile screening. The map offers explicit Love My Air AQI and CCND concentration buttons and explains filtered-out networks and unchecked layers. AQI is never inverted into concentration. Compare opens on All sites, with overlaid time series or separate panels on one scale before pair correlations; absent hourly/daily labels break plotted lines. Events links directly to the same pollutant's multistation comparison.

The existing, checksum-verified CCND Q1 2026 workbook contains benzene; the earlier importer omitted it. `Rscript scripts/build_ccnd_benzene.R` now imports the `Benzene-1hr` station-specific timestamp/value columns, deriving station names from the sheet header rather than metadata row order. It preserves 74,789 original report records and their timestamps in `ccnd_benzene_native.rds`. Blank, nonnumeric and negative values stay missing; nonexistent spring DST times are retained with a clock flag and excluded from aligned summaries. The source manifest records the original workbook hash and processing method. See [CCND documents](https://www.ccnd-air.com/Documents/).

Benzene reports are asynchronous, generally about ten minutes apart, and already represent one-hour rolling products. For the shared analysis, reports in each UTC clock hour `[label, label + 1 hour)` are averaged only with at least four valid reports spanning 30 minutes. This portal completeness rule is not a regulatory averaging method. The output retains report counts and temporal spans; the label marks the bin start. It is not an independent hourly block concentration or precisely simultaneous with H2S/PM2.5 windows. Map daily summaries use screened native reports; analytical charts use the hourly summaries. Both native and hourly downloads are available on Overview. No missing periods or nondetects are filled. All seven remaining pollutant measures are now imported by `scripts/build_ccnd_remaining.R`.


### Complete CCND inventory and mobile comparisons (December 31, 2026)

The pinned Q1 community-sensor workbook supplies ten pollutant measures at six sites: PM2.5, hydrogen sulfide, benzene, carbon monoxide, nitrogen dioxide, sulfur dioxide, total VOCs, toluene, ethylbenzene and xylenes. Wind speed/direction remain separate meteorological data. Separate canister/mobile reports on the provider website are additional collections, not part of this import. Total VOCs is an aggregate instrument measure, not interchangeable with a sum of named compounds.

Run `Rscript scripts/build_ccnd_remaining.R` before `build_observations.R` and `build_master.R`. The importer checks the workbook hash, source units and station headers. Original timestamp reports are saved per compound. UTC clock-hour means require at least 45 valid minute reports for NO2/SO2, nine five-minute reports for CO/tVOC, or four approximately ten-minute BTEX reports, spanning at least 30 minutes. These portal completeness rules are not regulatory averaging methods. Existing PM2.5/H2S/benzene methods remain unchanged. Missing values, negative values and nonexistent local DST clocks are excluded without interpolation. Downloads and `ccnd_pollutant_import.csv` retain coverage counts; source provenance is in `ccnd_remaining_sources.csv`.

Two-site comparisons now provide separate network, pollutant/unit and station controls on both sides. Mobile comparisons support different gases measured on the same trips or a mobile route against any fixed network. Mobile-to-mobile bins use jointly valid source records; instrument platforms are kept separate. Five-minute bins require three paired reports. Fixed hourly comparisons require ten mobile reports spanning ten minutes per UTC hour; daily comparisons explicitly describe sampled-visit means, not 24-hour exposure. A distance filter limits mobile positions around a chosen fixed site. Correlations require 24 paired bins or seven daily dates, with the original autocorrelation and moving-location limitations stated. The Q1 mobile workbooks are now imported alongside Q2, allowing actual overlap with CCND and first-quarter fenceline dates. Use shared archive dates, then inspect matched counts; no artificial pairs are created. The source GPS flag SX excludes non-ambient headquarters measurements. Quarterly detection limits remain separate, and Q1 EMU HCN carries CDPHE’s stated 24–44% potential high-bias warning without a numerical correction. Run `scripts/build_cdphe_q1.R` after the existing Q2 build script and before rebuilding the master map. Love My Air remains AQI, and the NCAR import remains surface PM2.5 mass concentration for March 25–31, 2026.
