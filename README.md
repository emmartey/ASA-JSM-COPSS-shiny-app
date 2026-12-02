# ASA-JSM-COPSS Shiny Dashboard

An interactive Shiny dashboard for exploring **COPSS award winners** and **JSM event history** in one place.

## Live dashboard

- [Open the dashboard](https://019c8957-13df-51ec-e288-2636dc78243d.share.connect.posit.cloud/)

## App overview

This app provides the following sections:

- **Overview**: onboarding guidance and quick navigation links.
- **Data**: load diagnostics and previews for COPSS/JSM source sheets.
- **COPSS Winners**: filterable winner table, institutional summaries, and Sankey flow.
- **Awardee Spotlight**: selected winner details, video/citation, and OpenAlex publication summaries.
- **Relive JSM Events**: host city summaries, event table, and map.
- **About**: award descriptions from COPSS Sheet3 plus author/repository links.

## Data sources used by the app

The app reads public Google Sheets:

- **COPSS sheet**
  - `Sheet1` + `Sheet2`: winner-level records
  - `Sheet3`: award descriptions (`AwardName`, `AboutAward`, `LearnMoreLink`)
- **JSM sheet**
  - `Sheet1`: event-level records

## Run locally

From the repository root, start R 4.5.2 and restore the locked dependencies:

```r
renv::restore()
shiny::runApp()
```

The project `.Rprofile` activates `renv` on startup. If you started R with `--vanilla`, run `source("renv/activate.R")` first.

## Maintain the data

- The app reads the public sheets without signing in. **Data** reports the status of each sheet. If a read fails, the app uses that session's last successful read or the matching CSV in `data/`. The bundled snapshots were refreshed on December 2, 2026. To refresh them, export each source tab as CSV and replace its matching snapshot.
- Update `jsm_city_geocodes.csv` when adding a host city. Use the same city, state or province, and country spelling as the JSM sheet and include decimal latitude and longitude. The map reads this file without making geocoding requests.
- After checking an awardee's OpenAlex profile against their biographical or institutional record, add it to `data/openalex-awardees.csv` using the awardee name and affiliation as they appear in the source sheet. Alternatively, supply an `AwardeeOpenAlexID` column in the COPSS sheets. For shared awards, use one semicolon-space-delimited ID per awardee in the same order. The Spotlight shows publication data only for awardees with an ID. Set `OPENALEX_API_KEY` in the runtime environment if needed for API access.

## Deploy to Posit Connect Cloud

When deployment files or dependencies change, regenerate the manifest using the restored R library. Install `rsconnect` in your user library if needed.

```r
rsconnect::writeManifest(
  appFiles = c("app.R", "jsm_city_geocodes.csv", list.files("data", full.names = TRUE))
)
```

Push the app files and manifest to the branch connected to Posit Connect Cloud. If automatic publishing is disabled, use **Republish** on the existing content in Connect Cloud.
