# Hospital Comparison Dashboard

Statistical Programming Paradigms and Workflows (BSPH 140.777)

Deployed Website Link: https://01a26ddc-f976-dffd-8502-697bffe14bcf.share.connect.posit.cloud

An R Shiny dashboard for comparing Maryland hospitals for a specific condition. It uses CMS measures of mortality, readmissions, and complications.

Team: Sankalp Kumar (team leader), Mason Cleveland, Shiyi Zhang, Wanting Shan, Yutong (Benny) Li

## Data sources

- Hospital information: CMS Hospital General Information (names, addresses, hospital type). We added the coordinates with `tidygeocoder`.
- Mortality and complications: CMS Complications and Deaths (9 measures, like death rates for heart attack, heart failure, and pneumonia).
- Readmissions: CMS Unplanned Hospital Visits (8 measures, like readmission rates and hospital return days).

All three come from the CMS Provider Data Catalog API. We only kept Maryland hospitals and dropped 8 psychiatric hospitals, so there are 48 hospitals and 17 measures. This gives 816 hospital-measure records, and 199 of them have no score.

## Repository structure

| Path | What it is |
|---|---|
| `waypoint_data_cleaning.qmd` | Pulls the three CMS datasets from the API, cleans them, and combines them into one Maryland dataset |
| `data/` | The raw CMS CSVs, the combined `waypoint_md.csv`, and `synthetic_hospitals.csv` (fake data we used to build the app before the real data were ready) |
| `data/data-wrangling.qmd` | Adds latitude and longitude for each hospital using the Census and ArcGIS geocoders |
| `attempting_stroke_api.qmd` | Early exploration of the CMS API |
| `waypoint.sqlite` | The SQLite database the app reads from. On the `shiny-app` and `codex_draft` branches |
| `app.R` | The dashboard. On the `shiny-app` branch |
| `manifest.json` | Package list used to deploy the app on Posit Connect Cloud. On the `shiny-app` branch |
| `update_waypoint.R` | Command line script that updates the database with new CMS data. On the `shiny-app` and `codex_draft` branches |
| `build_waypoint_database.py`, `schema.sql` | Builds the SQLite database from `waypoint_md.csv`. On the `codex_draft` branch |
| `proposal.qmd` | Project proposal |
| `Final_Report.qmd`, `Final_Report.pdf` | Final report |
| `figures/` | Figures used in the report |
| `TheMasons_777slides_final.pptx` | Presentation slides |

## Running the dashboard

1. Install the packages:

   ```r
   install.packages(c("shiny", "leaflet", "DBI", "RSQLite"))
   ```

2. Switch to the branch with the app:

   ```bash
   git switch shiny-app
   ```

3. In R, set the working directory to the repository root and run:

   ```r
   shiny::runApp("app.R")
   ```

   Alternatively, open `app.R` in RStudio or Positron and click Run App.

You need an internet connection to run the app, since the map loads from OpenStreetMap.

## Using the dashboard

- Pick a condition and a location. The location can be a state, your current location, or a point on the map.
- In the side panel, set the maximum distance, how many hospitals to show, and whether to pick them by best score or by distance.
- Hospitals show up as numbered pins colored by their overall score (0 to 100, higher is better). Mortality counts for 60% of the score and the other measures split the other 40%.
- Click a pin to see the hospital's measures compared to the Maryland average, the distance, an estimated driving time, and a link to directions. If a hospital is missing a measure, the pop-up shows an "Incomplete data" warning.

## Re-running the pipeline (optional)

The cleaned data and the database are already in the repo, so you don't need to do this to run the app. To rebuild everything from scratch:

1. Render `waypoint_data_cleaning.qmd`. This calls the CMS API and needs `httr2`, `dplyr`, `janitor`, `tibble`, and `tidygeocoder`.
2. Build the database from the cleaned data (on the `codex_draft` branch):

   ```bash
   python3 build_waypoint_database.py data/waypoint_md.csv
   ```

To update the database with the newest CMS data, run `update_waypoint.R` from the folder with `waypoint.sqlite`. This needs `DBI`, `RSQLite`, `httr2`, `jsonlite`, and `dplyr`.

```bash
Rscript update_waypoint.R --check   # preview changes without updating
Rscript update_waypoint.R           # check and apply updates
```

The script backs up the database before changing it.

## Limitations

The dashboard only covers Maryland, and the scores are only compared to other Maryland hospitals. It doesn't estimate a person's own risk, and it doesn't account for insurance, specialist availability, or cost. Driving times are estimates based on straight-line distance. A lot of hospitals are missing at least one measure, so their scores only use the measures they report. The 60% mortality weight is our choice, not a standard.

## Acknowledgments

Generative AI tools (Claude, Codex and ChatGPT) were used throughout the project.
