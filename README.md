# wr-applications

Shiny app mapping **active New and Change water right applications** from WA Ecology's
Water Rights Tracking System (WRTS). Data refreshes every Monday morning via GitHub
Actions; Posit Connect Cloud republishes from each new commit.

## Folder layout

```
wr-applications/                      <- RStudio project folder = GitHub repo
├── app.R                             the Shiny app                    (deploy)
├── manifest.json                     made by rsconnect, step 4         (deploy)
├── data/
│   ├── applications.rds              made by the pipeline             (deploy)
│   └── boundaries.rds                made by the pipeline             (deploy)
├── pipeline/
│   ├── run_pipeline.R                runs the four steps below in order
│   ├── fetch_wrts_export.R           1. query WRTS + download .xlsx  -> pipeline/raw/
│   ├── geocode_records.R             2. PLSS -> lon/lat (cached)     -> pipeline/work/
│   ├── hybrid_locations.R            3. Ecology place of use vs TRS  -> pipeline/work/
│   ├── prepare_app_data.R            4. build data/*.rds
│   └── cache/
│       ├── section_bbox_cache.csv    PLSS section cache (copied from permit-events)
│       └── pou_points_cache.csv      last good Ecology place-of-use points (step 3)
├── .github/workflows/refresh-data.yml   weekly schedule (Mon 14:47 UTC)
├── .gitignore                        keeps raw/, work/, .Renviron out of GitHub
└── wr-applications.Rproj
```

## One-time setup

1. **Create the repo** `jeffmarti/wr-applications` on GitHub (empty, no README),
   then clone it in RStudio (File > New Project > Version Control > Git).
2. **Copy these files** into the project folder, keeping the folder layout above.
   `.github` and `.gitignore` start with a dot, so they are hidden in Finder/Explorer;
   check they copied.
3. **Build the data once locally** (RStudio console, project open):
   ```r
   source("pipeline/run_pipeline.R")
   ```
   Read the summaries it prints, especially the **APP DATA SUMMARY**. Then run the app
   with the **Run App** button and look it over.
4. **Write the manifest** Connect Cloud needs (same as permit-events):
   ```r
   rsconnect::writeManifest(appFiles = c("app.R", "data/applications.rds",
                                         "data/boundaries.rds"))
   ```
5. **Commit and push** everything (Git pane > Commit > Push).
6. **Publish on Posit Connect Cloud** from the GitHub repo (branch `main`,
   primary file `app.R`) with "republish on push" turned on. Add `CARTO_API_KEY` in the
   **Variables** section of the app's settings.
7. **Test the workflow**: GitHub > Actions > "Refresh application data" > Run workflow.

## Locations (step 3)

Each application gets one point. The TRS in WRTS is the **point of diversion /
withdrawal**, so that centroid is the starting point. Where Ecology has mapped the
place of use (Water Resources Map Service, layer 197, joined by WR Doc ID), a point
inside it is used instead **only if** the place of use is 640 acres or smaller and the
TRS point is within 1 mile of it. Applications whose TRS can't be geocoded are placed
inside their mapped place of use. Thresholds are in the SETTINGS of
`pipeline/hybrid_locations.R`; `hybrid_app_locations.R` (project root) is the
stand-alone version used to evaluate the approach, with QGIS outputs.

Ecology moves its Water Resources Map Service between two addresses as the web map
is improved, and only one is live at a time (`.../WR/Ecology_Water_Resources_Map_Service/MapServer`
or `.../WR/Water_Resources_Map_Service/MapServer`). Step 3 tries both and finds the
parent place-of-use layer **by name** (`All_POUs_Active_Joined_ProductionVersion`,
layer 197 as of 12/2/2026), so neither an address change nor a new layer number
needs a code change. The address used is printed in the LOCATION SUMMARY and linked
from the app's About tab. If Ecology ever renames the layer, or adds a third address,
update `POU_LAYER_NAME` / `POU_SERVICES` in SETTINGS.

If Ecology's map service is down, step 3 uses the last good place-of-use points from
`pipeline/cache/pou_points_cache.csv` (or TRS points only if there is no cache). It
never stops the pipeline. The app's sidebar says when that happened.

## Weekly routine

Nothing, unless the Monday run fails (GitHub emails you).

> ### ⚠️ BEFORE YOU TOUCH ANYTHING LOCALLY: FETCH AND PULL FIRST
>
> GitHub Actions commits a new `data/applications.rds` (and
> `pipeline/cache/pou_points_cache.csv`) **every Monday**. If you edit or run the
> pipeline on an out-of-date copy, Git will report a merge conflict on
> `applications.rds`, because binary files can't be merged.
>
> 1. In GitHub Desktop: click **Fetch origin**, then **Pull origin**
>    (or `git pull` in a terminal).
> 2. *Then* edit code or run `source("pipeline/run_pipeline.R")`.
> 3. Commit and push.
>
> **If a conflict appears anyway** on `data/applications.rds`: the safe choice is
> **"origin/main"** (GitHub's copy, from the latest Monday run). Finish the merge,
> then rerun `source("pipeline/run_pipeline.R")` so the data is rebuilt with your
> local code, and commit and push again. (Choosing **"main"** is fine only when you
> know both copies come from the same Monday's data, e.g. you rebuilt locally after
> changing `prepare_app_data.R` and no Monday run has happened since.)
