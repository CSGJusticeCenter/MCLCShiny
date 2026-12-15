# MCLCShiny

Public Shiny dashboard from the CSG Justice Center, "Supervision Violations and Their Impact on Incarceration" (SVII). It shows how many people enter or stay in state prison because of probation and parole violations, by state, 2018-2023. MCLC ("More Community Less Confinement") is the 2021 name, which survives in the repo name and the app URL.

`README.md` covers project history, SharePoint links and the release process. `docs/gen_documentation.qmd` covers data definitions and state-by-state decisions. Read it before changing a calculation in `prep/`.

## Current Work

- Small fixes and one-off data exports
- Refactoring the app and pipeline
- Moving off shinyapps.io, to Posit Connect Cloud or another host (undecided)

## Architecture

The repo has two halves that meet only at `app/data/`.

```
SharePoint ──> prep/ ──> app/data/*.rds, app/data/plots/*.png ──> app/
```

- `prep/` needs SharePoint and the internal `csgjcr` package. It computes every number and builds every chart.
- `app/` reads committed files with paths relative to `app/`. It needs neither SharePoint nor `csgjcr`. Keep it that way, because it is what makes the app portable.
- A change to a number, a state note or a chart's look belongs in `prep/`, followed by a rebuild. Table styling, layout and inputs belong in `app/`.

### App

`global.R` sources `colors.R`, `dataframes.R` (loads every RDS file into a global) and `functions.R`. There are no Shiny modules. All outputs sit in `server.R`.

| Tab | Inputs | Content |
|---|---|---|
| `nationaltrends` | `data_map`, `adm_or_pop_map`, `year_map` | Hex map, state table |
| `statedashboard` | `state_report`, `adm_pop_report`, `demo_groupcat` | Overview, Parole, Probation, Demographics |

- Charts are prebuilt highcharter objects in nested lists, such as `natl_hex_lst[[type]][[years]][[metric]]`. The server only looks them up.
- Download buttons serve prebuilt PNGs. `server.R` pastes the filename together from inputs, and it must match the `filename` built in `prep/3a_highchart_fnc.R`.
- `missingness_sentences` decides whether a bar chart shows. `NA` means show the chart. Text replaces the chart and hides its download button.
- `bindCache()` keys contain only inputs, not a data version. A cache that outlives a deploy would serve old data.

### Prep

`prep/0_shiny_prep.R` is the runner. Run it section by section from the repo root. Each script section writes a log to `logs/`.

| Script | Reads | Writes | Time |
|---|---|---|---|
| `2a_import_survey.R` | `svii_main.rds` on SharePoint | `prep/svii.rds`, `prep/svii_agg.rds`, count tables in `app/data/` | ~2 min with 2b |
| `2b_import_text.R` | Survey notes workbook | `formatted_notes`, `missingness_sentences` | |
| `2c_import_demo.R` | `prep/svii.rds`, Census, BJS | `prep/svii_demo.rds`, `svii_demo_*` in `app/data/` | ~2 min |
| `3a_highchart_fnc.R` | `app/data/`, `prep/svii_agg.rds`, hex map from GitHub | Nothing. Defines chart functions, sourced before 3b, 3c and 3d | |
| `3b_highchart_create.R` | 3a objects | Chart lists in `app/data/` | ~2 min |
| `3c_highchart_html.R` | 3a objects | `temp/*.html` | 45 min to 3 hr |
| `3d_highchart_png.R` | `temp/*.html` | `app/data/plots/*.png`, through Chrome | ~30 min |

- `svii_main.rds` comes from a separate repo, `CSGJusticeCenter/50_state_revocations`. Fix errors in a state's raw counts there.
- `prep/box/ROOT.R` holds the SharePoint folder name, which differs by user. `CSG_SP_PATH` and `GITHUB_PAT` go in `.Renviron`.
- Create `temp/` at the repo root before running 3c. Git does not track it.
- To rebuild PNGs for a few states, set `these_states` in the 3c section of the runner.
- The PNG copy to SharePoint in `save_hchtml_to_png()` does not overwrite existing files, so SharePoint PNGs can be older than the repo's.

## Guardrails

- **Ask before running any prep script or export.** 2a, 2b, 2c and 3b overwrite shared SharePoint files because each sets `save_RDS_to_sharepoint <- TRUE` at the top. The docs render, 3d and `docs/pull_rri_data.R` also write there, with no switch. After editing prep code, say which steps need a rerun.
- **Ask before deploying.** `mclc_comms` on shinyapps.io is the live public app, embedded on the CSG projects site.
- Branch from `trunk` and open a PR into `trunk`. The README's `develop` branch no longer exists.

## Commands

```r
renv::restore()        # csgjcr is not in the lockfile; install it separately for prep
shiny::runApp("app")   # from the repo root
```

- Use R 4.5.x, which matches `renv.lock`. On R 4.6, `renv::restore()` fails because some locked versions (`Matrix` 1.7-0, `base64enc` 0.1-3) no longer compile.
- Install `csgjcr` with `renv::install("CSGJusticeCenter/csgjcr")`, which needs `GITHUB_PAT`.

There are no tests, linter or CI. Check an app change by running the app. Cover both admissions and population, and include a state with a missing-data sentence.

## Domain Terms

- **Type**: Admissions (entered prison during the year) or Population (in prison).
- **Metric**: total, or violations split by supervision type (parole, probation) and by reason (technical, new offense).
- **`metric_abbr`**: type prefix plus metric, so `a tech par` is admissions for technical parole violations.
- **RRI**: relative rate index, a group's rate divided by the White rate or the Female rate.

## Demographic Calculations

These live in `prep/2c_import_demo.R` and cover 2022 and 2023 only.

- `n` is the sum of both years. `rate` uses `n / 2`, and `n_avg` in `docs/pull_rri_data.R` is the same `n / 2`.
- `flag` records which years have data: 1 both, 2 only 2022, 3 only 2023, 4 neither. `n` holds a single year for flags 2 and 3, but is still halved.
- Halving treats the missing year as zero. `docs/gen_documentation.qmd` documents that choice for small groups. It is wrong where a whole year is missing (see Known Issues).
- Total prison metrics compare with Census adults. Parole and probation metrics compare with BJS supervision counts.
- When over 15% of the comparison group is unknown, `comp_to_pop_perc` is blank, but `rri` is not.

## Known Issues

### Halved averages for single-year states (to fix)

`rate` in `prep/2c_import_demo.R` and `n_avg` in `docs/pull_rri_data.R` divide by 2 even when a state reported only one year. Both come out at half their true value. Kentucky reported 12,430 male admissions in 2022, and the export shows 6,215.

| State | Affected | Year reported |
|---|---|---|
| Kentucky, Ohio | Total admissions by sex, total population by sex and race/ethnicity | 2022 |
| North Carolina | Total admissions by sex | 2023 |

- `rri` is correct, because both groups in the ratio are halved.
- **Fix:** in 2c, count the years with any data within each state, `metric_abbr` and `group_cat`. Save that count in `svii_demo` and divide by it in both scripts. A check on the current data changes 28 rows, all in the table above.
- Dividing by each row's own year count would also change the 68 other single-year rows, where the missing year is meant to be zero.
- **After the fix:** rerun 2c, confirm `rri` is unchanged, then rerun the export. Anyone who used the old counts or rates for these states needs the new file.

## Hosting Move

Posit is moving shinyapps.io accounts to Connect Cloud. Accounts that have not moved are migrated automatically on a date set by plan. Recheck the [overview](https://docs.posit.co/shinyapps.io/guide/migration/) and [migration guide](https://docs.posit.co/connect-cloud/user/shinyapps-migration.html) before acting. The facts below are from December 10, 2026.

| shinyapps.io plan | Automatic migration |
|---|---|
| Free | January 28, 2027 |
| Starter, Basic | March 31, 2027 |
| Standard, Professional | June 30, 2027 |

### Connect Cloud

- The migration tool copies the last successful shinyapps.io deploy, not the current git tree.
- Both copies stay live in Preview. Finalize redirects the old URL, archives the old app and cannot be undone. **Ask before finalizing.**
- Keep the archived app after finalizing, because deleting it removes the redirect.
- `dataui` will fail to install unless the Connect Cloud account has the GitHub App linked.
- Later deploys still go to shinyapps.io until repointed with `rsconnect::migrateToConnectCloud()`, which needs rsconnect 1.11.0 or newer. The lockfile has 1.3.4.
- The docs do not cover embeds on other sites. Test the CSG site embed during Preview.

### Any Host

- Deploys are manual, through the RStudio Publish button. The repo has no deploy script or `manifest.json`.
- The root `renv.lock` covers app and prep together. The app needs a smaller set, including `dataui`, which installs from GitHub.
- `app/` is about 36 MB, mostly PNGs.
- `library(shiny)` is commented out in `global.R`, so the app relies on its launcher to attach shiny.
- The app uses URL hashes for tabs (`#nationaltrends`, `#statedashboard`). `server.R` rebuilds the full URL from `session$clientData`, so test tab links behind any new proxy or path prefix. Plan to update the CSG site embed too.

## Refactoring Notes

- The overview, parole and probation sections of `server.R` repeat the same chart, download, table and missing-data code.
- `server.R` (three tables) and `ui.R` (default year range) hard-code `2018 - 2023` and `trend_data_18_23`. `svii_yr` already holds these values.
- `svii_download` is built and loaded, but nothing uses it.
- `shinyBS`, `dashboardthemes`, `shinymeta`, `DT` and `formattable` are loaded in `global.R` but appear unused.
- `prep/3a_highchart_fnc.R` must attach highcharter with `library()`. Charts fail to render when it is loaded through `box::use()`.
- `zArchive/` is dead code. `prep/main_map.R` is a design one-off outside the pipeline.

## Conventions

- Prep scripts import through `box::use()`. Shared paths and helpers are in `prep/box/admin.R`.
- Save app data with `admin$save_rds_twice(obj)`, which names the file after the object. Then add the name to `obj_names` or `hc_obj` in `app/dataframes.R`.
- Commit rebuilt RDS files, PNGs and logs with the code that produced them.
- `.gitignore` excludes `*.csv`, `*.xlsx`, `*.docx` and `*.html`, so exports stay out of git.
