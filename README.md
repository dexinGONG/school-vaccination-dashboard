# School Vaccination Monitor

[![tests](https://github.com/dexinGONG/school-vaccination-dashboard/actions/workflows/tests.yml/badge.svg)](https://github.com/dexinGONG/school-vaccination-dashboard/actions/workflows/tests.yml)

An R Shiny dashboard for running a school-based HPV vaccination programme: it shows how far the campaign has got, where it is falling behind, why, and how far the numbers can be trusted.

**Live demo:** https://gm0t2u-dexin.shinyapps.io/school-vaccination-monitor/ · **Sample PDF export:** [docs/sample-summary.pdf](docs/sample-summary.pdf)

> **All data are synthetic.** "Aurelia" is a fictional country. Every district, school, target, report, adverse event and stock record is generated from a fixed seed by `data-raw/generate_synthetic.R`. The data describe no real country, programme or person.

![Executive summary](docs/screenshots/summary.png)

## What a programme manager gets

| Page | Question it answers |
|---|---|
| **Summary** | Are we on track for the 90% target? KPIs with progress to target, projection at round close, required weekly pace, auto-generated key messages, this round against earlier cohorts, and a red/amber/green table of where action is needed. Exports to a PDF summary. |
| **Progress** | What has been done? Dose 1 and dose 2 counts, schools reached, trends by day, week or month, an eligible-to-vaccinated funnel, and reasons girls were not vaccinated. |
| **Map & equity** | Where are the gaps? A clickable hex map of every district (coverage, refusal, dose 2 completion, data confidence or stock), urban/rural/remote and public/private gaps, and a week-by-week heatmap. |
| **Safety & supply** | Is it safe and is there enough vaccine? Adverse events following immunization (AEFI) by type and rate, stock flow, wastage, and the districts closest to running out. |
| **Areas** | Full drill-down table from region to province to district, with CSV download. |
| **Data quality** | Can we trust it? A confidence score, timeliness, and ten validation checks. Passed checks are shown too; failed checks list the affected districts. |
| **Methods** | The metric dictionary: every formula and the scope it applies to. |

Every page follows the same filters (cohort, region, province, district). Clicking a map hexagon or a table row focuses the whole dashboard on that area. Links can be shared with the view preset, for example `?tab=map&region=Southern%20Valley`.

<table><tr>
<td><img src="docs/screenshots/map.png" alt="Map and equity"></td>
<td><img src="docs/screenshots/progress.png" alt="Progress"></td>
</tr><tr>
<td><img src="docs/screenshots/quality.png" alt="Data quality"></td>
<td><img src="docs/screenshots/safety.png" alt="Safety and supply"></td>
</tr></table>

## Design decisions

| Problem | Decision |
|---|---|
| Some districts have no target recorded | Counts include every district. Each rate pools its numerator **and** denominator over only the districts that have that denominator. A missing target shows as N/A and is never read as zero. |
| Comparing areas | Rates are recomputed from pooled sums at every level, including the folded "Other" bar and the heatmap. Percentages are never averaged. |
| Bad records | Coverage above 100%, negative corrections, duplicates, impossible dates and unregistered schools are kept as recorded and flagged. The data are not silently cleaned. |
| "Will we make it?" | The projection uses the pace of the four weeks before the latest week, because the latest week is still filling in with late reports. Status is relative to the target: on track, at risk (within 15 points) or off track. |
| Different views disagreeing | Daily counts are the single fact table, and weeks, months, heatmaps and curves are rolled up from them, so they always add up to the same total. |
| Exposing records | The app ships only an aggregate snapshot. School names, school IDs and report IDs never reach the browser. |
| Trusting the snapshot | The build stops unless the snapshot reconciles to the source rows, and a test checks that the committed snapshot matches a fresh build byte for byte. |

## Synthetic data

`data-raw/generate_synthetic.R` builds:

- **Geography**: a fictional island of 9 regions, 42 provinces and 330 districts on a hexagonal grid, with urban, rural and remote districts.
- **Schools and targets**: about 9,900 public and private schools, with enrolment for three cohorts (2024–2026).
- **Session reports**: about 45,000 reports over two-dose rounds. Each carries girls on the roll, vaccinated, and girls not vaccinated by reason (consent not returned, parent refused, absent, medical deferral). Each also has a session date and a submission date. Regional programme strength, hesitancy and remoteness drive realistic variation.
- **AEFI** reports and monthly **vaccine stock** per district.
- **Ten kinds of injected data problems**, so the quality page has something real to find.

## Pipeline

```
data-raw/generate_synthetic.R   seeded synthetic country, schools, reports, AEFI, stock
        │  data/synthetic/*.csv
        ▼
data-raw/build_snapshot.R       aggregation, validation checks, reconciliation guard
        │  app/data/snapshot.json  (aggregate-only)
        ▼
app/
  R/metrics.R                   scopes, same-scope rates, projection, funnel, equity, confidence
  R/views.R                     page layouts and the metric dictionary
  app.R                         Shiny + bslib, echarts4r, reactable, print stylesheet
```

## Run locally

```r
install.packages(c("shiny", "bslib", "echarts4r", "reactable", "jsonlite", "htmlwidgets", "testthat"))
```

```bash
Rscript data-raw/generate_synthetic.R            # optional: regenerate the synthetic data
Rscript data-raw/build_snapshot.R                # rebuild the snapshot
Rscript -e 'testthat::test_dir("tests/testthat")'
Rscript -e 'shiny::runApp("app")'
```

`docs/capture_screenshots.R` regenerates the screenshots and the sample PDF from a running app. It needs `webshot2` and a local Chrome.

## Deploy

`deploy/deploy.R` publishes only the runtime files in `app/` to shinyapps.io, using an account configured with `rsconnect::setAccountInfo()`. Credentials are never stored in the repository. GitHub Actions runs the test suite on every push.

## Licence

MIT. See [LICENSE](LICENSE).
