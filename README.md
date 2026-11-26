# School Vaccination Monitor

A monitoring dashboard for a school-based HPV vaccination campaign, built in R Shiny.

**Live demo:** https://gm0t2u-dexin.shinyapps.io/school-vaccination-monitor/

> **All data in this repository are synthetic.** "Aurelia" is a fictional country, and every district, school, target and report is generated from a fixed seed by `data-raw/generate_synthetic.R`. The data describe no real country, programme or person.

## What it does

Programme managers need answers to three questions during a vaccination campaign: how far it has got, where, and how far the numbers can be trusted. The dashboard has three pages:

- **Overview**: six cumulative KPIs (coverage, eligible population, vaccinated, districts reporting, schools reached with school coverage, reports submitted), a daily, weekly or monthly trend, and doses by the next administrative level.
- **Geography**: a table that drills down from region to province to district. Every figure on the dashboard follows the selection.
- **Data quality**: data-quality flags shown as evidence, with a plain-language explanation of how each one is treated.

## Design decisions

| Problem | Decision |
|---|---|
| Some districts have no target recorded | Counts include every district. Each rate pools its numerator **and** denominator over only the districts that have that denominator. A missing target is shown as N/A and is never read as zero. |
| Rates for aggregated areas | Rates are recomputed from pooled sums at every level, including the folded "Other" bar. Percentages are never averaged. |
| Coverage above 100%, negative corrections, duplicate submissions | Values are kept as recorded and flagged. The data are not silently cleaned. |
| Daily, weekly and monthly views disagreeing | Daily counts are the single fact table, and weeks and months are rolled up from them, so the three views always add up to the same total. |
| Exposing record-level data | The app ships only an aggregate snapshot. No report rows, school names or IDs reach the browser. |
| Trusting the snapshot | The build stops unless the snapshot adds back up to the source rows, and a test checks that the committed snapshot matches a fresh build byte for byte. |
| Garbled characters on servers with a C locale | The app sets a UTF-8 locale at startup. |

## Pipeline

```
data-raw/generate_synthetic.R   seeded fictional geography, targets, reports and injected anomalies
        │  data/synthetic/districts.csv, reports.csv
        ▼
data-raw/build_snapshot.R       aggregation, data-quality flags, reconciliation guard
        │  app/data/snapshot.json  (aggregate-only)
        ▼
app/                            Shiny + bslib, echarts4r, reactable
  R/metrics.R                   scopes, same-scope rates, trends, breakdowns
  R/views.R                     page layouts
```

## Run locally

```r
install.packages(c("shiny", "bslib", "echarts4r", "reactable", "jsonlite", "testthat"))
```

```bash
Rscript data-raw/generate_synthetic.R   # optional: regenerate the synthetic data
Rscript data-raw/build_snapshot.R       # rebuild the snapshot
Rscript -e 'testthat::test_dir("tests/testthat")'
Rscript -e 'shiny::runApp("app")'
```

## Deploy

`deploy/deploy.R` publishes only the `app/` directory to shinyapps.io, using an account you have already configured with `rsconnect::setAccountInfo()`. Credentials are never stored in the repository.

## Licence

MIT. See [LICENSE](LICENSE).
