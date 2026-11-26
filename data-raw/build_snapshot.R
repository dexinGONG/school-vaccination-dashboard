# Build the aggregate-only snapshot the dashboard reads.
#
# Pipeline: report rows (data/synthetic/reports.csv) + district targets
# (data/synthetic/districts.csv)  ->  app/data/snapshot.json
#
# The app never reads report rows at runtime. It reads only this snapshot:
# one row per district plus daily counts per district. School names and report
# IDs stay out of it.
#
# Usage: Rscript data-raw/build_snapshot.R

read_sources <- function(dir = file.path("data", "synthetic")) {
  districts <- utils::read.csv(file.path(dir, "districts.csv"), colClasses = c(
    region_code = "character", province_code = "character", district_code = "character"),
    stringsAsFactors = FALSE, na.strings = "")
  reports <- utils::read.csv(file.path(dir, "reports.csv"), colClasses = c(
    district_code = "character"), stringsAsFactors = FALSE)
  reports$submission_date <- as.Date(reports$submission_date)
  list(districts = districts, reports = reports)
}

# Per-district facts and data-quality flags. Every value is kept as recorded:
# negative corrections are summed, duplicates are counted, missing targets stay
# NA, and rates above 100% are not capped. Problems are flagged instead.
district_facts <- function(districts, reports) {
  by <- split(reports, reports$district_code)
  facts <- lapply(districts$district_code, function(code) {
    r <- by[[code]]
    d <- districts[districts$district_code == code, ]
    if (is.null(r)) r <- reports[0, ]
    exact_schools <- length(unique(r$school_name))
    normalised_schools <- length(unique(gsub("\\s+", " ", trimws(r$school_name))))
    vaccinated <- sum(r$vaccinated_dose1)
    flags <- c(
      if (is.na(d$eligible_population)) "missing_population_denominator",
      if (is.na(d$target_schools)) "missing_school_denominator",
      if (!is.na(d$target_schools) && exact_schools > d$target_schools) "conducted_gt_target_schools",
      if (!is.na(d$eligible_population) && vaccinated > d$eligible_population) "vaccinated_gt_eligible_population",
      if (any(r$vaccinated_dose1 < 0)) "negative_count_report",
      if (any(duplicated(r[, c("submission_date", "school_name", "vaccinated_dose1")]))) "exact_duplicate_report",
      if (normalised_schools < exact_schools) "school_name_whitespace_duplicate"
    )
    data.frame(
      code = code,
      region = d$region, province = d$province, name = d$district,
      eligible_population = d$eligible_population,
      target_schools = d$target_schools,
      schools_conducted = exact_schools,
      vaccinated = as.integer(vaccinated),
      reports_submitted = nrow(r),
      flags = I(list(as.list(flags))),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, facts)
}

daily_facts <- function(reports) {
  key <- paste(reports$district_code, reports$submission_date)
  out <- data.frame(
    code = tapply(reports$district_code, key, `[`, 1),
    date = format(tapply(reports$submission_date, key, function(x) x[1]) |> as.Date(origin = "1970-01-01")),
    reports = as.integer(tapply(reports$vaccinated_dose1, key, length)),
    vaccinated = as.integer(tapply(reports$vaccinated_dose1, key, sum)),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out[order(out$date, out$code), ]
}

build_snapshot <- function(sources) {
  districts <- sources$districts
  reports <- sources$reports
  facts <- district_facts(districts, reports)
  daily <- daily_facts(reports)
  # Reconciliation guard: the snapshot must add back up to the source rows.
  stopifnot(
    sum(facts$vaccinated) == sum(reports$vaccinated_dose1),
    sum(facts$reports_submitted) == nrow(reports),
    sum(daily$vaccinated) == sum(reports$vaccinated_dose1),
    sum(daily$reports) == nrow(reports)
  )
  list(
    metadata = list(
      title = "School-based HPV vaccination campaign (synthetic demo)",
      country = "Aurelia (fictional)",
      data_notice = "All data are synthetic, generated from a fixed seed. They describe no real country, programme or person.",
      period_start = format(min(reports$submission_date)),
      period_end = format(max(reports$submission_date)),
      districts = nrow(districts),
      report_rows = nrow(reports)
    ),
    district = facts,
    daily = daily
  )
}

write_snapshot <- function(snapshot, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(snapshot, path, auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = FALSE)
}

if (sys.nframe() == 0) {
  snap <- build_snapshot(read_sources())
  write_snapshot(snap, file.path("app", "data", "snapshot.json"))
  message(sprintf("Snapshot: %d districts, %d daily rows", nrow(snap$district), nrow(snap$daily)))
}
