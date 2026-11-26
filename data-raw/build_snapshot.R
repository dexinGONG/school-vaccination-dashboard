# Build the aggregate-only snapshot the dashboard reads.
#
# Inputs  data/synthetic/{districts,schools,enrolment,targets,reports,aefi,stock}.csv
# Output  app/data/snapshot.json
#
# The app never reads report rows at runtime. The snapshot holds district-level
# facts per cohort, daily counts per district, school-type totals, AEFI counts
# and stock balances. School names, school IDs and report IDs stay out of it.
#
# Usage: Rscript data-raw/build_snapshot.R

TARGET_COVERAGE <- 0.9
TIMELY_DAYS <- 3L
LATE_DAYS <- 7L

read_sources <- function(dir = file.path("data", "synthetic")) {
  rd <- function(name, cls = NA) utils::read.csv(file.path(dir, name), colClasses = cls,
    stringsAsFactors = FALSE, na.strings = "")
  code_cls <- c(district_code = "character")
  src <- list(
    districts = rd("districts.csv", c(region_code = "character", province_code = "character", district_code = "character")),
    schools = rd("schools.csv", code_cls),
    enrolment = rd("enrolment.csv"),
    targets = rd("targets.csv", code_cls),
    reports = rd("reports.csv", code_cls),
    aefi = rd("aefi.csv", code_cls),
    stock = rd("stock.csv", code_cls)
  )
  src$reports$session_date <- as.Date(src$reports$session_date)
  src$reports$submission_date <- as.Date(src$reports$submission_date)
  src
}

# Each check: id, group, label, how it is treated. The dashboard lists every
# check, including the ones nothing failed, so a clean result is visible too.
CHECKS <- data.frame(
  id = c("missing_population_denominator", "missing_school_denominator",
    "vaccinated_gt_eligible_population", "conducted_gt_target_schools",
    "negative_count_report", "outcomes_exceed_on_roll", "exact_duplicate_report",
    "submission_before_session", "late_reporting", "unregistered_school"),
  group = c("Targets", "Targets", "Targets", "Targets", "Counts", "Counts", "Counts",
    "Dates and timeliness", "Dates and timeliness", "School registry"),
  label = c("No eligible population recorded", "No target school count recorded",
    "More girls vaccinated than the eligible population", "More schools reached than targeted",
    "Negative count in a report", "Outcomes add up to more girls than on the roll",
    "Possible duplicate submission", "Report submitted before the session date",
    "Many reports submitted late", "Report from a school not in the registry"),
  treatment = c(
    "Shown as N/A and excluded from coverage. The doses still count in the totals.",
    "Shown as N/A and excluded from school coverage. Never read as zero.",
    "Kept as reported and flagged; usually a stale or under-counted target.",
    "Kept as reported and flagged; the rate is not capped at 100%.",
    "Read as a correction and summed as recorded. Follow up with the district.",
    "Kept as recorded. The funnel uses reported outcomes, so the roll may be understated.",
    "Same school, session date and counts. Counted as submitted; no deduplication rule is assumed.",
    "Date-entry error. Counts are kept; the report is excluded from the timeliness score.",
    sprintf("More than 20%% of the district's reports arrived over %d days after the session.", LATE_DAYS),
    "Counted in the totals but not in the public/private split."),
  stringsAsFactors = FALSE
)

district_cohort_facts <- function(src, cohort) {
  d <- src$districts
  t <- src$targets[src$targets$cohort_year == cohort, ]
  r <- src$reports[src$reports$cohort_year == cohort, ]
  a <- src$aefi[src$aefi$cohort_year == cohort, ]
  registry <- src$schools$school_id
  r$lag <- as.integer(r$submission_date - r$session_date)
  by_r <- split(r, r$district_code)
  rows <- lapply(d$district_code, function(code) {
    x <- by_r[[code]]; if (is.null(x)) x <- r[0, ]
    x1 <- x[x$dose == 1, ]; x2 <- x[x$dose == 2, ]
    tg <- t[t$district_code == code, ]
    eligible <- if (nrow(tg)) tg$eligible_population else NA
    target_schools <- if (nrow(tg)) tg$target_schools else NA
    reached <- length(unique(x1$school_id[x1$on_roll > 0 | x1$vaccinated > 0]))
    vacc1 <- sum(x1$vaccinated)
    valid_lag <- x$lag[x$lag >= 0]
    flags <- c(
      if (is.na(eligible)) "missing_population_denominator",
      if (is.na(target_schools)) "missing_school_denominator",
      if (!is.na(eligible) && vacc1 > eligible) "vaccinated_gt_eligible_population",
      if (!is.na(target_schools) && reached > target_schools) "conducted_gt_target_schools",
      if (any(x$vaccinated < 0)) "negative_count_report",
      if (any(x$vaccinated + x$refused + x$absent + x$deferred + x$no_consent > x$on_roll & x$on_roll > 0)) "outcomes_exceed_on_roll",
      if (any(duplicated(x[, c("dose", "session_date", "school_id", "on_roll", "vaccinated", "refused", "absent", "deferred", "no_consent")]))) "exact_duplicate_report",
      if (any(x$lag < 0)) "submission_before_session",
      if (length(valid_lag) >= 5 && mean(valid_lag > LATE_DAYS) > 0.2) "late_reporting",
      if (any(!(x$school_id %in% registry))) "unregistered_school"
    )
    data.frame(
      code = code, cohort = cohort,
      eligible = eligible, target_schools = target_schools,
      schools_reached = reached,
      on_roll_d1 = sum(x1$on_roll), vacc_d1 = vacc1,
      refused = sum(x1$refused), absent = sum(x1$absent), deferred = sum(x1$deferred), no_consent = sum(x1$no_consent),
      on_roll_d2 = sum(x2$on_roll), vacc_d2 = sum(x2$vaccinated),
      reports = nrow(x), reports_dated = length(valid_lag),
      reports_timely = sum(valid_lag <= TIMELY_DAYS), reports_late = sum(valid_lag > LATE_DAYS),
      aefi_nonserious = sum(a$district_code == code & a$severity == "Non-serious"),
      aefi_serious = sum(a$district_code == code & a$severity == "Serious"),
      flags = I(list(flags)),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

daily_facts <- function(reports) {
  key <- interaction(reports$district_code, reports$cohort_year, reports$dose, reports$session_date, drop = TRUE, sep = "|")
  agg <- data.frame(
    key = levels(key),
    vaccinated = as.integer(tapply(reports$vaccinated, key, sum)),
    reports = as.integer(tapply(reports$vaccinated, key, length)),
    stringsAsFactors = FALSE)
  parts <- do.call(rbind, strsplit(agg$key, "|", fixed = TRUE))
  out <- data.frame(code = parts[, 1], cohort = as.integer(parts[, 2]), dose = as.integer(parts[, 3]),
    date = parts[, 4], vaccinated = agg$vaccinated, reports = agg$reports, stringsAsFactors = FALSE)
  out[order(out$cohort, out$dose, out$date, out$code), ]
}

school_type_facts <- function(src) {
  e <- merge(src$enrolment, src$schools[, c("school_id", "district_code", "school_type")])
  den <- stats::aggregate(enrolled_girls ~ district_code + cohort_year + school_type, e, sum)
  r <- src$reports[src$reports$dose == 1, ]
  r$school_type <- src$schools$school_type[match(r$school_id, src$schools$school_id)]
  r <- r[!is.na(r$school_type), ]
  num <- stats::aggregate(vaccinated ~ district_code + cohort_year + school_type, r, sum)
  out <- merge(den, num, all.x = TRUE)
  out$vaccinated[is.na(out$vaccinated)] <- 0L
  names(out) <- c("code", "cohort", "school_type", "enrolled", "vaccinated")
  out[order(out$cohort, out$code, out$school_type), ]
}

aefi_facts <- function(aefi) {
  out <- stats::aggregate(aefi_id ~ district_code + cohort_year + severity + category, aefi, length)
  names(out) <- c("code", "cohort", "severity", "category", "n")
  out[order(out$cohort, out$code, out$severity, out$category), ]
}

build_snapshot <- function(src) {
  cohorts <- sort(unique(src$targets$cohort_year))
  dc <- do.call(rbind, lapply(cohorts, function(c) district_cohort_facts(src, c)))
  daily <- daily_facts(src$reports)
  # Reconciliation guard: the snapshot must add back up to the source rows.
  stopifnot(
    sum(dc$vacc_d1) + sum(dc$vacc_d2) == sum(src$reports$vaccinated),
    sum(daily$vaccinated) == sum(src$reports$vaccinated),
    sum(dc$reports) == nrow(src$reports),
    sum(dc$aefi_nonserious) + sum(dc$aefi_serious) == nrow(src$aefi)
  )
  as_of <- max(src$reports$submission_date)
  rounds <- do.call(rbind, lapply(cohorts, function(c) {
    s1 <- as.Date(sprintf("%d-08-01", c)); s1 <- s1 + ((8 - as.integer(format(s1, "%u"))) %% 7)
    s2 <- as.Date(sprintf("%d-02-01", c + 1)); s2 <- s2 + ((8 - as.integer(format(s2, "%u"))) %% 7)
    data.frame(cohort = c, dose = 1:2, start = format(c(s1, s2)), end = format(c(s1 + 130, s2 + 116)))
  }))
  geo <- src$districts
  list(
    metadata = list(
      title = "School-based HPV vaccination programme (synthetic demo)",
      country = "Aurelia (fictional)",
      data_notice = "All data are synthetic, generated from a fixed seed. They describe no real country, programme or person.",
      as_of = format(as_of),
      current_cohort = max(cohorts),
      cohorts = cohorts,
      target_coverage = TARGET_COVERAGE,
      timely_days = TIMELY_DAYS,
      late_days = LATE_DAYS,
      schedule = "Two doses, six months apart: dose 1 in the August-December school round, dose 2 in the February-May round of the following year.",
      report_rows = nrow(src$reports)
    ),
    rounds = rounds,
    checks = CHECKS,
    districts = data.frame(code = geo$district_code, region_code = geo$region_code, region = geo$region,
      province_code = geo$province_code, province = geo$province, name = geo$district,
      urbanicity = geo$urbanicity, q = geo$q, r = geo$r, stringsAsFactors = FALSE),
    district_cohort = dc,
    daily = daily,
    school_type = school_type_facts(src),
    aefi = aefi_facts(src$aefi),
    stock = data.frame(code = src$stock$district_code, src$stock[, -1])
  )
}

write_snapshot <- function(snapshot, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(snapshot, path, dataframe = "columns", auto_unbox = TRUE,
    na = "null", null = "null", digits = NA, pretty = FALSE)
}

if (sys.nframe() == 0) {
  snap <- build_snapshot(read_sources())
  write_snapshot(snap, file.path("app", "data", "snapshot.json"))
  message(sprintf("Snapshot: %d district-cohort rows, %d daily rows, %.0f KB",
    nrow(snap$district_cohort), nrow(snap$daily), file.size(file.path("app", "data", "snapshot.json")) / 1024))
}
