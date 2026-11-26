# Generate the synthetic source data for the demo.
#
# Everything here is invented from a fixed seed: a fictional country
# ("Aurelia"), its regions, provinces and districts, schools, targets and
# report rows. No real dataset is read, sampled or perturbed.
#
# The data is deliberately imperfect. A handful of known data-quality problems
# are injected so the build and the dashboard can show how they are surfaced
# rather than silently fixed (see `inject_anomalies()`).
#
# Usage:  Rscript data-raw/generate_synthetic.R
# Output: data/synthetic/districts.csv, data/synthetic/reports.csv

SEED <- 20260815L
CAMPAIGN_START <- as.Date("2026-08-03")
CAMPAIGN_END <- as.Date("2026-11-20")

syllables <- c("ar", "bel", "cor", "dan", "el", "fen", "gal", "hal", "ir", "jor",
  "kel", "lan", "mor", "nor", "or", "pel", "quin", "ros", "sel", "tor", "ul",
  "val", "wen", "yar", "zor", "mi", "ta", "ve", "lo", "sa", "ri", "na")

make_names <- function(n, used = character(0)) {
  out <- character(0)
  while (length(out) < n) {
    k <- sample(2:3, 1, prob = c(0.65, 0.35))
    nm <- paste(sample(syllables, k, replace = TRUE), collapse = "")
    nm <- paste0(toupper(substr(nm, 1, 1)), substr(nm, 2, nchar(nm)))
    if (nchar(nm) >= 5 && !(nm %in% c(out, used))) out <- c(out, nm)
  }
  out
}

build_geography <- function() {
  regions <- data.frame(
    region_code = sprintf("%02d", 1:9),
    region = c("Northern Highlands", "Eastern Coast", "Central Plains", "Western Lakes",
      "Southern Valley", "River Delta", "Capital Region", "Island Provinces", "Mountain Frontier"),
    # Region-level programme strength drives realistic regional variation.
    strength = c(0.62, 0.71, 0.66, 0.55, 0.48, 0.58, 0.78, 0.40, 0.35),
    stringsAsFactors = FALSE
  )
  n_prov <- c(5, 6, 6, 4, 5, 5, 3, 4, 4)
  prov_names <- make_names(sum(n_prov))
  provinces <- data.frame(
    region_code = rep(regions$region_code, n_prov),
    province_seq = unlist(lapply(n_prov, seq_len)),
    province = prov_names,
    stringsAsFactors = FALSE
  )
  provinces$province_code <- paste0(provinces$region_code, sprintf("%02d", provinces$province_seq))

  n_dist <- sample(5:13, nrow(provinces), replace = TRUE)
  # The capital region is dense: fewer, larger districts.
  n_dist[provinces$region_code == "07"] <- sample(3:5, sum(provinces$region_code == "07"), replace = TRUE)
  dist_names <- make_names(sum(n_dist), used = prov_names)
  districts <- data.frame(
    province_code = rep(provinces$province_code, n_dist),
    district_seq = unlist(lapply(n_dist, seq_len)),
    district = dist_names,
    stringsAsFactors = FALSE
  )
  districts$district_code <- paste0(districts$province_code, sprintf("%02d", districts$district_seq))
  districts$region_code <- substr(districts$district_code, 1, 2)
  districts <- merge(districts, provinces[, c("province_code", "province")], by = "province_code")
  districts <- merge(districts, regions[, c("region_code", "region", "strength")], by = "region_code")
  districts[order(districts$district_code), ]
}

build_targets <- function(districts) {
  n <- nrow(districts)
  capital <- districts$region_code == "07"
  eligible <- round(stats::rlnorm(n, meanlog = log(1800), sdlog = 0.55))
  eligible[capital] <- round(eligible[capital] * stats::runif(sum(capital), 2.5, 4))
  girls_per_school <- stats::runif(n, 22, 48)
  girls_per_school[capital] <- girls_per_school[capital] * 2.2
  districts$eligible_population <- pmax(150, eligible)
  districts$target_schools <- pmax(4L, as.integer(round(districts$eligible_population / girls_per_school)))
  districts
}

# One row per submitted report. A school may report more than once (catch-up
# sessions), and each report adds a new dose-1 count.
build_reports <- function(districts) {
  campaign_days <- seq(CAMPAIGN_START, CAMPAIGN_END, by = "day")
  weekday <- as.integer(format(campaign_days, "%u")) <= 5
  # Campaign shape: ramp-up, two peaks (main round and catch-up), long tail.
  t <- seq(0, 1, length.out = length(campaign_days))
  day_weight <- (0.15 + 1.0 * exp(-((t - 0.22) / 0.10)^2) + 0.55 * exp(-((t - 0.62) / 0.08)^2) + 0.08) *
    ifelse(weekday, 1, 0.06)

  rows <- vector("list", nrow(districts))
  for (i in seq_len(nrow(districts))) {
    d <- districts[i, ]
    # A few districts never report at all.
    if (stats::runif(1) < 0.035) next
    p_conduct <- stats::rbeta(1, 10 * d$strength, 10 * (1 - d$strength))
    n_schools <- stats::rbinom(1, d$target_schools, p_conduct)
    if (n_schools == 0) next
    girls_per_school <- d$eligible_population / d$target_schools
    uptake <- stats::rbeta(1, 8 * d$strength + 2, 3)
    school_names <- sprintf("%s Elementary School No. %d", d$district, seq_len(n_schools))
    per_school <- lapply(seq_len(n_schools), function(s) {
      total <- max(1L, stats::rpois(1, girls_per_school * uptake))
      n_rep <- sample(1:3, 1, prob = c(0.78, 0.18, 0.04))
      split <- if (n_rep == 1) total else {
        cuts <- sort(sample(0:total, n_rep - 1, replace = TRUE))
        diff(c(0, cuts, total))
      }
      first <- sample(seq_along(campaign_days), 1, prob = day_weight)
      offsets <- c(0, sort(sample(5:40, n_rep - 1, replace = TRUE)))
      idx <- pmin(length(campaign_days), first + offsets)
      data.frame(
        submission_date = campaign_days[idx],
        district_code = d$district_code,
        school_name = school_names[s],
        vaccinated_dose1 = as.integer(split),
        stringsAsFactors = FALSE
      )
    })
    rows[[i]] <- do.call(rbind, per_school)
  }
  reports <- do.call(rbind, rows)
  reports <- reports[reports$vaccinated_dose1 > 0 | stats::runif(nrow(reports)) < 0.3, , drop = FALSE]
  reports
}

# Known, documented data-quality problems. Each one is kept in the data as
# recorded; the build flags it and the dashboard explains how it is treated.
inject_anomalies <- function(districts, reports) {
  reporting <- unique(reports$district_code)
  pick <- function(pool, n) sample(pool, n)

  # 1. Missing eligible population (rate denominator absent, never zero).
  no_pop <- pick(reporting, 3)
  districts$eligible_population[districts$district_code %in% no_pop] <- NA
  # 2. Missing target-school count; one district overlaps with (1).
  no_sch <- c(no_pop[1], pick(setdiff(reporting, no_pop), 1))
  districts$target_schools[districts$district_code %in% no_sch] <- NA
  # 3. A target recorded too low: more schools conducted than targeted.
  low_sch <- pick(setdiff(reporting, c(no_pop, no_sch)), 2)
  for (code in low_sch) {
    conducted <- length(unique(reports$school_name[reports$district_code == code]))
    districts$target_schools[districts$district_code == code] <- max(1L, conducted - sample(1:3, 1))
  }
  # 4. A population recorded too low: coverage above 100%.
  low_pop <- pick(setdiff(reporting, c(no_pop, no_sch, low_sch)), 2)
  for (code in low_pop) {
    vaccinated <- sum(reports$vaccinated_dose1[reports$district_code == code])
    districts$eligible_population[districts$district_code == code] <- round(vaccinated * stats::runif(1, 0.8, 0.95))
  }
  # 5. Negative correction reports (kept as recorded and flagged).
  neg <- sample(which(reports$vaccinated_dose1 > 5), 3)
  corrections <- reports[neg, ]
  corrections$vaccinated_dose1 <- -sample(1:4, 3, replace = TRUE)
  corrections$submission_date <- pmin(CAMPAIGN_END, corrections$submission_date + 3)
  # 6. Exact duplicate submissions: same school, day and count.
  dup <- reports[sample(nrow(reports), 5), ]
  # 7. School name differing only by whitespace, so it counts as two schools.
  ws <- reports[sample(which(!duplicated(reports$school_name)), 2), ]
  ws$school_name <- sub(" School", "  School", ws$school_name, fixed = TRUE)
  ws$submission_date <- pmin(CAMPAIGN_END, ws$submission_date + 7)
  ws$vaccinated_dose1 <- pmax(1L, ws$vaccinated_dose1 %/% 3L)

  reports <- rbind(reports, corrections, dup, ws)
  list(districts = districts, reports = reports)
}

main <- function(out_dir = file.path("data", "synthetic")) {
  set.seed(SEED)
  districts <- build_targets(build_geography())
  reports <- build_reports(districts)
  res <- inject_anomalies(districts, reports)
  reports <- res$reports[order(res$reports$submission_date, res$reports$district_code, res$reports$school_name), ]
  reports$report_id <- sprintf("R%06d", seq_len(nrow(reports)))
  reports$submission_date <- format(reports$submission_date, "%Y-%m-%d")
  districts <- res$districts[, c("region_code", "region", "province_code", "province",
    "district_code", "district", "eligible_population", "target_schools")]

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(districts, file.path(out_dir, "districts.csv"), row.names = FALSE, na = "")
  utils::write.csv(reports[, c("report_id", "submission_date", "district_code", "school_name", "vaccinated_dose1")],
    file.path(out_dir, "reports.csv"), row.names = FALSE)
  message(sprintf("Wrote %d districts and %d reports to %s", nrow(districts), nrow(reports), out_dir))
}

if (sys.nframe() == 0) main()
