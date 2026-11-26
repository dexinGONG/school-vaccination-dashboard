# Data access and metric layer.
#
# Reads only app/data/snapshot.json (aggregate-only, built by
# data-raw/build_snapshot.R). No report rows or school names are loaded.
#
# The rule behind every total: counts may include every district, but a rate's
# numerator and denominator must come from the same set of districts, namely
# those that actually have that denominator. A missing denominator is never
# read as zero, and a rate above 100% is never capped.

ALL_REGIONS <- "All regions"
ALL_PROVINCES <- "All provinces"
ALL_DISTRICTS <- "All districts"

load_snapshot <- function(path) {
  if (!file.exists(path)) return(NULL)
  raw <- jsonlite::fromJSON(path, simplifyDataFrame = TRUE)
  district <- raw$district
  # JSON null -> NA is the "no denominator" marker and must stay NA.
  district$target_schools <- as.numeric(district$target_schools)
  district$eligible_population <- as.numeric(district$eligible_population)
  district$schools_conducted <- as.integer(district$schools_conducted)
  district$vaccinated <- as.integer(district$vaccinated)
  district$reports_submitted <- as.integer(district$reports_submitted)
  daily <- raw$daily
  daily$date <- as.Date(daily$date)
  list(metadata = raw$metadata, district = district, daily = daily)
}

# Options follow administrative code order, not alphabetical order.
order_by_code <- function(rows, col) unique(rows[[col]][order(rows$code)])

region_choices <- function(snapshot) c(ALL_REGIONS, order_by_code(snapshot$district, "region"))

province_choices <- function(snapshot, region) {
  rows <- snapshot$district
  if (!identical(region, ALL_REGIONS)) rows <- rows[rows$region == region, , drop = FALSE]
  c(ALL_PROVINCES, order_by_code(rows, "province"))
}

district_choices <- function(snapshot, region, province) {
  rows <- snapshot$district
  if (!identical(region, ALL_REGIONS)) rows <- rows[rows$region == region, , drop = FALSE]
  if (!identical(province, ALL_PROVINCES)) rows <- rows[rows$province == province, , drop = FALSE]
  c(ALL_DISTRICTS, order_by_code(rows, "name"))
}

scope_rows <- function(snapshot, region = ALL_REGIONS, province = ALL_PROVINCES, district = ALL_DISTRICTS) {
  rows <- snapshot$district
  if (!identical(region, ALL_REGIONS)) rows <- rows[rows$region == region, , drop = FALSE]
  if (!identical(province, ALL_PROVINCES)) rows <- rows[rows$province == province, , drop = FALSE]
  if (!identical(district, ALL_DISTRICTS)) rows <- rows[rows$name == district, , drop = FALSE]
  rows
}

scope_label <- function(region, province, district = ALL_DISTRICTS) {
  if (!identical(district, ALL_DISTRICTS)) return(district)
  if (!identical(province, ALL_PROVINCES)) return(province)
  if (!identical(region, ALL_REGIONS)) return(region)
  "National"
}

# Which column the breakdown lists, given the current filters.
breakdown_level <- function(region, province, district = ALL_DISTRICTS) {
  if (!identical(province, ALL_PROVINCES) || !identical(district, ALL_DISTRICTS)) return("name")
  if (!identical(region, ALL_REGIONS)) return("province")
  "region"
}

# A tooltip rate discloses its same-scope numerator and denominator.
rate_with_parts <- function(rate, numerator, denominator) {
  if (is.na(rate) || is.na(denominator) || denominator <= 0) return("N/A")
  paste0(formatC(100 * rate, format = "f", digits = 1), "% · ",
    number_label(numerator), " / ", number_label(denominator))
}

# Counts cover every district in scope; each rate covers only the districts with
# the matching denominator. Both are returned so the UI can show a count and a
# rate side by side without mixing their scopes.
scope_totals <- function(rows) {
  school_scope <- rows[!is.na(rows$target_schools), , drop = FALSE]
  pop_scope <- rows[!is.na(rows$eligible_population), , drop = FALSE]
  compliance_den <- sum(school_scope$target_schools)
  coverage_den <- sum(pop_scope$eligible_population)
  coverage_num <- sum(pop_scope$vaccinated)
  list(
    district_total = nrow(rows),
    district_reporting = sum(rows$reports_submitted > 0),
    reports_submitted = sum(rows$reports_submitted),
    schools_conducted = sum(rows$schools_conducted),
    vaccinated = sum(rows$vaccinated),
    compliance_numerator = sum(school_scope$schools_conducted),
    compliance_denominator = compliance_den,
    compliance_denominator_display = if (nrow(school_scope) > 0) compliance_den else NA_real_,
    compliance = if (compliance_den > 0) sum(school_scope$schools_conducted) / compliance_den else NA_real_,
    compliance_districts = nrow(school_scope),
    coverage_numerator = coverage_num,
    coverage_denominator = coverage_den,
    coverage_denominator_display = if (nrow(pop_scope) > 0) coverage_den else NA_real_,
    coverage = if (coverage_den > 0) coverage_num / coverage_den else NA_real_,
    # Report-based balance within the same valid-denominator districts as
    # coverage. Undefined when the denominator is absent or exceeded.
    unvaccinated = if (coverage_den > 0 && coverage_num <= coverage_den) coverage_den - coverage_num else NA_real_,
    coverage_districts = nrow(pop_scope),
    vaccinated_outside_rate = sum(rows$vaccinated[is.na(rows$eligible_population)])
  )
}

# Daily rows are the atomic fact table; week and month are rolled up from them,
# so the three grains cannot disagree.
period_key <- function(dates, grain) {
  switch(grain,
    day = format(dates, "%Y-%m-%d"),
    week = format(as.Date(cut(dates, "week")), "%Y-%m-%d"),
    month = format(dates, "%Y-%m"),
    stop("unknown grain"))
}

# The axis spans the whole period, so a period without submissions shows as
# zero instead of disappearing between two bars.
trend_axis <- function(snapshot, grain) {
  dates <- snapshot$daily$date
  if (length(dates) == 0) return(character(0))
  from <- min(dates); to <- max(dates)
  seq_dates <- switch(grain,
    day = seq(from, to, by = "day"),
    week = seq(as.Date(cut(from, "week")), to, by = "week"),
    month = seq(as.Date(cut(from, "month")), to, by = "month"))
  unique(period_key(seq_dates, grain))
}

trend_data <- function(snapshot, codes, grain = c("week", "month", "day")) {
  grain <- match.arg(grain)
  axis <- trend_axis(snapshot, grain)
  out <- data.frame(period = axis, reports = rep(0L, length(axis)), vaccinated = rep(0L, length(axis)),
    stringsAsFactors = FALSE)
  rows <- snapshot$daily[snapshot$daily$code %in% codes, , drop = FALSE]
  if (nrow(rows) > 0 && length(axis) > 0) {
    key <- period_key(rows$date, grain)
    reports <- tapply(rows$reports, key, sum)
    vaccinated <- tapply(rows$vaccinated, key, sum)
    hit <- match(out$period, names(reports))
    out$reports <- ifelse(is.na(hit), 0L, as.integer(reports[hit]))
    out$vaccinated <- ifelse(is.na(hit), 0L, as.integer(vaccinated[hit]))
  }
  out
}

breakdown <- function(rows, region, province, district = ALL_DISTRICTS) {
  level <- breakdown_level(region, province, district)
  groups <- split(seq_len(nrow(rows)), rows[[level]])
  out <- do.call(rbind, lapply(names(groups), function(key) {
    t <- scope_totals(rows[groups[[key]], , drop = FALSE])
    data.frame(
      name = key,
      district_total = t$district_total,
      district_reporting = t$district_reporting,
      target_schools = t$compliance_denominator,
      schools_conducted = t$schools_conducted,
      compliance = t$compliance,
      eligible_population = t$coverage_denominator,
      vaccinated = t$vaccinated,
      coverage = t$coverage,
      # Numerators travel with each area so a pooled "Other" rate can be
      # recomputed from sums, never averaged.
      coverage_numerator = t$coverage_numerator,
      compliance_numerator = t$compliance_numerator,
      stringsAsFactors = FALSE
    )
  }))
  out <- out[order(-out$vaccinated, out$name), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "level") <- level
  out
}

# Overview bar: the next level down, by doses reported. Long lists keep the
# `limit - 1` largest areas and fold the rest into one "Other" bar whose counts
# and rates are recomputed from pooled sums, so all bars still add to the scope.
bar_data <- function(b, limit = 18L) {
  b <- b[order(-b$vaccinated, b$name), , drop = FALSE]
  b$is_other <- FALSE
  rownames(b) <- NULL
  if (nrow(b) <= limit) return(b)
  keep <- b[seq_len(limit - 1L), , drop = FALSE]
  rest <- b[limit:nrow(b), , drop = FALSE]
  comp_den <- sum(rest$target_schools)
  cov_den <- sum(rest$eligible_population)
  other <- data.frame(
    name = paste0("Other (", nrow(rest), " areas)"),
    district_total = sum(rest$district_total),
    district_reporting = sum(rest$district_reporting),
    target_schools = comp_den,
    schools_conducted = sum(rest$schools_conducted),
    compliance = if (comp_den > 0) sum(rest$compliance_numerator) / comp_den else NA_real_,
    eligible_population = cov_den,
    vaccinated = sum(rest$vaccinated),
    coverage = if (cov_den > 0) sum(rest$coverage_numerator) / cov_den else NA_real_,
    coverage_numerator = sum(rest$coverage_numerator),
    compliance_numerator = sum(rest$compliance_numerator),
    is_other = TRUE,
    stringsAsFactors = FALSE
  )
  out <- rbind(keep, other)
  rownames(out) <- NULL
  out
}

flag_summary <- function(rows) {
  flags <- unlist(rows$flags)
  if (length(flags) == 0) return(data.frame(flag = character(0), districts = integer(0)))
  tab <- table(flags)
  data.frame(flag = names(tab), districts = as.integer(tab), stringsAsFactors = FALSE)
}

number_label <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
percent_label <- function(x, digits = 1) {
  ifelse(is.na(x), "N/A", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}
