# Data access and metric layer.
#
# Reads only app/data/snapshot.json (aggregate-only, built by
# data-raw/build_snapshot.R). Everything the pages show is computed here.
#
# Rules behind every figure:
# - Counts include every district in scope. A rate pools its numerator and
#   denominator over only the districts that have that denominator.
# - A missing denominator is N/A, never zero. Rates above 100% are not capped.
# - Areas are compared through pooled sums; percentages are never averaged.

ALL_REGIONS <- "All regions"
ALL_PROVINCES <- "All provinces"
ALL_DISTRICTS <- "All districts"

STATUS_LEVELS <- c("On track", "At risk", "Off track", "Met target", "Below target")

frame <- function(x) {
  lists <- vapply(x, is.list, logical(1))
  out <- as.data.frame(x[!lists], stringsAsFactors = FALSE)
  for (n in names(x)[lists]) out[[n]] <- I(lapply(x[[n]], as.character))
  out
}

load_snapshot <- function(path) {
  if (!file.exists(path)) return(NULL)
  raw <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  s <- list(
    metadata = raw$metadata,
    rounds = frame(raw$rounds),
    checks = frame(raw$checks),
    districts = frame(raw$districts),
    district_cohort = frame(raw$district_cohort),
    daily = frame(raw$daily),
    school_type = frame(raw$school_type),
    aefi = frame(raw$aefi),
    stock = frame(raw$stock)
  )
  s$daily$date <- as.Date(s$daily$date)
  s$rounds$start <- as.Date(s$rounds$start)
  s$rounds$end <- as.Date(s$rounds$end)
  s$metadata$as_of <- as.Date(s$metadata$as_of)
  for (col in c("eligible", "target_schools")) s$district_cohort[[col]] <- as.numeric(s$district_cohort[[col]])
  s
}

round_info <- function(snapshot, cohort, dose = 1) {
  r <- snapshot$rounds[snapshot$rounds$cohort == cohort & snapshot$rounds$dose == dose, ]
  as_of <- snapshot$metadata$as_of
  list(start = r$start, end = r$end, open = as_of >= r$start && as_of < r$end,
    started = as_of >= r$start, days_left = max(0, as.integer(r$end - as_of)))
}

# ---- Scope ------------------------------------------------------------------
order_by_code <- function(rows, col) unique(rows[[col]][order(rows$code)])

region_choices <- function(snapshot) c(ALL_REGIONS, order_by_code(snapshot$districts, "region"))

province_choices <- function(snapshot, region) {
  d <- snapshot$districts
  if (!identical(region, ALL_REGIONS)) d <- d[d$region == region, , drop = FALSE]
  c(ALL_PROVINCES, order_by_code(d, "province"))
}

district_choices <- function(snapshot, region, province) {
  d <- snapshot$districts
  if (!identical(region, ALL_REGIONS)) d <- d[d$region == region, , drop = FALSE]
  if (!identical(province, ALL_PROVINCES)) d <- d[d$province == province, , drop = FALSE]
  c(ALL_DISTRICTS, order_by_code(d, "name"))
}

scope_codes <- function(snapshot, region = ALL_REGIONS, province = ALL_PROVINCES, district = ALL_DISTRICTS) {
  d <- snapshot$districts
  if (!identical(region, ALL_REGIONS)) d <- d[d$region == region, , drop = FALSE]
  if (!identical(province, ALL_PROVINCES)) d <- d[d$province == province, , drop = FALSE]
  if (!identical(district, ALL_DISTRICTS)) d <- d[d$name == district, , drop = FALSE]
  d$code
}

scope_label <- function(region, province, district = ALL_DISTRICTS) {
  if (!identical(district, ALL_DISTRICTS)) return(district)
  if (!identical(province, ALL_PROVINCES)) return(province)
  if (!identical(region, ALL_REGIONS)) return(region)
  "National"
}

breakdown_level <- function(region, province, district = ALL_DISTRICTS) {
  if (!identical(province, ALL_PROVINCES) || !identical(district, ALL_DISTRICTS)) return("name")
  if (!identical(region, ALL_REGIONS)) return("province")
  "region"
}

# A tooltip rate discloses its same-scope numerator and denominator.
rate_with_parts <- function(rate, numerator, denominator) {
  if (is.na(rate) || is.na(denominator) || denominator <= 0) return("N/A")
  paste0(formatC(100 * rate, format = "f", digits = 1), "% \u00b7 ",
    number_label(numerator), " / ", number_label(denominator))
}

level_label <- function(level) switch(level, region = "Region", province = "Province", "District")

# District facts for one cohort, joined to geography, with the recent-pace
# fields the projection needs.
cohort_rows <- function(snapshot, codes, cohort) {
  dc <- snapshot$district_cohort
  rows <- dc[dc$cohort == cohort & dc$code %in% codes, , drop = FALSE]
  rows <- merge(rows, snapshot$districts[, c("code", "region", "province", "name", "urbanicity")], by = "code")
  info <- round_info(snapshot, cohort, 1)
  as_of <- snapshot$metadata$as_of
  d <- snapshot$daily[snapshot$daily$cohort == cohort & snapshot$daily$dose == 1 & snapshot$daily$code %in% rows$code, ]
  # Pace: doses in the four weeks before the latest week, which is still filling
  # in because of reporting lag.
  window_end <- as_of - 7
  recent <- tapply(d$vaccinated[d$date > window_end - 28 & d$date <= window_end],
    d$code[d$date > window_end - 28 & d$date <= window_end], sum)
  week_ago <- tapply(d$vaccinated[d$date <= as_of - 7], d$code[d$date <= as_of - 7], sum)
  rows$recent_28d <- if (info$open) as.numeric(recent[rows$code]) else 0
  rows$recent_28d[is.na(rows$recent_28d)] <- 0
  rows$vacc_week_ago <- as.numeric(week_ago[rows$code])
  rows$vacc_week_ago[is.na(rows$vacc_week_ago)] <- 0
  rows$confidence <- district_confidence(rows)
  rows[order(rows$code), , drop = FALSE]
}

# Data confidence (0-100): timeliness 40%, validity 40%, completeness 20%.
district_confidence <- function(rows) {
  timely <- ifelse(rows$reports_dated > 0, rows$reports_timely / rows$reports_dated, NA)
  n_flags <- vapply(rows$flags, function(f) sum(f != "late_reporting"), numeric(1))
  validity <- pmax(0, 1 - 0.25 * n_flags)
  complete <- (as.numeric(!is.na(rows$eligible)) + as.numeric(!is.na(rows$target_schools))) / 2
  score <- 100 * (0.4 * timely + 0.4 * validity + 0.2 * complete)
  ifelse(rows$reports > 0, score, NA)
}

confidence_band <- function(score) {
  score <- round(score)
  ifelse(is.na(score), "No data", ifelse(score >= 85, "High", ifelse(score >= 70, "Medium", "Low")))
}

projection_status <- function(projected, target, open) {
  if (is.na(projected)) return(NA_character_)
  if (!open) return(if (projected >= target) "Met target" else "Below target")
  if (projected >= target) "On track" else if (projected >= target - 0.15) "At risk" else "Off track"
}

# ---- Totals ------------------------------------------------------------------
scope_totals <- function(rows, snapshot = NULL, cohort = NULL) {
  pop <- rows[!is.na(rows$eligible), , drop = FALSE]
  sch <- rows[!is.na(rows$target_schools), , drop = FALSE]
  den <- sum(pop$eligible)
  num <- sum(pop$vacc_d1)
  target <- if (!is.null(snapshot)) snapshot$metadata$target_coverage else 0.9
  info <- if (!is.null(snapshot)) round_info(snapshot, cohort, 1) else list(open = FALSE, days_left = 0, end = NA)
  rate_day <- sum(pop$recent_28d %||% 0) / 28
  projected_num <- num + rate_day * info$days_left
  doses <- sum(rows$vacc_d1) + sum(rows$vacc_d2)
  scores <- rows$confidence %||% rep(NA_real_, nrow(rows))
  w <- ifelse(is.na(scores), 0, rows$reports)
  t <- list(
    district_total = nrow(rows),
    district_reporting = sum(rows$reports > 0),
    reports = sum(rows$reports),
    vaccinated = sum(rows$vacc_d1),
    vaccinated_d2 = sum(rows$vacc_d2),
    coverage_numerator = num,
    coverage_denominator = den,
    coverage_districts = nrow(pop),
    coverage = if (den > 0) num / den else NA_real_,
    coverage_week_ago = if (den > 0) sum(pop$vacc_week_ago %||% 0) / den else NA_real_,
    vaccinated_outside_rate = sum(rows$vacc_d1[is.na(rows$eligible)]),
    target = target,
    target_gap = if (den > 0) max(0, ceiling(target * den - num)) else NA_real_,
    unvaccinated = if (den > 0 && num <= den) den - num else NA_real_,
    schools_reached = sum(rows$schools_reached),
    compliance_numerator = sum(sch$schools_reached),
    compliance_denominator = sum(sch$target_schools),
    compliance_districts = nrow(sch),
    compliance = if (sum(sch$target_schools) > 0) sum(sch$schools_reached) / sum(sch$target_schools) else NA_real_,
    # Funnel for girls on the roll at schools that held a dose-1 session.
    on_roll = sum(rows$on_roll_d1),
    no_consent = sum(rows$no_consent), refused = sum(rows$refused),
    absent = sum(rows$absent), deferred = sum(rows$deferred),
    refusal_rate = if (sum(rows$on_roll_d1) > 0) sum(rows$refused) / sum(rows$on_roll_d1) else NA_real_,
    # Dose 2: completion among girls who had dose 1 in the same districts.
    completion = if (sum(rows$vacc_d1) > 0 && sum(rows$on_roll_d2) > 0) sum(rows$vacc_d2) / sum(rows$vacc_d1) else NA_real_,
    full_coverage = if (den > 0 && sum(rows$on_roll_d2) > 0) sum(pop$vacc_d2) / den else NA_real_,
    aefi_nonserious = sum(rows$aefi_nonserious),
    aefi_serious = sum(rows$aefi_serious),
    aefi_rate = if (doses > 0) 1e5 * (sum(rows$aefi_nonserious) + sum(rows$aefi_serious)) / doses else NA_real_,
    timeliness = if (sum(rows$reports_dated) > 0) sum(rows$reports_timely) / sum(rows$reports_dated) else NA_real_,
    confidence = if (sum(w) > 0) sum(scores * w, na.rm = TRUE) / sum(w) else NA_real_,
    flagged_districts = sum(lengths(rows$flags) > 0),
    round_open = info$open,
    days_left = info$days_left,
    round_end = info$end,
    pace_week = rate_day * 7,
    projected = if (den > 0) (if (info$open) projected_num / den else num / den) else NA_real_,
    required_week = if (den > 0 && info$open && info$days_left > 0) max(0, (target * den - num) / (info$days_left / 7)) else NA_real_
  )
  t$status <- projection_status(t$projected, target, info$open)
  t
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# Next-level breakdown with the same rules as the scope totals.
breakdown <- function(rows, level, snapshot, cohort, previous = NULL) {
  groups <- split(seq_len(nrow(rows)), rows[[level]])
  out <- do.call(rbind, lapply(names(groups), function(key) {
    part <- rows[groups[[key]], , drop = FALSE]
    t <- scope_totals(part, snapshot, cohort)
    prev <- if (!is.null(previous)) scope_totals(previous[previous[[level]] == key, , drop = FALSE]) else NULL
    data.frame(
      name = key, code = min(part$code),
      district_total = t$district_total, district_reporting = t$district_reporting,
      eligible = t$coverage_denominator, vaccinated = t$vaccinated,
      coverage = t$coverage, coverage_numerator = t$coverage_numerator,
      projected = t$projected, status = t$status %||% NA_character_,
      target_gap = t$target_gap,
      target_schools = t$compliance_denominator, schools_reached = t$schools_reached,
      compliance = t$compliance, compliance_numerator = t$compliance_numerator,
      refusal_rate = t$refusal_rate,
      completion_prev = if (!is.null(prev)) prev$completion else NA_real_,
      aefi_serious = t$aefi_serious,
      confidence = t$confidence,
      timeliness = t$timeliness,
      flagged = t$flagged_districts,
      stringsAsFactors = FALSE)
  }))
  out <- out[order(out$code), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "level") <- level
  out
}

# Overview bar: the largest `limit - 1` areas plus one pooled "Other" bar.
bar_data <- function(b, limit = 18L) {
  b <- b[order(-b$vaccinated, b$name), , drop = FALSE]
  b$is_other <- FALSE
  rownames(b) <- NULL
  if (nrow(b) <= limit) return(b)
  keep <- b[seq_len(limit - 1L), , drop = FALSE]
  rest <- b[limit:nrow(b), , drop = FALSE]
  other <- keep[1, , drop = FALSE]
  other$name <- paste0("Other (", nrow(rest), " areas)")
  for (col in c("district_total", "district_reporting", "eligible", "vaccinated", "coverage_numerator",
    "target_schools", "schools_reached", "compliance_numerator", "aefi_serious", "flagged")) other[[col]] <- sum(rest[[col]])
  other$timeliness <- NA_real_
  other$coverage <- if (other$eligible > 0) other$coverage_numerator / other$eligible else NA_real_
  other$compliance <- if (other$target_schools > 0) other$compliance_numerator / other$target_schools else NA_real_
  other[, c("projected", "refusal_rate", "completion_prev", "confidence", "target_gap")] <- NA
  other$status <- NA_character_
  other$is_other <- TRUE
  out <- rbind(keep, other)
  rownames(out) <- NULL
  out
}

# ---- Time --------------------------------------------------------------------
period_key <- function(dates, grain) {
  switch(grain,
    day = format(dates, "%Y-%m-%d"),
    week = format(as.Date(cut(dates, "week")), "%Y-%m-%d"),
    month = format(dates, "%Y-%m"),
    stop("unknown grain"))
}

# Doses by session date for one cohort and dose, on an axis that spans the
# round so empty periods show as zero. Daily rows are the only fact table, so
# day, week and month always add up to the same total.
trend_data <- function(snapshot, codes, cohort, dose = 1, grain = c("week", "month", "day")) {
  grain <- match.arg(grain)
  info <- round_info(snapshot, cohort, dose)
  to <- min(info$end, snapshot$metadata$as_of)
  if (!info$started) return(data.frame(period = character(0), vaccinated = integer(0), reports = integer(0)))
  days <- seq(info$start, to, by = "day")
  axis <- unique(period_key(days, grain))
  d <- snapshot$daily[snapshot$daily$cohort == cohort & snapshot$daily$dose == dose & snapshot$daily$code %in% codes, ]
  out <- data.frame(period = axis, vaccinated = 0L, reports = 0L, stringsAsFactors = FALSE)
  if (nrow(d)) {
    key <- period_key(d$date, grain)
    v <- tapply(d$vaccinated, key, sum); r <- tapply(d$reports, key, sum)
    hit <- match(out$period, names(v))
    out$vaccinated <- ifelse(is.na(hit), 0L, as.integer(v[hit]))
    out$reports <- ifelse(is.na(hit), 0L, as.integer(r[hit]))
  }
  out
}

# Cumulative dose-1 coverage by week of the round, for each cohort, using each
# cohort's own valid-denominator districts. Lets this year be compared with the
# same point in earlier rounds.
cumulative_curves <- function(snapshot, codes) {
  out <- lapply(snapshot$metadata$cohorts, function(c) {
    rows <- snapshot$district_cohort[snapshot$district_cohort$cohort == c & snapshot$district_cohort$code %in% codes, ]
    valid <- rows$code[!is.na(rows$eligible)]
    den <- sum(rows$eligible, na.rm = TRUE)
    info <- round_info(snapshot, c, 1)
    if (den <= 0 || !info$started) return(NULL)
    to <- min(info$end, snapshot$metadata$as_of)
    d <- snapshot$daily[snapshot$daily$cohort == c & snapshot$daily$dose == 1 & snapshot$daily$code %in% valid, ]
    weeks <- seq(0, as.integer(to - info$start) %/% 7)
    cum <- vapply(weeks, function(w) sum(d$vaccinated[d$date < info$start + 7 * (w + 1)]), numeric(1))
    data.frame(cohort = c, week = weeks + 1, coverage = cum / den)
  })
  do.call(rbind, out)
}

# Area x week heatmap of cumulative coverage for the open (or latest) round.
coverage_heatmap <- function(snapshot, rows, level, cohort) {
  info <- round_info(snapshot, cohort, 1)
  to <- min(info$end, snapshot$metadata$as_of)
  weeks <- seq(info$start, to, by = "week")
  pop <- rows[!is.na(rows$eligible), , drop = FALSE]
  d <- snapshot$daily[snapshot$daily$cohort == cohort & snapshot$daily$dose == 1 & snapshot$daily$code %in% pop$code, ]
  d$group <- pop[[level]][match(d$code, pop$code)]
  groups <- unique(pop[[level]][order(pop$code)])
  den <- tapply(pop$eligible, pop[[level]], sum)
  cells <- expand.grid(week = seq_along(weeks), group = groups, stringsAsFactors = FALSE)
  cells$coverage <- mapply(function(w, g) {
    sum(d$vaccinated[d$group == g & d$date < weeks[w] + 7]) / den[[g]]
  }, cells$week, cells$group)
  list(cells = cells, weeks = format(weeks, "%d %b"), groups = groups)
}

# ---- Equity, safety, supply --------------------------------------------------
equity_urbanicity <- function(rows) {
  out <- lapply(c("Urban", "Rural", "Remote"), function(u) {
    part <- rows[rows$urbanicity == u, , drop = FALSE]
    t <- scope_totals(part)
    data.frame(group = u, districts = nrow(part), eligible = t$coverage_denominator,
      vaccinated = t$coverage_numerator, coverage = t$coverage, refusal_rate = t$refusal_rate)
  })
  out <- do.call(rbind, out)
  out[out$districts > 0, , drop = FALSE]
}

equity_school_type <- function(snapshot, codes, cohort) {
  s <- snapshot$school_type[snapshot$school_type$cohort == cohort & snapshot$school_type$code %in% codes, ]
  if (!nrow(s)) return(data.frame(group = character(0), enrolled = numeric(0), vaccinated = numeric(0), coverage = numeric(0)))
  out <- stats::aggregate(cbind(enrolled, vaccinated) ~ school_type, s, sum)
  data.frame(group = out$school_type, enrolled = out$enrolled, vaccinated = out$vaccinated,
    coverage = out$vaccinated / out$enrolled)
}

aefi_breakdown <- function(snapshot, codes, cohort) {
  a <- snapshot$aefi[snapshot$aefi$cohort == cohort & snapshot$aefi$code %in% codes, ]
  if (!nrow(a)) return(data.frame(severity = character(0), category = character(0), n = integer(0)))
  out <- stats::aggregate(n ~ severity + category, a, sum)
  out[order(out$severity != "Serious", -out$n), ]
}

# Weeks of stock left at the latest month's closing balance, at the pace of the
# last four weeks of sessions (both doses).
stock_status <- function(snapshot, codes) {
  st <- snapshot$stock[snapshot$stock$code %in% codes, ]
  if (!nrow(st)) return(NULL)
  latest <- max(st$month)
  last <- st[st$month == latest, ]
  as_of <- snapshot$metadata$as_of
  d <- snapshot$daily[snapshot$daily$code %in% codes & snapshot$daily$date > as_of - 28, ]
  use <- tapply(d$vaccinated, d$code, sum) / 4
  last$weekly_use <- as.numeric(use[last$code]); last$weekly_use[is.na(last$weekly_use)] <- 0
  last$weeks_of_stock <- ifelse(last$weekly_use > 0, last$closing / last$weekly_use, Inf)
  monthly <- stats::aggregate(cbind(received, administered, wasted, closing) ~ month, st, sum)
  list(
    districts = last,
    monthly = monthly,
    at_risk = sum(last$weeks_of_stock < 2),
    wastage = sum(st$wasted) / max(1, sum(st$administered) + sum(st$wasted)),
    month = latest
  )
}

# Dose 1 funnel over the districts that have an eligible population, so every
# step shares one scope.
funnel_data <- function(rows) {
  pop <- rows[!is.na(rows$eligible), , drop = FALSE]
  if (!nrow(pop) || sum(pop$eligible) <= 0) return(NULL)
  on_roll <- sum(pop$on_roll_d1)
  consent <- on_roll - sum(pop$no_consent)
  consented <- consent - sum(pop$refused)
  present <- consented - sum(pop$absent)
  vaccinated <- sum(pop$vacc_d1)
  data.frame(
    step = c("Eligible girls", "On the roll at schools reached", "Consent form returned",
      "Parent consented", "Present on the day", "Vaccinated"),
    value = c(sum(pop$eligible), on_roll, consent, consented, present, vaccinated),
    drop = c(NA, sum(pop$eligible) - on_roll, sum(pop$no_consent), sum(pop$refused), sum(pop$absent), present - vaccinated),
    drop_label = c("", "at schools not yet reached", "no consent form", "refused", "absent", "deferred or other"),
    colour = c("#0B5560", "#2A8A93", "#3F9CA3", "#5FB3B5", "#7FC5C4", "#0E7C86"),
    stringsAsFactors = FALSE)
}

reasons_by_area <- function(rows, level) {
  groups <- split(seq_len(nrow(rows)), rows[[level]])
  out <- do.call(rbind, lapply(names(groups), function(key) {
    p <- rows[groups[[key]], , drop = FALSE]
    roll <- sum(p$on_roll_d1)
    data.frame(name = key, code = min(p$code), on_roll = roll,
      no_consent = if (roll > 0) sum(p$no_consent) / roll else NA,
      refused = if (roll > 0) sum(p$refused) / roll else NA,
      absent = if (roll > 0) sum(p$absent) / roll else NA,
      deferred = if (roll > 0) sum(p$deferred) / roll else NA, stringsAsFactors = FALSE)
  }))
  out <- out[out$on_roll > 0, , drop = FALSE]
  out[order(-(out$no_consent + out$refused + out$absent + out$deferred)), , drop = FALSE]
}

# ---- Data quality ---------------------------------------------------------------
check_results <- function(snapshot, rows) {
  checks <- snapshot$checks
  checks$districts <- vapply(checks$id, function(id) sum(vapply(rows$flags, function(f) id %in% f, logical(1))), integer(1))
  checks$names <- I(lapply(checks$id, function(id) rows$name[vapply(rows$flags, function(f) id %in% f, logical(1))]))
  checks
}

# ---- Narrative -------------------------------------------------------------------
pct <- function(x, digits = 0) if (is.na(x)) "N/A" else paste0(formatC(100 * x, format = "f", digits = digits), "%")
pts <- function(x) paste0(if (x >= 0) "+" else "−", formatC(abs(100 * x), format = "f", digits = 1), " pts")

summary_points <- function(t, areas, level_name, prev, stock, scope) {
  pts_list <- list()
  if (!is.na(t$coverage)) {
    gap <- t$target - t$coverage
    pts_list$coverage <- sprintf("Dose 1 coverage %s %s %s (%s girls), %s the %s target%s",
      if (scope == "National") "nationally" else paste("in", scope),
      if (isTRUE(t$round_open)) "is" else "closed at",
      pct(t$coverage, 1), number_label(t$coverage_numerator),
      if (gap > 0) paste(formatC(100 * gap, format = "f", digits = 1), "points below") else "meeting",
      pct(t$target),
      if (isTRUE(t$round_open)) paste0(", ", pts(t$coverage - t$coverage_week_ago), " in the last week.") else ".")
  }
  if (isTRUE(t$round_open) && !is.na(t$projected)) {
    pts_list$pace <- sprintf("At the recent pace of about %s girls a week, the round closes on %s at roughly %s. Reaching %s needs about %s a week.",
      number_label(round(t$pace_week, -1)), format(t$round_end, "%d %b"), pct(t$projected),
      pct(t$target), number_label(round(t$required_week, -1)))
  }
  if (!is.null(areas) && nrow(areas) > 1) {
    off <- areas[areas$status %in% c("Off track", "At risk"), , drop = FALSE]
    low <- areas[order(areas$coverage), , drop = FALSE][1:min(2, nrow(areas)), ]
    pts_list$areas <- sprintf("%d of %d %ss are not on track. Lowest coverage: %s.",
      nrow(off), nrow(areas), tolower(level_name),
      paste(sprintf("%s (%s)", low$name, vapply(low$coverage, pct, character(1))), collapse = " and "))
    hes <- areas[which.max(areas$refusal_rate), ]
    if (length(hes$name) && !is.na(t$refusal_rate) && t$refusal_rate > 0) {
      pts_list$refusal <- sprintf("Parental refusal is highest in %s: %s of girls on the roll, %.1f× the %s rate.",
        hes$name, pct(hes$refusal_rate, 1), hes$refusal_rate / t$refusal_rate, tolower(if (scope == "National") "national" else "area"))
    }
  }
  if (!is.null(prev) && !is.na(prev$completion)) {
    pts_list$completion <- sprintf("Previous cohort: %s of girls who had dose 1 completed dose 2.", pct(prev$completion, 1))
  }
  pts_list$safety <- sprintf("%s serious and %s non-serious adverse events reported for this cohort (%s per 100,000 doses).",
    number_label(t$aefi_serious), number_label(t$aefi_nonserious),
    if (is.na(t$aefi_rate)) "N/A" else formatC(t$aefi_rate, format = "f", digits = 0))
  if (!is.null(stock)) {
    pts_list$stock <- sprintf("%d district%s ha%s under two weeks of vaccine stock.", stock$at_risk,
      if (stock$at_risk == 1) "" else "s", if (stock$at_risk == 1) "s" else "ve")
  }
  pts_list
}

number_label <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
percent_label <- function(x, digits = 1) {
  ifelse(is.na(x), "N/A", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}
