root <- normalizePath(file.path("..", ".."))
source(file.path(root, "app", "R", "metrics.R"))

rows_fixture <- function() {
  r <- data.frame(
    code = c("010101", "010102", "010201", "020101"),
    region = c("North", "North", "North", "South"),
    province = c("Alpha", "Alpha", "Beta", "Gamma"),
    name = c("D1", "D2", "D3", "D4"),
    urbanicity = c("Urban", "Rural", "Remote", "Rural"),
    eligible = c(100, NA, 50, 200),
    target_schools = c(4, 2, NA, 5),
    schools_reached = c(3L, 2L, 1L, 6L),
    on_roll_d1 = c(90L, 40L, 70L, 120L),
    vacc_d1 = c(60L, 30L, 60L, 80L),
    refused = c(10L, 2L, 3L, 20L), absent = c(5L, 3L, 2L, 10L),
    deferred = c(1L, 0L, 1L, 2L), no_consent = c(14L, 5L, 4L, 8L),
    on_roll_d2 = c(55L, 30L, 0L, 70L), vacc_d2 = c(50L, 27L, 0L, 60L),
    reports = c(4L, 2L, 1L, 6L), reports_dated = c(4L, 2L, 1L, 6L),
    reports_timely = c(4L, 1L, 0L, 3L), reports_late = c(0L, 1L, 1L, 2L),
    aefi_nonserious = c(1L, 0L, 0L, 2L), aefi_serious = c(0L, 0L, 0L, 1L),
    recent_28d = c(10, 5, 4, 8), vacc_week_ago = c(55, 28, 58, 75),
    stringsAsFactors = FALSE)
  r$flags <- I(list(character(0), "missing_population_denominator",
    c("missing_school_denominator", "vaccinated_gt_eligible_population"), "late_reporting"))
  r$confidence <- district_confidence(r)
  r
}

test_that("counts cover every district but rates use the same-scope numerator", {
  t <- scope_totals(rows_fixture())
  expect_equal(t$vaccinated, 230)
  # D2 has no eligible population: out of coverage numerator and denominator.
  expect_equal(t$coverage_numerator, 200)
  expect_equal(t$coverage_denominator, 350)
  expect_equal(t$coverage, 200 / 350)
  expect_equal(t$vaccinated_outside_rate, 30)
  # D3 has no target school count: out of school coverage.
  expect_equal(t$compliance_numerator, 11)
  expect_equal(t$compliance_denominator, 11)
})

test_that("a missing denominator is N/A, never zero", {
  t <- scope_totals(rows_fixture()[2, ])
  expect_true(is.na(t$coverage))
  expect_true(is.na(t$target_gap))
  expect_true(is.na(t$unvaccinated))
  expect_equal(rate_with_parts(t$coverage, t$coverage_numerator, t$coverage_denominator), "N/A")
})

test_that("rates above 100% are kept and the unvaccinated balance is then undefined", {
  t <- scope_totals(rows_fixture()[3, ])
  expect_equal(t$coverage, 60 / 50)
  expect_true(is.na(t$unvaccinated))
  expect_equal(t$target_gap, 0)
})

test_that("target gap, completion, refusal and AEFI rate follow their definitions", {
  t <- scope_totals(rows_fixture())
  expect_equal(t$target_gap, ceiling(0.9 * 350 - 200))
  expect_equal(t$completion, 137 / 230)
  expect_equal(t$refusal_rate, 35 / 320)
  expect_equal(t$aefi_rate, 1e5 * 4 / (230 + 137))
  expect_equal(t$timeliness, 8 / 13)
})

test_that("data confidence ignores late reporting in validity and needs reports", {
  r <- rows_fixture()
  # D1: all on time, no flags, both targets -> 100.
  expect_equal(r$confidence[1], 100)
  # D3: none on time, two flags (validity 0.5), one target missing.
  expect_equal(r$confidence[3], 100 * (0 + 0.4 * 0.5 + 0.2 * 0.5))
  r$reports[1] <- 0L
  expect_true(is.na(district_confidence(r)[1]))
  expect_equal(confidence_band(c(85, 70, 50, NA)), c("High", "Medium", "Low", "No data"))
})

test_that("projection status bands are relative to the target", {
  expect_equal(projection_status(0.92, 0.9, TRUE), "On track")
  expect_equal(projection_status(0.80, 0.9, TRUE), "At risk")
  expect_equal(projection_status(0.70, 0.9, TRUE), "Off track")
  expect_equal(projection_status(0.70, 0.9, FALSE), "Below target")
  expect_equal(projection_status(0.95, 0.9, FALSE), "Met target")
})

test_that("the funnel shares one scope and ends at reported vaccinations", {
  f <- funnel_data(rows_fixture())
  # D2 (no eligible population) is excluded from every step.
  expect_equal(f$value[1], 350)
  expect_equal(f$value[2], 90 + 70 + 120)
  expect_equal(f$value[6], 200)
  expect_equal(f$drop[3], 14 + 4 + 8)
  expect_true(all(diff(f$value[2:5]) <= 0))
})

test_that("the folded Other bar pools sums instead of averaging rates", {
  b <- data.frame(name = paste0("A", 1:5), code = sprintf("%06d", 1:5), district_total = 1, district_reporting = 1,
    eligible = c(100, 100, 100, 100, 300), vaccinated = c(90L, 80L, 70L, 10L, 30L),
    coverage = c(.9, .8, .7, .1, .1), coverage_numerator = c(90, 80, 70, 10, 30),
    projected = NA, status = NA, target_gap = NA,
    target_schools = c(10, 10, 10, 10, 30), schools_reached = c(9, 8, 7, 1, 3),
    compliance = c(.9, .8, .7, .1, .1), compliance_numerator = c(9, 8, 7, 1, 3),
    refusal_rate = NA, completion_prev = NA, aefi_serious = 0, confidence = NA, timeliness = NA, flagged = 0)
  out <- bar_data(b, limit = 4)
  other <- out[out$is_other, ]
  expect_equal(other$vaccinated, 40)
  expect_equal(other$coverage, 40 / 400)
  expect_equal(sum(out$vaccinated), sum(b$vaccinated))
})

test_that("equity groups pool their own districts", {
  eq <- equity_urbanicity(rows_fixture())
  rural <- eq[eq$group == "Rural", ]
  # D2 has no eligible population, so rural coverage uses D4 only.
  expect_equal(rural$coverage, 80 / 200)
  expect_equal(rural$districts, 2)
})

snap <- load_snapshot(file.path(root, "app", "data", "snapshot.json"))
codes <- snap$districts$code

test_that("daily, weekly and monthly trends add up to the same total", {
  totals <- vapply(c("day", "week", "month"), function(g) sum(trend_data(snap, codes, 2025, 1, g)$vaccinated), numeric(1))
  expect_true(all(totals == totals[1]))
  expect_equal(unname(totals[1]), sum(snap$daily$vaccinated[snap$daily$cohort == 2025 & snap$daily$dose == 1]))
})

test_that("breakdowns add back up to the scope total", {
  rows <- cohort_rows(snap, codes, snap$metadata$current_cohort)
  b <- breakdown(rows, "region", snap, snap$metadata$current_cohort)
  expect_equal(sum(b$vaccinated), sum(rows$vacc_d1))
  expect_equal(sum(b$eligible), sum(rows$eligible, na.rm = TRUE))
})

test_that("the heatmap ends at the scope coverage", {
  cur <- snap$metadata$current_cohort
  rows <- cohort_rows(snap, codes, cur)
  hm <- coverage_heatmap(snap, rows, "region", cur)
  last <- hm$cells[hm$cells$week == max(hm$cells$week), ]
  b <- breakdown(rows, "region", snap, cur)
  expect_equal(last$coverage[match(b$name, last$group)], b$coverage)
})

test_that("check results list every check, including the ones that pass", {
  rows <- cohort_rows(snap, codes, snap$metadata$current_cohort)
  ch <- check_results(snap, rows)
  expect_equal(nrow(ch), nrow(snap$checks))
  one <- cohort_rows(snap, codes[1], snap$metadata$current_cohort)
  expect_equal(nrow(check_results(snap, one)), nrow(snap$checks))
})

test_that("filter options follow code order", {
  expect_equal(region_choices(snap)[2], snap$districts$region[order(snap$districts$code)][1])
})
