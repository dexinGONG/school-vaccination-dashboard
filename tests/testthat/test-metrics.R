root <- normalizePath(file.path("..", ".."))
source(file.path(root, "app", "R", "metrics.R"))

fixture <- function() {
  district <- data.frame(
    code = c("010101", "010102", "010201", "020101"),
    region = c("North", "North", "North", "South"),
    province = c("Alpha", "Alpha", "Beta", "Gamma"),
    name = c("D1", "D2", "D3", "D4"),
    eligible_population = c(100, NA, 50, 200),
    target_schools = c(4, 2, NA, 5),
    schools_conducted = c(3L, 2L, 1L, 6L),
    vaccinated = c(60L, 30L, 60L, 80L),
    reports_submitted = c(4L, 2L, 1L, 0L),
    stringsAsFactors = FALSE
  )
  district$flags <- I(list(list(), list("missing_population_denominator"),
    list("missing_school_denominator", "vaccinated_gt_eligible_population"), list("conducted_gt_target_schools")))
  daily <- data.frame(code = c("010101", "010101", "010102", "010201"),
    date = as.Date(c("2026-08-03", "2026-08-12", "2026-08-04", "2026-09-01")),
    reports = c(2L, 2L, 2L, 1L), vaccinated = c(40L, 20L, 30L, 60L))
  list(metadata = list(), district = district, daily = daily)
}

test_that("counts cover every district but rates use the same-scope numerator", {
  t <- scope_totals(fixture()$district)
  expect_equal(t$vaccinated, 230)
  # Coverage excludes D2 (no eligible population) from numerator and denominator.
  expect_equal(t$coverage_numerator, 200)
  expect_equal(t$coverage_denominator, 350)
  expect_equal(t$coverage, 200 / 350)
  expect_equal(t$vaccinated_outside_rate, 30)
  # School coverage excludes D3 (no target schools).
  expect_equal(t$compliance_numerator, 11)
  expect_equal(t$compliance_denominator, 11)
  expect_equal(t$district_reporting, 3)
})

test_that("a missing denominator is N/A, never zero", {
  t <- scope_totals(fixture()$district[2, ])
  expect_true(is.na(t$coverage))
  expect_true(is.na(t$coverage_denominator_display))
  expect_true(is.na(t$unvaccinated))
  expect_equal(rate_with_parts(t$coverage, t$coverage_numerator, t$coverage_denominator), "N/A")
})

test_that("rates above 100% are kept, and the balance is then undefined", {
  t <- scope_totals(fixture()$district[3, , drop = FALSE])
  expect_true(is.na(t$compliance))
  t4 <- scope_totals(fixture()$district[4, , drop = FALSE])
  expect_equal(t4$compliance, 6 / 5)
})

test_that("daily, weekly and monthly trends add up to the same total", {
  s <- fixture()
  codes <- s$district$code
  totals <- vapply(c("day", "week", "month"), function(g) sum(trend_data(s, codes, g)$vaccinated), numeric(1))
  expect_true(all(totals == sum(s$daily$vaccinated)))
  # Empty periods stay on the axis as zero.
  expect_true(any(trend_data(s, codes, "week")$vaccinated == 0))
})

test_that("breakdown drills region -> province -> district", {
  s <- fixture()
  expect_equal(attr(breakdown(s$district, ALL_REGIONS, ALL_PROVINCES), "level"), "region")
  north <- scope_rows(s, "North")
  b <- breakdown(north, "North", ALL_PROVINCES)
  expect_equal(attr(b, "level"), "province")
  expect_equal(sum(b$vaccinated), sum(north$vaccinated))
})

test_that("the folded Other bar pools sums instead of averaging rates", {
  b <- data.frame(name = paste0("A", 1:5), district_total = 1, district_reporting = 1,
    target_schools = c(10, 10, 10, 10, 30), schools_conducted = c(9, 8, 7, 1, 3),
    compliance = c(.9, .8, .7, .1, .1), eligible_population = c(100, 100, 100, 100, 300),
    vaccinated = c(90L, 80L, 70L, 10L, 30L), coverage = c(.9, .8, .7, .1, .1),
    coverage_numerator = c(90, 80, 70, 10, 30), compliance_numerator = c(9, 8, 7, 1, 3))
  out <- bar_data(b, limit = 4)
  expect_equal(nrow(out), 4)
  other <- out[out$is_other, ]
  expect_equal(other$vaccinated, 40)
  expect_equal(other$coverage, 40 / 400)
  expect_equal(sum(out$vaccinated), sum(b$vaccinated))
})

test_that("filter options follow code order", {
  s <- fixture()
  s$district$region <- c("Zed", "Zed", "Zed", "Ana")
  expect_equal(region_choices(s), c(ALL_REGIONS, "Zed", "Ana"))
})

test_that("flag summary counts districts per flag", {
  f <- flag_summary(fixture()$district)
  expect_equal(f$districts[f$flag == "missing_school_denominator"], 1)
  expect_equal(nrow(f), 4)
})
