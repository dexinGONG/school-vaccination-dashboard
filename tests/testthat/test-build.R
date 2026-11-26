root <- normalizePath(file.path("..", ".."))
source(file.path(root, "data-raw", "build_snapshot.R"))
source(file.path(root, "app", "R", "metrics.R"))

sources <- read_sources(file.path(root, "data", "synthetic"))
built <- build_snapshot(sources)

test_that("the committed snapshot matches a fresh build", {
  tmp <- tempfile(fileext = ".json")
  write_snapshot(built, tmp)
  expect_identical(
    unname(tools::md5sum(tmp)),
    unname(tools::md5sum(file.path(root, "app", "data", "snapshot.json"))))
})

test_that("the snapshot reconciles to the source rows", {
  snap <- load_snapshot(file.path(root, "app", "data", "snapshot.json"))
  expect_equal(sum(snap$district$vaccinated), sum(sources$reports$vaccinated_dose1))
  expect_equal(sum(snap$district$reports_submitted), nrow(sources$reports))
  expect_equal(sum(snap$daily$vaccinated), sum(sources$reports$vaccinated_dose1))
  expect_equal(nrow(snap$district), nrow(sources$districts))
})

test_that("the snapshot carries no report-level fields", {
  snap <- jsonlite::fromJSON(file.path(root, "app", "data", "snapshot.json"))
  fields <- c(names(snap$district), names(snap$daily))
  expect_false(any(c("school_name", "report_id") %in% fields))
})

test_that("every injected anomaly is flagged and kept as recorded", {
  snap <- load_snapshot(file.path(root, "app", "data", "snapshot.json"))
  flags <- flag_summary(snap$district)
  expected <- c("missing_population_denominator", "missing_school_denominator",
    "conducted_gt_target_schools", "vaccinated_gt_eligible_population", "negative_count_report",
    "exact_duplicate_report", "school_name_whitespace_duplicate")
  expect_true(all(expected %in% flags$flag))
  expect_equal(sum(is.na(snap$district$eligible_population)), 3)
  # Missing denominators are not turned into zeros.
  expect_false(any(snap$district$eligible_population == 0, na.rm = TRUE))
})
