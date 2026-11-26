root <- normalizePath(file.path("..", ".."))
source(file.path(root, "data-raw", "build_snapshot.R"))
source(file.path(root, "app", "R", "metrics.R"))

src <- read_sources(file.path(root, "data", "synthetic"))
built <- build_snapshot(src)
snap_path <- file.path(root, "app", "data", "snapshot.json")

test_that("the committed snapshot matches a fresh build", {
  tmp <- tempfile(fileext = ".json")
  write_snapshot(built, tmp)
  expect_identical(unname(tools::md5sum(tmp)), unname(tools::md5sum(snap_path)))
})

test_that("the snapshot reconciles to the source rows", {
  s <- load_snapshot(snap_path)
  dc <- s$district_cohort
  expect_equal(sum(dc$vacc_d1) + sum(dc$vacc_d2), sum(src$reports$vaccinated))
  expect_equal(sum(dc$reports), nrow(src$reports))
  expect_equal(sum(s$daily$vaccinated), sum(src$reports$vaccinated))
  expect_equal(sum(dc$aefi_nonserious) + sum(dc$aefi_serious), nrow(src$aefi))
  expect_equal(nrow(dc), nrow(src$districts) * length(unique(src$targets$cohort_year)))
  for (c in unique(src$targets$cohort_year)) {
    r <- src$reports[src$reports$cohort_year == c & src$reports$dose == 1, ]
    expect_equal(sum(dc$refused[dc$cohort == c]), sum(r$refused))
    expect_equal(sum(dc$no_consent[dc$cohort == c]), sum(r$no_consent))
  }
})

test_that("the snapshot carries no school- or report-level identifiers", {
  raw <- jsonlite::fromJSON(snap_path)
  fields <- unlist(lapply(raw[c("districts", "district_cohort", "daily", "school_type", "aefi", "stock")], names))
  expect_false(any(c("school_id", "school_name", "report_id", "aefi_id") %in% fields))
})

test_that("every injected anomaly is flagged and kept as recorded", {
  s <- load_snapshot(snap_path)
  cur <- s$district_cohort[s$district_cohort$cohort == s$metadata$current_cohort, ]
  found <- unique(unlist(cur$flags))
  expect_true(all(s$checks$id %in% found))
  expect_equal(sum(is.na(cur$eligible)), 3)
  expect_false(any(cur$eligible == 0, na.rm = TRUE))
  # Negative corrections are summed, not dropped.
  expect_true(any(src$reports$vaccinated < 0))
})

test_that("stock balances are internally consistent", {
  st <- src$stock
  expect_equal(st$closing, st$opening + st$received - st$administered - st$wasted)
  expect_true(all(st$closing >= 0))
})
