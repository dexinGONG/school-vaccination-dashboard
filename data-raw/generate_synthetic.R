# Generate the synthetic source data for the demo.
#
# Everything is invented from a fixed seed: a fictional country ("Aurelia")
# laid out on a hexagonal grid, its regions, provinces, districts and schools,
# three school cohorts (2024-2026) of a two-dose HPV programme, session reports
# with reasons for non-vaccination, adverse events following immunization
# (AEFI) and district vaccine stock. No real dataset is read, sampled or
# perturbed.
#
# The data are deliberately imperfect: known data-quality problems are injected
# (see inject_anomalies()) so the dashboard can show how they are surfaced
# instead of silently fixed.
#
# Usage:  Rscript data-raw/generate_synthetic.R
# Output: data/synthetic/*.csv

SEED <- 20260815L
COHORTS <- 2024:2026
AS_OF <- as.Date("2026-11-20")

first_monday <- function(date) date + ((8 - as.integer(format(date, "%u"))) %% 7)
round_window <- function(cohort, dose) {
  if (dose == 1) {
    start <- first_monday(as.Date(sprintf("%d-08-01", cohort)))
    c(start = start, end = start + 130)
  } else {
    start <- first_monday(as.Date(sprintf("%d-02-01", cohort + 1)))
    c(start = start, end = start + 116)
  }
}

# ---- Names ------------------------------------------------------------------
syllables <- c("ar", "bel", "cor", "dan", "el", "fen", "gal", "hal", "ir", "jor",
  "kel", "lan", "mor", "nor", "or", "pel", "quin", "ros", "sel", "tor", "ul",
  "val", "wen", "yar", "zor", "mi", "ta", "ve", "lo", "sa", "ri", "na")

make_names <- function(n, used = character(0)) {
  out <- character(0)
  while (length(out) < n) {
    nm <- paste(sample(syllables, sample(2:3, 1, prob = c(0.65, 0.35)), replace = TRUE), collapse = "")
    nm <- paste0(toupper(substr(nm, 1, 1)), substr(nm, 2, nchar(nm)))
    if (nchar(nm) >= 5 && !(nm %in% c(out, used))) out <- c(out, nm)
  }
  out
}

# ---- Hexagonal geography ----------------------------------------------------
REGIONS <- data.frame(
  region_code = sprintf("%02d", 1:9),
  region = c("Northern Highlands", "Mountain Frontier", "Western Lakes", "Capital Region",
    "Central Plains", "Eastern Coast", "River Delta", "Southern Valley", "Island Provinces"),
  # Seed position in the island's bounding box (0-1, y downwards).
  sx = c(0.48, 0.84, 0.12, 0.53, 0.40, 0.88, 0.14, 0.47, 0.82),
  sy = c(0.10, 0.20, 0.35, 0.47, 0.62, 0.52, 0.78, 0.92, 0.86),
  size = c(42, 30, 35, 16, 45, 50, 46, 38, 28),
  provinces = c(5, 4, 4, 3, 6, 6, 5, 5, 4),
  # Programme strength (logit offset) and vaccine-hesitancy level.
  strength = c(0.0, -0.6, -0.2, 2.0, 0.5, 1.0, 0.2, -0.1, -0.5),
  hesitancy = c(0.07, 0.05, 0.13, 0.05, 0.06, 0.05, 0.08, 0.17, 0.06),
  stringsAsFactors = FALSE
)

hex_xy <- function(q, r) cbind(x = sqrt(3) * (q + r / 2), y = 1.5 * r)

hex_neighbours <- function(q, r) {
  key <- paste(q, r)
  dq <- c(1, 1, 0, -1, -1, 0); dr <- c(0, -1, -1, 0, 1, 1)
  lapply(seq_along(q), function(i) {
    hit <- match(paste(q[i] + dq, r[i] + dr), key)
    hit[!is.na(hit)]
  })
}

make_island <- function(n_cells) {
  R <- 14
  grid <- expand.grid(q = -R:R, r = -R:R)
  grid <- grid[abs(grid$q + grid$r) <= R, ]
  xy <- hex_xy(grid$q, grid$r)
  angle <- atan2(xy[, "y"], xy[, "x"])
  wobble <- 1 + 0.10 * sin(3 * angle + 1) + 0.07 * cos(5 * angle)
  score <- sqrt((xy[, "x"] / 1.05)^2 + (xy[, "y"] / 0.85)^2) / wobble + stats::runif(nrow(grid), 0, 1.2)
  cells <- grid[order(score)[seq_len(n_cells)], ]
  # Keep the largest connected piece.
  nb <- hex_neighbours(cells$q, cells$r)
  comp <- rep(NA_integer_, nrow(cells)); k <- 0L
  for (s in seq_len(nrow(cells))) {
    if (!is.na(comp[s])) next
    k <- k + 1L; queue <- s; comp[s] <- k
    while (length(queue)) {
      v <- queue[1]; queue <- queue[-1]
      nxt <- nb[[v]][is.na(comp[nb[[v]]])]
      comp[nxt] <- k; queue <- c(queue, nxt)
    }
  }
  cells <- cells[comp == as.integer(names(which.max(table(comp)))), ]
  rownames(cells) <- NULL
  cells
}

# Grow contiguous areas from seeds, keeping each near its target share.
grow_areas <- function(nb, allowed, seeds, targets) {
  label <- rep(NA_integer_, length(nb))
  label[seeds] <- seq_along(seeds)
  size <- rep(1, length(seeds))
  repeat {
    open <- which(allowed & is.na(label))
    if (!length(open)) break
    frontier <- lapply(seq_along(seeds), function(k) {
      cand <- unique(unlist(nb[which(label == k)]))
      cand[allowed[cand] & is.na(label[cand])]
    })
    ok <- which(lengths(frontier) > 0)
    if (!length(ok)) break
    k <- ok[which.min(size[ok] / targets[ok])]
    cand <- frontier[[k]]
    compact <- vapply(cand, function(v) sum(label[nb[[v]]] == k, na.rm = TRUE), numeric(1))
    pick <- cand[which.max(compact + stats::runif(length(cand), 0, 1.5))]
    label[pick] <- k
    size[k] <- size[k] + 1
  }
  label
}

spread_seeds <- function(idx, xy, n) {
  seeds <- idx[sample.int(length(idx), 1)]
  while (length(seeds) < n) {
    d <- apply(xy[idx, , drop = FALSE], 1, function(p) min(colSums((t(xy[seeds, , drop = FALSE]) - p)^2)))
    seeds <- c(seeds, idx[which.max(d)])
  }
  seeds
}

build_geography <- function() {
  cells <- make_island(sum(REGIONS$size))
  xy <- hex_xy(cells$q, cells$r)
  nb <- hex_neighbours(cells$q, cells$r)
  bx <- (xy[, "x"] - min(xy[, "x"])) / diff(range(xy[, "x"]))
  by <- (xy[, "y"] - min(xy[, "y"])) / diff(range(xy[, "y"]))
  seeds <- integer(0)
  for (i in seq_len(nrow(REGIONS))) {
    d <- (bx - REGIONS$sx[i])^2 + (by - REGIONS$sy[i])^2
    d[seeds] <- Inf
    seeds <- c(seeds, which.min(d))
  }
  region <- grow_areas(nb, rep(TRUE, nrow(cells)), seeds, REGIONS$size)
  province <- rep(NA_integer_, nrow(cells))
  province_seed <- integer(0)
  for (k in seq_len(nrow(REGIONS))) {
    idx <- which(region == k)
    ps <- spread_seeds(idx, xy, REGIONS$provinces[k])
    lab <- grow_areas(nb, region == k, ps, stats::runif(length(ps), 0.8, 1.2))
    province[idx] <- 100L * k + lab[idx]
    province_seed <- c(province_seed, ps)
  }
  cells$region_code <- REGIONS$region_code[region]
  # Order provinces and districts top-to-bottom, left-to-right within parents.
  cells$x <- xy[, "x"]; cells$y <- xy[, "y"]
  prov_keys <- unique(province)
  prov_y <- tapply(cells$y, province, mean); prov_x <- tapply(cells$x, province, mean)
  prov_df <- data.frame(key = as.integer(names(prov_y)), y = as.numeric(prov_y), x = as.numeric(prov_x))
  prov_df$region_code <- REGIONS$region_code[prov_df$key %/% 100]
  prov_df <- prov_df[order(prov_df$region_code, round(prov_df$y), prov_df$x), ]
  prov_df$province_code <- paste0(prov_df$region_code, sprintf("%02d", stats::ave(seq_len(nrow(prov_df)), prov_df$region_code, FUN = seq_along)))
  prov_df$province <- make_names(nrow(prov_df))
  cells$province_code <- prov_df$province_code[match(province, prov_df$key)]
  cells$province <- prov_df$province[match(province, prov_df$key)]
  cells <- cells[order(cells$province_code, cells$y, cells$x), ]
  cells$district_code <- paste0(cells$province_code, sprintf("%02d", stats::ave(seq_len(nrow(cells)), cells$province_code, FUN = seq_along)))
  cells$district <- make_names(nrow(cells), used = prov_df$province)
  cells <- merge(cells, REGIONS[, c("region_code", "region", "strength", "hesitancy")], by = "region_code")
  # Urban: the capital and each province's seat; remote: far from the capital.
  cap <- cells[cells$region == "Capital Region", ]
  cx <- mean(cap$x); cy <- mean(cap$y)
  dist <- sqrt((cells$x - cx)^2 + (cells$y - cy)^2)
  seat_cells <- vapply(split(seq_len(nrow(cells)), cells$province_code), function(i) i[which.min(
    (cells$x[i] - mean(cells$x[i]))^2 + (cells$y[i] - mean(cells$y[i]))^2)], integer(1))
  cells$urbanicity <- "Rural"
  cells$urbanicity[dist > stats::quantile(dist, 0.8) |
    (cells$region %in% c("Mountain Frontier", "Island Provinces") & stats::runif(nrow(cells)) < 0.7)] <- "Remote"
  cells$urbanicity[seat_cells] <- "Urban"
  cells$urbanicity[cells$region == "Capital Region"] <- "Urban"
  cells <- cells[order(cells$district_code), ]
  rownames(cells) <- NULL
  cells
}

# ---- Schools and targets ----------------------------------------------------
build_schools <- function(geo) {
  per <- lapply(seq_len(nrow(geo)), function(i) {
    g <- geo[i, ]
    urban <- g$urbanicity == "Urban"; remote <- g$urbanicity == "Remote"
    girls_per_school <- if (urban) stats::runif(1, 55, 90) else if (remote) stats::runif(1, 14, 28) else stats::runif(1, 26, 46)
    n <- max(4L, stats::rpois(1, if (urban) 34 else if (remote) 26 else 30))
    private <- stats::runif(n) < (if (urban) 0.32 else if (remote) 0.04 else 0.12)
    data.frame(
      district_code = g$district_code,
      school_type = ifelse(private, "Private", "Public"),
      base_girls = pmax(5, stats::rnorm(n, girls_per_school, girls_per_school * 0.35)),
      stringsAsFactors = FALSE)
  })
  schools <- do.call(rbind, per)
  schools$school_id <- sprintf("S%05d", seq_len(nrow(schools)))
  dname <- geo$district[match(schools$district_code, geo$district_code)]
  k <- stats::ave(seq_len(nrow(schools)), schools$district_code, FUN = seq_along)
  schools$school_name <- ifelse(schools$school_type == "Private",
    sprintf("%s Academy %d", dname, k), sprintf("%s Primary School %d", dname, k))
  schools
}

enrolment <- function(schools) {
  do.call(rbind, lapply(COHORTS, function(c) data.frame(
    school_id = schools$school_id, cohort_year = c,
    enrolled_girls = stats::rpois(nrow(schools), schools$base_girls * 1.015^(c - 2024)))))
}

# ---- Session reports ---------------------------------------------------------
day_weights <- function(days) {
  t <- seq(0, 1, length.out = length(days))
  w <- 0.12 + exp(-((t - 0.2) / 0.11)^2) + 0.6 * exp(-((t - 0.58) / 0.09)^2) + 0.25 * exp(-((t - 0.85) / 0.06)^2)
  w * ifelse(as.integer(format(days, "%u")) <= 5, 1, 0.03)
}

year_effect <- c(`2024` = -0.55, `2025` = -0.1, `2026` = 0.35)

simulate_round <- function(schools, enrol, geo, cohort, dose, dose1 = NULL, re) {
  win <- round_window(cohort, dose)
  days <- seq(win[["start"]], win[["end"]], by = "day")
  w <- day_weights(days)
  g <- geo[match(schools$district_code, geo$district_code), ]
  urb <- c(Urban = 0.35, Rural = 0, Remote = -0.55)[g$urbanicity]
  ye <- year_effect[[as.character(cohort)]]
  if (dose == 1) {
    roll <- enrol$enrolled_girls[enrol$cohort_year == cohort]
    p_reach <- stats::plogis(1.9 + 0.8 * g$strength + ye + urb + re$reach[match(schools$district_code, geo$district_code)])
    logit <- 1.0 + g$strength + ye + urb + ifelse(schools$school_type == "Private", -0.35, 0) +
      re$uptake[match(schools$district_code, geo$district_code)] + re$school
    hes <- g$hesitancy * exp(re$hes[match(schools$district_code, geo$district_code)])
    shares <- cbind(refused = pmin(0.65, hes * 3.2), absent = 0.22, deferred = 0.05)
  } else {
    roll <- dose1$vaccinated[match(schools$school_id, dose1$school_id)]
    roll[is.na(roll)] <- 0L
    p_reach <- stats::plogis(2.6 + 0.5 * g$strength + urb)
    logit <- 2.4 + 0.5 * g$strength + 0.6 * urb + re$school * 0.5
    shares <- cbind(refused = 0.18, absent = 0.5, deferred = 0.08)
  }
  shares <- cbind(shares, no_consent = 1 - rowSums(shares))
  reached <- stats::runif(nrow(schools)) < p_reach & roll > 0
  p_vax <- stats::plogis(logit)
  rows <- list()
  for (i in which(reached)) {
    n_parts <- if (stats::runif(1) < 0.14) 2L else 1L
    parts <- if (n_parts == 1) roll[i] else { a <- stats::rbinom(1, roll[i], 0.6); c(a, roll[i] - a) }
    d1 <- sample(seq_along(days), 1, prob = w)
    dates <- days[pmin(length(days), d1 + c(0, sample(3:25, 1))[seq_len(n_parts)])]
    for (p in seq_len(n_parts)) {
      if (parts[p] == 0) next
      nv <- stats::rbinom(1, parts[p], 1 - p_vax[i])
      reasons <- as.vector(stats::rmultinom(1, nv, shares[if (nrow(shares) > 1) i else 1, ]))
      rows[[length(rows) + 1]] <- data.frame(
        cohort_year = cohort, dose = dose, session_date = dates[p],
        district_code = schools$district_code[i], school_id = schools$school_id[i],
        on_roll = parts[p], vaccinated = parts[p] - nv,
        refused = reasons[1], absent = reasons[2], deferred = reasons[3], no_consent = reasons[4],
        stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  lag_mean <- c(Urban = 1.2, Rural = 2.6, Remote = 5)[geo$urbanicity[match(out$district_code, geo$district_code)]]
  lag <- stats::rpois(nrow(out), lag_mean) + ifelse(stats::runif(nrow(out)) < 0.04, sample(10:30, nrow(out), TRUE), 0)
  out$submission_date <- out$session_date + lag
  out
}

school_dose1_totals <- function(rows) {
  agg <- stats::aggregate(vaccinated ~ school_id, rows, sum)
  agg
}

# ---- AEFI and stock -----------------------------------------------------------
build_aefi <- function(reports) {
  n_ns <- stats::rpois(nrow(reports), pmax(0, reports$vaccinated) * 42e-5)
  n_s <- stats::rpois(nrow(reports), pmax(0, reports$vaccinated) * 1.2e-5)
  mk <- function(n, severity, cats, probs) {
    idx <- rep(seq_len(nrow(reports)), n)
    if (!length(idx)) return(NULL)
    data.frame(report_date = reports$session_date[idx] + sample(0:3, length(idx), TRUE),
      district_code = reports$district_code[idx], cohort_year = reports$cohort_year[idx],
      dose = reports$dose[idx], severity = severity,
      category = sample(cats, length(idx), TRUE, probs), stringsAsFactors = FALSE)
  }
  a <- rbind(
    mk(n_ns, "Non-serious", c("Fainting (syncope)", "Injection-site reaction", "Headache or fever", "Other"), c(0.45, 0.33, 0.17, 0.05)),
    mk(n_s, "Serious", c("Anaphylaxis", "Hospitalisation, other cause"), c(0.3, 0.7)))
  a <- a[a$report_date <= AS_OF, ]
  a <- a[order(a$report_date, a$district_code), ]
  a$aefi_id <- sprintf("A%05d", seq_len(nrow(a)))
  a[, c("aefi_id", "report_date", "district_code", "cohort_year", "dose", "severity", "category")]
}

build_stock <- function(reports, geo) {
  months <- format(seq(as.Date("2026-01-01"), as.Date(format(AS_OF, "%Y-%m-01")), by = "month"), "%Y-%m")
  r <- reports[format(reports$session_date, "%Y") == "2026", ]
  used <- tapply(r$vaccinated, list(r$district_code, format(r$session_date, "%Y-%m")), sum)
  stressed <- sample(geo$district_code[geo$urbanicity != "Urban"], 9)
  out <- lapply(geo$district_code, function(code) {
    adm <- vapply(months, function(m) if (code %in% rownames(used) && m %in% colnames(used) && !is.na(used[code, m])) as.integer(used[code, m]) else 0L, integer(1))
    opening <- 200L + stats::rpois(1, 150)
    rows <- vector("list", length(months))
    for (k in seq_along(months)) {
      # Deliveries top the balance up to a buffer of next month's expected use.
      # Stressed districts receive too little in the last two months.
      nxt <- if (k < length(months)) adm[k + 1] else round(max(adm[k], adm[max(1, k - 1)]) * 1.2)
      wasted <- stats::rbinom(1, max(0, adm[k]), 0.014)
      buffer <- if (code %in% stressed && k >= length(months) - 1) stats::runif(1, 0.05, 0.2) else stats::runif(1, 0.75, 1.4)
      received <- max(0L, as.integer(round(adm[k] + wasted + buffer * nxt - opening)))
      closing <- opening + received - adm[k] - wasted
      rows[[k]] <- data.frame(district_code = code, month = months[k], opening = opening,
        received = received, administered = adm[k], wasted = wasted, closing = closing)
      opening <- closing
    }
    do.call(rbind, rows)
  })
  do.call(rbind, out)
}

# ---- Data-quality anomalies --------------------------------------------------
# Known problems, kept as recorded. The build flags them; the dashboard explains
# how each is treated.
inject_anomalies <- function(targets, reports) {
  cur <- reports$cohort_year == 2026 & reports$dose == 1
  reporting <- unique(reports$district_code[cur])
  pick <- function(pool, n) sample(pool, n)
  t26 <- targets$cohort_year == 2026
  no_pop <- pick(reporting, 3)
  targets$eligible_population[t26 & targets$district_code %in% no_pop] <- NA
  no_sch <- c(no_pop[1], pick(setdiff(reporting, no_pop), 1))
  targets$target_schools[t26 & targets$district_code %in% no_sch] <- NA
  used <- c(no_pop, no_sch)
  low_sch <- pick(setdiff(reporting, used), 2); used <- c(used, low_sch)
  for (code in low_sch) {
    n <- length(unique(reports$school_id[cur & reports$district_code == code]))
    targets$target_schools[t26 & targets$district_code == code] <- max(1L, n - sample(2:4, 1))
  }
  low_pop <- pick(setdiff(reporting, used), 2)
  for (code in low_pop) {
    v <- sum(reports$vaccinated[cur & reports$district_code == code])
    targets$eligible_population[t26 & targets$district_code == code] <- round(v * stats::runif(1, 0.82, 0.95))
  }
  cur_idx <- which(cur)
  neg <- reports[sample(cur_idx[reports$vaccinated[cur_idx] > 5], 3), ]
  neg[, c("on_roll", "refused", "absent", "deferred", "no_consent")] <- 0L
  neg$vaccinated <- -sample(2:6, 3, TRUE)
  neg$session_date <- neg$session_date + 2; neg$submission_date <- neg$session_date + 1
  dup <- reports[sample(cur_idx, 5), ]
  unreg <- reports[sample(cur_idx, 2), ]
  unreg$school_id <- c("S99901", "S99902")
  early <- sample(cur_idx, 3)
  reports$submission_date[early] <- reports$session_date[early] - sample(2:5, 3, TRUE)
  over <- sample(cur_idx[reports$on_roll[cur_idx] > 20], 2)
  reports$on_roll[over] <- reports$on_roll[over] - sample(6:12, 2, TRUE)
  list(targets = targets, reports = rbind(reports, neg, dup, unreg))
}

main <- function(out_dir = file.path("data", "synthetic")) {
  set.seed(SEED)
  geo <- build_geography()
  schools <- build_schools(geo)
  enrol <- enrolment(schools)
  reports <- NULL
  for (cohort in COHORTS) {
    re <- list(reach = stats::rnorm(nrow(geo), 0, 0.45), uptake = stats::rnorm(nrow(geo), 0, 0.4),
      hes = stats::rnorm(nrow(geo), 0, 0.35), school = stats::rnorm(nrow(schools), 0, 0.35))
    r1 <- simulate_round(schools, enrol, geo, cohort, 1, re = re)
    reports <- rbind(reports, r1)
    if (round_window(cohort, 2)[["start"]] <= AS_OF) {
      reports <- rbind(reports, simulate_round(schools, enrol, geo, cohort, 2, school_dose1_totals(r1), re))
    }
  }
  reports <- reports[reports$session_date <= AS_OF & reports$submission_date <= AS_OF, ]
  targets <- stats::aggregate(enrolled_girls ~ district_code + cohort_year,
    merge(enrol, schools[, c("school_id", "district_code")]), sum)
  targets$eligible_population <- round(targets$enrolled_girls * stats::runif(nrow(targets), 0.98, 1.09))
  targets$target_schools <- as.integer(table(schools$district_code)[targets$district_code])
  targets$enrolled_girls <- NULL
  aefi <- build_aefi(reports)
  stock <- build_stock(reports, geo)
  res <- inject_anomalies(targets, reports)
  reports <- res$reports
  reports <- reports[order(reports$submission_date, reports$district_code, reports$school_id), ]
  reports$report_id <- sprintf("R%06d", seq_len(nrow(reports)))
  for (col in c("session_date", "submission_date")) reports[[col]] <- format(reports[[col]], "%Y-%m-%d")
  aefi$report_date <- format(aefi$report_date, "%Y-%m-%d")

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")
  write(geo[, c("region_code", "region", "province_code", "province", "district_code", "district", "urbanicity", "q", "r")], "districts.csv")
  write(schools[, c("school_id", "district_code", "school_name", "school_type")], "schools.csv")
  write(enrol, "enrolment.csv")
  write(res$targets[order(res$targets$cohort_year, res$targets$district_code), ], "targets.csv")
  write(reports[, c("report_id", "cohort_year", "dose", "session_date", "submission_date", "district_code", "school_id",
    "on_roll", "vaccinated", "refused", "absent", "deferred", "no_consent")], "reports.csv")
  write(aefi, "aefi.csv")
  write(stock, "stock.csv")
  message(sprintf("Wrote %d districts, %d schools, %d reports, %d AEFI, %d stock rows",
    nrow(geo), nrow(schools), nrow(reports), nrow(aefi), nrow(stock)))
}

if (sys.nframe() == 0) main()
