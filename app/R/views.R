# UI builders. They lay out figures metrics.R has already computed; no metric
# arithmetic happens here.

PALETTE <- list(
  primary = "#0E7C86", primary_dark = "#0B4F5C", accent = "#7A5AF8",
  ink = "#14232E", ink2 = "#5B6B78", line = "#E3E8EC", canvas = "#F4F7F8", grid = "#EDF1F3",
  muted = "#C5CED6",
  cohort = c("#0E7C86", "#8B6FD1", "#A6B1BB"),
  status = c("On track" = "#1A9E77", "At risk" = "#E3A008", "Off track" = "#D1495B",
    "Met target" = "#1A9E77", "Below target" = "#8A96A3"),
  band = c(High = "#1A9E77", Medium = "#E3A008", Low = "#D1495B", `No data` = "#A6B1BB"),
  seq = c("#E3F2F1", "#A8D8D6", "#5FB3B5", "#2A8A93", "#0B5560"),
  warm = c("#FDF1E7", "#F8CBA3", "#EF9B5E", "#D8653B", "#A43E22"),
  reasons = c(no_consent = "#8B6FD1", refused = "#D1495B", absent = "#E3A008", deferred = "#5FB3B5")
)

REASON_LABELS <- c(no_consent = "Consent form not returned", refused = "Parent refused",
  absent = "Absent on the day", deferred = "Medical deferral")

`%||%` <- function(x, y) if (is.null(x)) y else x

stat_tile <- function(label, value, note = NULL, detail = NULL, class = NULL, extra = NULL) {
  tags$div(class = paste("stat-tile", class),
    tags$div(class = "stat-label", label),
    tags$div(class = "stat-value", value),
    extra,
    if (!is.null(detail)) tags$div(class = "stat-detail", detail),
    if (!is.null(note)) tags$div(class = "stat-note", note))
}

status_chip <- function(status) {
  if (is.null(status) || is.na(status)) return(tags$span(class = "status-chip", style = "background:#EEF1F4;color:#5B6B78", "N/A"))
  col <- PALETTE$status[[status]]
  tags$span(class = "status-chip", style = sprintf("background:%s1A;color:%s;border-color:%s55", col, col, col), status)
}

band_chip <- function(score) {
  band <- confidence_band(score)
  col <- PALETTE$band[[band]]
  tags$span(class = "status-chip", style = sprintf("background:%s1A;color:%s;border-color:%s55", col, col, col),
    if (is.na(score)) band else paste0(band, " · ", round(score)))
}

chip <- function(text) tags$span(class = "chip", text)

empty_state <- function(title = "Nothing to show for this selection",
                        message = "No district in the current selection has data for this view. Nothing is shown as zero.") {
  tags$div(class = "empty-state", role = "status",
    tags$div(class = "empty-icon", HTML("&#8709;")), tags$h3(title), tags$p(message))
}

panel <- function(title, ..., subtitle = NULL, class = NULL, footer = NULL, tools = NULL) {
  card(class = paste("panel", class), fill = FALSE,
    card_header(tags$div(class = "panel-head",
      tags$div(tags$div(class = "panel-title", title),
        if (!is.null(subtitle)) tags$div(class = "panel-subtitle", subtitle)),
      tools)),
    card_body(..., fillable = FALSE),
    if (!is.null(footer)) card_footer(footer))
}

progress_bar <- function(value, target, colour = PALETTE$primary) {
  v <- if (is.na(value)) 0 else min(1, max(0, value))
  tags$div(class = "progress-wrap",
    tags$div(class = "progress-track",
      tags$div(class = "progress-fill", style = sprintf("width:%.1f%%;background:%s", 100 * v, colour)),
      tags$div(class = "progress-target", style = sprintf("left:%.1f%%", 100 * target),
        title = paste0("Target ", round(100 * target), "%"))),
    tags$div(class = "progress-scale",
      tags$span(class = "progress-target-label", style = sprintf("left:%.1f%%", 100 * target), paste0("Target ", round(100 * target), "%"))))
}

bar_track <- function(share, colour) {
  tags$div(class = "bar-track", tags$div(class = "bar-fill",
    style = sprintf("width:%.1f%%;background:%s", 100 * min(1, max(0, share)), colour)))
}

rate_label <- function(value, digits = 1) if (is.null(value) || is.na(value)) "N/A" else percent_label(value, digits)

page_head <- function(scope, page, chips = NULL, tools = NULL) {
  tags$div(class = "scope-head",
    tags$div(tags$div(class = "scope-kicker", page),
      tags$h1(scope, if (!is.null(chips)) tags$span(class = "chips", chips))),
    tools)
}

scope_hint <- function(content, in_scope, total, metric) {
  if (in_scope >= total) return(content)
  tags$span(class = "scope-mark",
    title = paste0(metric, " uses the ", number_label(in_scope), " of ", number_label(total),
      " districts with a recorded denominator. See Data quality."),
    content)
}

cohort_label <- function(cohort, current) {
  if (cohort == current) paste0(cohort, " cohort · current round") else paste0(cohort, " cohort")
}

# ---- Executive summary --------------------------------------------------------
summary_ui <- function(t, prev, points, scope, cohort, meta, signals) {
  open <- isTRUE(t$round_open)
  delta <- t$coverage - t$coverage_week_ago
  completion <- if (!is.na(t$completion)) list(value = t$completion, full = t$full_coverage, cohort = cohort)
    else if (!is.null(prev) && !is.na(prev$completion)) list(value = prev$completion, full = prev$full_coverage, cohort = cohort - 1)
    else NULL
  tagList(
    page_head(scope, paste0("Executive summary · ", cohort_label(cohort, meta$current_cohort)),
      tools = tags$button(class = "btn btn-export", type = "button", onclick = "window.print()",
        HTML("&#8681;"), " Export PDF summary")),
    tags$div(class = "print-only print-meta",
      paste0("School Vaccination Monitor · ", scope, " · ", cohort_label(cohort, meta$current_cohort),
        " · data to ", format(meta$as_of, "%d %b %Y"), " · synthetic demo data")),
    tags$div(class = "hero-grid",
      stat_tile("Dose 1 coverage", rate_label(t$coverage),
        class = "hero primary",
        extra = progress_bar(t$coverage, t$target),
        detail = tagList(
          scope_hint(paste0(number_label(t$coverage_numerator), " of ", number_label(t$coverage_denominator), " eligible girls"),
            t$coverage_districts, t$district_total, "Coverage"),
          if (open && !is.na(delta)) tags$span(class = if (delta >= 0) "delta up" else "delta down",
            paste0(if (delta >= 0) "▲ " else "▼ ", formatC(abs(100 * delta), format = "f", digits = 1), " pts this week")))),
      stat_tile(if (open) paste0("Still to vaccinate for ", round(100 * t$target), "%") else paste0("Gap to ", round(100 * t$target), "% at round close"),
        if (is.na(t$target_gap)) "N/A" else number_label(t$target_gap),
        detail = if (open && !is.na(t$required_week)) paste0("≈ ", number_label(round(t$required_week, -1)),
          " girls a week for the ", ceiling(t$days_left / 7), " weeks left") else "Round closed",
        note = "Girls, within districts that have a recorded target"),
      stat_tile(if (open) "Projected at round close" else "Final dose 1 coverage",
        rate_label(t$projected, 0),
        extra = tags$div(class = "tile-chip", status_chip(t$status)),
        detail = if (open) paste0("Current pace ≈ ", number_label(round(t$pace_week, -1)), " girls/week · closes ",
          format(t$round_end, "%d %b")) else paste0("Round closed ", format(t$round_end, "%d %b %Y"))),
      stat_tile("Dose 2 completion", if (is.null(completion)) "N/A" else rate_label(completion$value),
        detail = if (is.null(completion)) "Dose 2 round not started" else
          paste0(completion$cohort, " cohort · full course coverage ", rate_label(completion$full)),
        note = "Share of girls with dose 1 who completed dose 2")
    ),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      panel("Key messages", subtitle = "Generated from the figures on this page",
        tags$ul(class = "messages", lapply(names(points), function(k) {
          tags$li(class = paste0("msg msg-", k), tags$span(class = "msg-icon"), points[[k]])
        }))),
      panel("Coverage against target and earlier rounds",
        subtitle = "Cumulative dose 1 coverage by week of the round",
        echarts4r::echarts4rOutput("curve_chart", height = "320px"),
        footer = "Dashed line: projection at the recent pace. Earlier cohorts are shown at the same week of their round.")),
    tags$div(class = "signal-grid", signals),
    panel("Where action is needed", class = "status-panel", subtitle = "Sorted by status, then coverage. Click an area to focus the dashboard on it.",
      reactable::reactableOutput("status_table"),
      footer = paste0("* Dose 2 completion of the previous cohort (", cohort - 1, "), whose dose 2 round has finished. ",
        "Projected: coverage at round close at the recent pace."))
  )
}

signal_card <- function(title, value, detail, tone = "neutral") {
  tags$div(class = paste("signal", paste0("signal-", tone)),
    tags$div(class = "signal-title", title),
    tags$div(class = "signal-value", value),
    tags$div(class = "signal-detail", detail))
}

# ---- Progress -----------------------------------------------------------------
progress_ui <- function(t, scope, cohort, meta, bar_meta, dose2_started) {
  tagList(
    page_head(scope, paste0("Progress · ", cohort_label(cohort, meta$current_cohort))),
    tags$div(class = "stat-grid",
      stat_tile("Eligible population", if (t$coverage_denominator > 0) number_label(t$coverage_denominator) else "N/A",
        note = "Girls in the target school cohort"),
      stat_tile("Vaccinated, dose 1", number_label(t$vaccinated),
        detail = scope_hint(tagList("Not yet vaccinated: ", tags$strong(if (is.na(t$unvaccinated)) "N/A" else number_label(t$unvaccinated))),
          t$coverage_districts, t$district_total, "Not yet vaccinated")),
      stat_tile("Vaccinated, dose 2", if (dose2_started) number_label(t$vaccinated_d2) else "Not started",
        detail = if (dose2_started) paste0("Completion ", rate_label(t$completion)) else "Dose 2 round runs February to May"),
      stat_tile("Schools reached", number_label(t$schools_reached),
        detail = tagList("of ", number_label(t$compliance_denominator), " target schools · ",
          scope_hint(tags$strong(rate_label(t$compliance)), t$compliance_districts, t$district_total, "School coverage"))),
      stat_tile("Districts reporting", paste0(number_label(t$district_reporting), " / ", number_label(t$district_total))),
      stat_tile("Reports received", number_label(t$reports), note = "A school may report a session in parts.")
    ),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      panel("Doses over time", subtitle = "By session date",
        tags$div(class = "chart-controls",
          radioButtons("trend_dose", NULL, choices = c("Dose 1" = 1, "Dose 2" = 2), selected = 1, inline = TRUE),
          radioButtons("grain", NULL, choices = c("Daily" = "day", "Weekly" = "week", "Monthly" = "month"),
            selected = "week", inline = TRUE)),
        echarts4r::echarts4rOutput("trend_chart", height = "300px"),
        footer = "The latest week is still filling in: reports arrive a few days after each session."),
      if (isTRUE(bar_meta$show)) panel(bar_meta$title, subtitle = "Dose 1, counts in the selected area",
        echarts4r::echarts4rOutput("bar_chart", height = paste0(bar_meta$height, "px")),
        footer = "Counts reflect population size as well as performance. Hover for coverage.")
      else panel("Doses by area", empty_state("Single district selected", "Choose a wider area to compare."))),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      panel("From eligible to vaccinated", subtitle = "Dose 1, districts with a recorded eligible population",
        uiOutput("funnel")),
      panel("Why girls were not vaccinated", subtitle = "Share of girls on the roll at schools that held a session",
        echarts4r::echarts4rOutput("reasons_chart", height = "330px")))
  )
}

funnel_ui <- function(f) {
  if (is.null(f)) return(empty_state())
  top <- f$value[1]
  tags$div(class = "funnel", lapply(seq_len(nrow(f)), function(i) {
    share <- if (top > 0) f$value[i] / top else 0
    tags$div(class = "funnel-step",
      tags$div(class = "funnel-label", tags$span(f$step[i]), tags$strong(number_label(f$value[i]))),
      tags$div(class = "funnel-bar-wrap", tags$div(class = "funnel-bar",
        style = sprintf("width:%.1f%%;background:%s", max(2, 100 * share), f$colour[i]),
        tags$span(percent_label(share, 0)))),
      if (!is.na(f$drop[i]) && f$drop[i] > 0) tags$div(class = "funnel-drop",
        paste0("−", number_label(f$drop[i]), " ", f$drop_label[i])))
  }))
}

# ---- Map & equity ---------------------------------------------------------------
MAP_METRICS <- c("Dose 1 coverage" = "coverage", "Parental refusal" = "refusal_rate",
  "Dose 2 completion" = "completion", "Data confidence" = "confidence", "Weeks of vaccine stock" = "weeks_of_stock")

map_ui <- function(scope, cohort, meta) {
  tagList(
    page_head(scope, paste0("Map and equity · ", cohort_label(cohort, meta$current_cohort))),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      panel("District map", subtitle = "Each hexagon is a district. Click one to focus the dashboard on it.",
        tools = selectInput("map_metric", NULL, choices = MAP_METRICS, width = "220px"),
        echarts4r::echarts4rOutput("hex_map", height = "520px"),
        footer = "Hexagons are equal-area tiles, not real boundaries. Grey: outside the selection or no data."),
      tagList(
        panel("Coverage by setting", subtitle = "Dose 1 coverage and refusal by district type",
          echarts4r::echarts4rOutput("equity_chart", height = "230px")),
        panel("Public and private schools", subtitle = "Dose 1 coverage against school enrolment",
          echarts4r::echarts4rOutput("school_type_chart", height = "180px")))),
    panel("Week-by-week progress", subtitle = "Cumulative dose 1 coverage at the end of each week of the round",
      echarts4r::echarts4rOutput("heatmap", height = "360px"),
      footer = "Rows that stay pale for several weeks show areas where sessions have stalled.")
  )
}

# ---- Safety & supply ---------------------------------------------------------------
safety_ui <- function(t, stock, scope, cohort, meta) {
  tagList(
    page_head(scope, paste0("Safety and supply · ", cohort_label(cohort, meta$current_cohort))),
    tags$div(class = "stat-grid",
      stat_tile("Adverse events reported", number_label(t$aefi_serious + t$aefi_nonserious),
        detail = paste0(if (is.na(t$aefi_rate)) "N/A" else formatC(t$aefi_rate, format = "f", digits = 0), " per 100,000 doses"),
        note = "Adverse events following immunization (AEFI), both doses"),
      stat_tile("Serious AEFI", number_label(t$aefi_serious), class = if (t$aefi_serious > 0) "warn" else NULL,
        note = "Each serious event is investigated individually."),
      stat_tile("Districts under two weeks of stock", if (is.null(stock)) "N/A" else number_label(stock$at_risk),
        class = if (!is.null(stock) && stock$at_risk > 0) "warn" else NULL,
        note = "At the pace of the last four weeks of sessions"),
      stat_tile("Vaccine wastage", if (is.null(stock)) "N/A" else rate_label(stock$wastage),
        note = "Doses wasted / (administered + wasted), 2026 to date")),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      panel("Adverse events by type", subtitle = "Selected cohort, both doses",
        echarts4r::echarts4rOutput("aefi_chart", height = "280px")),
      panel("Vaccine stock flow", subtitle = "Doses received, administered and in stock at month end, all districts in scope",
        echarts4r::echarts4rOutput("stock_chart", height = "280px"))),
    panel("Districts with the least stock", subtitle = "Lowest weeks of stock first",
      reactable::reactableOutput("stock_table"))
  )
}

# ---- Areas ---------------------------------------------------------------------------
areas_ui <- function(scope, level, cohort, meta) {
  hint <- switch(level, region = "Click a region to see its provinces.",
    province = "Click a province to see its districts.", "Districts. Click one to focus the dashboard on it.")
  tagList(
    page_head(scope, paste0("Areas · ", cohort_label(cohort, meta$current_cohort)),
      tools = downloadButton("download_areas", "Download CSV", class = "btn-export")),
    panel("Progress by area", subtitle = hint, reactable::reactableOutput("geo_table"))
  )
}

# ---- Data quality ----------------------------------------------------------------------
quality_ui <- function(checks, t, scope, cohort, meta) {
  failed <- sum(checks$districts > 0)
  groups <- unique(checks$group)
  tagList(
    page_head(scope, paste0("Data quality · ", cohort_label(cohort, meta$current_cohort))),
    tags$div(class = "stat-grid",
      stat_tile("Data confidence", if (is.na(t$confidence)) "N/A" else round(t$confidence),
        extra = tags$div(class = "tile-chip", band_chip(t$confidence)),
        note = "Timeliness 40%, validity 40%, completeness 20%. See Methods."),
      stat_tile("Reports on time", rate_label(t$timeliness),
        note = paste0("Submitted within ", meta$timely_days, " days of the session")),
      stat_tile("Checks passed", paste0(nrow(checks) - failed, " / ", nrow(checks)),
        note = "A check passes when no district in scope fails it."),
      stat_tile("Districts with a flag", paste0(number_label(t$flagged_districts), " / ", number_label(t$district_total)))),
    panel("Validation checks",
      subtitle = "Every check runs on every district. Problems are kept as recorded and flagged, never silently corrected.",
      tags$div(class = "check-list", lapply(groups, function(g) {
        part <- checks[checks$group == g, , drop = FALSE]
        tagList(tags$div(class = "check-group", g), lapply(seq_len(nrow(part)), function(i) {
          ok <- part$districts[i] == 0
          names <- part$names[[i]]
          tags$details(class = paste("check-row", if (ok) "is-ok" else "is-flag"),
            tags$summary(
              tags$span(class = "check-icon", if (ok) HTML("&#10003;") else "!"),
              tags$span(class = "check-name", part$label[i]),
              tags$span(class = "check-count", if (ok) "Passed" else paste0(number_label(part$districts[i]),
                if (part$districts[i] == 1) " district" else " districts"))),
            tags$div(class = "check-body",
              tags$div(class = "check-treatment", part$treatment[i]),
              if (!ok) tags$div(class = "check-names", tags$strong("Districts: "),
                paste(utils::head(names, 25), collapse = ", "),
                if (length(names) > 25) paste0(" and ", length(names) - 25, " more"))))
        }))
      }))),
    panel("Data confidence by area", subtitle = "Weighted by the number of reports in each district",
      reactable::reactableOutput("confidence_table"))
  )
}

# ---- Methods ---------------------------------------------------------------------------
METRICS_DICTIONARY <- data.frame(
  metric = c("Dose 1 coverage", "Still to vaccinate", "Projected at round close", "Status",
    "Dose 2 completion", "Full-course coverage", "School coverage", "Parental refusal",
    "Funnel", "AEFI rate", "Weeks of stock", "Vaccine wastage", "Reports on time", "Data confidence"),
  definition = c(
    "Girls vaccinated with dose 1 / eligible girls",
    "Target × eligible − vaccinated (never below 0)",
    "(Vaccinated + recent daily pace × days left) / eligible",
    "On track: projection ≥ target. At risk: within 15 points. Off track: further below. Closed rounds: Met or Below target",
    "Girls with dose 2 / girls with dose 1",
    "Girls with dose 2 / eligible girls",
    "Schools that held a dose 1 session / target schools",
    "Girls whose parent refused / girls on the roll at schools that held a session",
    "Eligible → on the roll at schools reached → consent returned → consented → present → vaccinated",
    "(Serious + non-serious AEFI) / doses administered × 100,000",
    "Closing stock of the latest month / average weekly doses of the last four weeks",
    "Doses wasted / (administered + wasted)",
    paste0("Reports submitted within 3 days of the session / reports with a valid date"),
    "100 × (0.4 × timeliness + 0.4 × validity + 0.2 × completeness), weighted by reports"),
  scope = c(
    "Districts with a recorded eligible population (numerator and denominator)",
    "Same as coverage", "Same as coverage; pace from the 4 weeks before the latest week",
    "Same as projection", "All districts in scope", "Districts with a recorded eligible population",
    "Districts with a recorded target school count", "All districts in scope",
    "Districts with a recorded eligible population", "All districts in scope",
    "Districts with stock records", "Districts with stock records", "All reports in scope",
    "Districts that reported; validity drops 25 points per flag, completeness counts recorded targets. High \u2265 85, Medium 70\u201384, Low < 70"),
  stringsAsFactors = FALSE
)

methods_ui <- function(meta) {
  tagList(
    page_head("Methods and metric definitions", meta$country),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(8, 4)),
      panel("Metric dictionary", subtitle = "How every figure on the dashboard is calculated",
        reactable::reactableOutput("dictionary")),
      tagList(
        panel("Rules that apply everywhere",
          tags$dl(class = "def-list",
            tags$dt("Same-scope rates"),
            tags$dd("Counts include every district. A rate pools its numerator and denominator over only the districts that have that denominator."),
            tags$dt("Missing is not zero"),
            tags$dd("A missing target shows as N/A and is excluded from rates, never read as 0."),
            tags$dt("No averaged percentages"),
            tags$dd("Regional and provincial rates are recomputed from summed counts."),
            tags$dt("Evidence over cleaning"),
            tags$dd("Negative corrections, duplicates and rates above 100% are kept and flagged."),
            tags$dt("Session dates"),
            tags$dd("Trends use the session (vaccination) date; timeliness compares it with the submission date."))),
        panel("About this demo",
          tags$p(tags$strong("All data are synthetic. "), meta$data_notice),
          tags$p(meta$schedule),
          tags$p("Built in R Shiny with bslib, echarts4r and reactable. The app reads an aggregate snapshot; ",
            "report rows never reach the browser."),
          footer = tags$a(href = "https://github.com/dexinGONG/school-vaccination-dashboard", target = "_blank",
            "Source code and pipeline on GitHub"))))
  )
}
