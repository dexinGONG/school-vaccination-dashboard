# UI builders. They lay out figures that metrics.R has already computed; no
# metric arithmetic happens here.

stat_tile <- function(label, value, note = NULL, detail = NULL, class = NULL) {
  tags$div(class = paste("stat-tile", class),
    tags$div(class = "stat-label", label),
    tags$div(class = "stat-value", value),
    if (!is.null(detail)) tags$div(class = "stat-detail", detail),
    if (!is.null(note)) tags$div(class = "stat-note", note)
  )
}

chip <- function(text, tone = "neutral") tags$span(class = paste0("chip chip-", tone), text)

empty_state <- function(title = "Nothing to show for this selection",
                        message = "No district in the current selection has data. Nothing is shown as zero.") {
  tags$div(class = "empty-state", role = "status",
    tags$div(class = "empty-icon", HTML("&#8709;")), tags$h3(title), tags$p(message))
}

panel <- function(title, ..., subtitle = NULL, class = NULL, footer = NULL) {
  card(class = paste("panel", class),
    card_header(tags$div(class = "panel-title", title),
      if (!is.null(subtitle)) tags$div(class = "panel-subtitle", subtitle)),
    card_body(...),
    if (!is.null(footer)) card_footer(footer)
  )
}

bar_track <- function(share, colour) {
  tags$div(class = "bar-track", tags$div(class = "bar-fill",
    style = sprintf("width:%.1f%%;background:%s", 100 * min(1, max(0, share)), colour)))
}

rate_label <- function(value) if (is.na(value)) "N/A" else percent_label(value, 1)

page_head <- function(scope, page, chips = NULL) {
  tags$div(class = "scope-head",
    tags$h1(scope, tags$span(class = "scope-sub", paste0(" · ", page))),
    if (!is.null(chips)) tags$div(class = "chips", chips))
}

# A dotted underline appears only when some districts are excluded from a rate.
scope_hint <- function(content, in_scope, total, metric) {
  if (in_scope >= total) return(content)
  tags$span(class = "scope-mark",
    title = paste0(metric, " uses the ", number_label(in_scope), " of ", number_label(total),
      " districts with a recorded denominator. See Data quality."),
    content)
}

overview_ui <- function(totals, scope, bar_meta) {
  trend <- panel("Doses reported over time",
    subtitle = "HPV dose 1, by submission date",
    tags$div(class = "chart-controls",
      radioButtons("grain", NULL, choices = c("Daily" = "day", "Weekly" = "week", "Monthly" = "month"),
        selected = "week", inline = TRUE)),
    echarts4r::echarts4rOutput("trend_chart", height = "300px"),
    footer = "Bars show when doses were reported, not when they were given. The source has no vaccination-date field."
  )
  charts <- if (isTRUE(bar_meta$show)) {
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)), trend,
      panel(bar_meta$title, subtitle = "Counts in the selected area",
        echarts4r::echarts4rOutput("bar_chart", height = paste0(bar_meta$height, "px")),
        footer = "Counts reflect population size and reporting activity, not performance. Hover for coverage."))
  } else trend

  tagList(
    page_head(scope, "Campaign overview", chip("HPV dose 1")),
    tags$div(class = "stat-grid",
      stat_tile("HPV coverage", rate_label(totals$coverage),
        detail = scope_hint(if (totals$coverage_districts > 0)
          tagList(number_label(totals$coverage_numerator), " vaccinated / ",
            number_label(totals$coverage_denominator_display), " eligible")
          else "No eligible population recorded",
          totals$coverage_districts, totals$district_total, "Coverage"),
        class = "primary"),
      stat_tile("Eligible population",
        if (is.na(totals$coverage_denominator_display)) "N/A" else number_label(totals$coverage_denominator_display),
        note = "Girls in the target school cohort"),
      stat_tile("Vaccinated (dose 1)", number_label(totals$vaccinated),
        detail = scope_hint(tagList("Not yet vaccinated: ", tags$strong(
          if (is.na(totals$unvaccinated)) "N/A" else number_label(totals$unvaccinated))),
          totals$coverage_districts, totals$district_total, "Not yet vaccinated")),
      if (totals$district_total == 1)
        stat_tile("Reporting status",
          if (totals$district_reporting > 0) "Reporting" else "No report yet",
          note = if (totals$district_reporting > 0) "This district has submitted at least one report."
            else "No report has been submitted for this district.")
      else
        stat_tile("Districts reporting",
          paste0(number_label(totals$district_reporting), " / ", number_label(totals$district_total)),
          detail = rate_label(totals$district_reporting / totals$district_total)),
      stat_tile("Schools reached", number_label(totals$schools_conducted),
        detail = tagList("Target schools: ", tags$strong(
          if (is.na(totals$compliance_denominator_display)) "N/A" else number_label(totals$compliance_denominator_display)),
          tags$br(), "School coverage: ",
          scope_hint(tags$strong(rate_label(totals$compliance)),
            totals$compliance_districts, totals$district_total, "School coverage"))),
      stat_tile("Reports submitted", number_label(totals$reports_submitted),
        note = "A school may report more than once.")
    ),
    tags$div(class = "caption",
      "All six figures are cumulative for the whole campaign in the selected area. ",
      "The Daily / Weekly / Monthly switch changes the time chart only."),
    charts
  )
}

geography_ui <- function(scope, level) {
  hint <- switch(level,
    region = "Click a region to see its provinces.",
    province = "Click a province to see its districts.",
    "Districts. Click one to narrow every figure on the dashboard to it.")
  tagList(
    page_head(scope, "Geography"),
    panel("Progress by area", subtitle = hint, reactable::reactableOutput("geo_table"))
  )
}

FLAG_TEXT <- list(
  missing_population_denominator = c("No eligible population recorded",
    "Shown as N/A and excluded from coverage. The doses still count in the totals."),
  missing_school_denominator = c("No target school count recorded",
    "Shown as N/A and excluded from school coverage. Never read as zero."),
  conducted_gt_target_schools = c("More schools reached than targeted",
    "Kept as reported and flagged; the rate is not capped at 100%."),
  vaccinated_gt_eligible_population = c("More girls vaccinated than the eligible population",
    "Kept as reported and flagged; usually a stale or under-counted target."),
  negative_count_report = c("Negative count in a report",
    "Read as a correction and summed as recorded. Follow up with the district."),
  exact_duplicate_report = c("Possible duplicate submission",
    "Same school, same day, same count. Counted as submitted; no deduplication rule is assumed."),
  school_name_whitespace_duplicate = c("School name differs only by spacing",
    "Counted as two schools under exact matching. Normalising whitespace would merge them.")
)

quality_ui <- function(meta, flags, totals, scope) {
  rows <- if (nrow(flags) == 0) NULL else flags[order(-flags$districts), , drop = FALSE]
  tagList(
    page_head(scope, "Data quality"),
    panel("What this page flags",
      subtitle = "Anomalies are surfaced as recorded evidence, never silently corrected.",
      if (is.null(rows)) empty_state("Nothing flagged here", "No district in the current selection carries a flag.") else
        tags$div(class = "flag-list", lapply(seq_len(nrow(rows)), function(i) {
          txt <- FLAG_TEXT[[rows$flag[i]]] %||% c(rows$flag[i], "")
          tags$div(class = "flag-row",
            tags$div(class = "flag-head",
              tags$span(class = "flag-name", txt[1]),
              tags$span(class = "flag-count", number_label(rows$districts[i]),
                if (rows$districts[i] == 1) " district" else " districts")),
            tags$div(class = "flag-note", txt[2]))
        }))),
    panel("How the numbers are produced",
      tags$dl(class = "def-list",
        tags$dt("Reporting period"),
        tags$dd(paste0("Submissions from ", meta$period_start, " to ", meta$period_end,
          ". Dates are submission dates, so a dose appears on the day it was reported.")),
        tags$dt("Pipeline"),
        tags$dd("Report rows are aggregated offline into a district-level snapshot. The app reads only that snapshot: no report rows, school names or IDs reach the browser. The build stops if the snapshot does not add back up to the source rows."),
        tags$dt("Unique school"),
        tags$dd("District plus school name, compared exactly."),
        tags$dt("Repeat reports"),
        tags$dd("A school may submit more than once. Each report adds a new count; no replacement rule is applied."),
        tags$dt("Rates and missing targets"),
        tags$dd(paste0("A rate's numerator and denominator always come from the same set of districts. ",
          "In the current selection, coverage uses ", number_label(totals$coverage_districts), " of ",
          number_label(totals$district_total), " districts and school coverage uses ",
          number_label(totals$compliance_districts), ". ",
          number_label(totals$vaccinated_outside_rate),
          " doses from districts without an eligible population count in the totals but enter no rate.")),
        tags$dt("Data"),
        tags$dd(meta$data_notice)))
  )
}

about_ui <- function(meta) {
  tagList(
    page_head("About this demo", meta$country),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      panel("What it is",
        tags$p("A monitoring dashboard for a school-based HPV vaccination campaign, built in R Shiny. ",
          "It answers three questions for programme managers: how far has the campaign got, where, and how far can the numbers be trusted."),
        tags$p(tags$strong("All data are synthetic. "), meta$data_notice),
        tags$dl(class = "def-list",
          tags$dt("Same-scope rates"),
          tags$dd("Counts include every district; each rate pools its numerator and denominator over only the districts that have that denominator. Rates are never averaged."),
          tags$dt("Missing is not zero"),
          tags$dd("A missing target is shown as N/A and excluded from rates, never imputed as 0."),
          tags$dt("Evidence over cleaning"),
          tags$dd("Negative corrections, duplicates and impossible rates are kept as recorded and flagged on Data quality."),
          tags$dt("Aggregate-only runtime"),
          tags$dd("The app ships an aggregate snapshot, not report rows, and the build reconciles it to the source.")
        )),
      panel("How it is built",
        tags$ul(class = "plain-list",
          tags$li(tags$code("data-raw/generate_synthetic.R"), " — seeded synthetic country, targets and reports with injected anomalies"),
          tags$li(tags$code("data-raw/build_snapshot.R"), " — aggregation, data-quality flags and reconciliation guard"),
          tags$li(tags$code("app/R/metrics.R"), " — metric layer (scopes, rates, trends, breakdowns)"),
          tags$li(tags$code("tests/testthat"), " — unit tests for metric rules and build reconciliation"),
          tags$li("Shiny + bslib, echarts4r, reactable")),
        footer = tags$a(href = "https://github.com/dexinGONG/school-vaccination-dashboard", target = "_blank",
          "Source code on GitHub")))
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x
