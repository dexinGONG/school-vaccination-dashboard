# School Vaccination Monitor: synthetic demo dashboard.

# Under an LC_CTYPE=C process, htmltools byte-escapes non-ASCII characters
# ("·" reaches the page as "<c2><b7>"). Force a UTF-8 ctype at startup so the
# app renders correctly however it is launched or deployed.
if (.Platform$OS.type != "windows" &&
    !grepl("utf-?8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE)) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "en_US.utf8", "UTF-8")) {
    if (!identical(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)), "")) break
  }
  if (!grepl("utf-?8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE)) {
    stop("A UTF-8 LC_CTYPE locale is required to render dashboard labels correctly.")
  }
}

library(shiny)
library(bslib)
library(echarts4r)
library(reactable)

app_dir <- if (file.exists("R/metrics.R")) normalizePath(".") else normalizePath("app")
source(file.path(app_dir, "R", "metrics.R"))
source(file.path(app_dir, "R", "views.R"))

snapshot <- load_snapshot(file.path(app_dir, "data", "snapshot.json"))
if (is.null(snapshot)) stop("app/data/snapshot.json is missing. Run data-raw/build_snapshot.R first.")
meta <- snapshot$metadata

palette <- list(primary = "#2f6db3", accent = "#0f766e", muted = "#c9d2dc", grid = "#e8ebef",
  ink = "#1c2733", ink2 = "#55606d")
axis_text <- list(color = palette$ink2, fontSize = 11)
k_formatter <- htmlwidgets::JS("function(v){return v>=1000?(v/1000)+'k':v;}")

echart <- function(options) e_charts(height = NULL) |> e_list(options)

# ---- Layout -----------------------------------------------------------------

filter_bar <- conditionalPanel("input.page !== 'about'",
  tags$div(class = "filter-bar", role = "region", `aria-label` = "Filters",
    tags$div(class = "filter-fields",
      selectInput("region", "Region", choices = region_choices(snapshot), width = "240px"),
      selectInput("province", "Province", choices = ALL_PROVINCES, width = "240px"),
      selectInput("district", "District", choices = ALL_DISTRICTS, width = "240px"),
      actionLink("reset", "Reset", class = "reset-link")),
    tags$div(class = "filter-meta", tags$span(class = "dot"),
      paste0("Synthetic data · ", format(as.Date(meta$period_start), "%d %b"), " – ",
        format(as.Date(meta$period_end), "%d %b %Y")))
  )
)

synthetic_banner <- tags$div(class = "synthetic-banner", role = "note",
  tags$strong("Demo with synthetic data."),
  " Aurelia is a fictional country; every figure is generated from a fixed seed. ",
  "Not affiliated with any government or organisation.")

css <- tags$style(HTML(paste0(
  sprintf(":root { --primary:%s; --accent:%s; --ink:%s; --ink2:%s; --line:#e3e7ec; --canvas:#f4f6f8; }",
    palette$primary, palette$accent, palette$ink, palette$ink2),
  "
body { background: var(--canvas); color: var(--ink); font-feature-settings: 'tnum' 1; }
.navbar { border-bottom: 1px solid var(--line); box-shadow: none; padding-top: .35rem; padding-bottom: .35rem; }
.navbar .nav-link { font-weight: 500; color: var(--ink2); padding: .9rem .9rem !important; border-bottom: 2px solid transparent; }
.navbar .nav-link.active { color: var(--ink) !important; border-bottom-color: var(--primary); }
.brand { display:flex; align-items:center; gap:.65rem; line-height:1.1; }
.brand-mark { width:28px; height:28px; border-radius:7px; background: linear-gradient(135deg, #2f6db3 0%, #0f766e 100%); display:inline-flex; align-items:center; justify-content:center; color:#fff; font-weight:700; font-size:.78rem; }
.brand-name { font-weight: 700; font-size: 1.02rem; color: var(--ink); }
.brand-sub { display:block; font-size:.74rem; color: var(--ink2); font-weight: 500; }
.page-wrap, .navbar + .container-fluid > .tab-content, body > .container-fluid > .tab-content { max-width: 1440px; margin: 0 auto; padding-left: 1.25rem; padding-right: 1.25rem; }
.synthetic-banner { background: repeating-linear-gradient(135deg, #f6f4fe, #f6f4fe 10px, #efecfc 10px, #efecfc 20px); color:#3b2f8a; border:1px solid #dcd7f6; border-radius:10px; padding:.55rem .9rem; font-size:.84rem; margin-bottom: .9rem; }
.filter-bar { display:flex; flex-wrap:wrap; justify-content:space-between; align-items:flex-end; gap:.75rem 1.5rem; background:#fff; border:1px solid var(--line); border-radius: 12px; padding: .75rem 1rem .1rem; margin-bottom: 1.1rem; }
.filter-fields { display:flex; flex-wrap:wrap; gap:.25rem 1rem; align-items:flex-end; }
.filter-bar .form-group { margin-bottom: .65rem; }
.filter-bar label { font-size:.72rem; font-weight:600; letter-spacing:.02em; color: var(--ink2); margin-bottom:.2rem; }
.reset-link { font-size:.85rem; margin-bottom: 1.15rem; color: var(--ink2); }
.filter-meta { font-size:.82rem; color: var(--ink2); margin-bottom: .9rem; display:flex; align-items:center; gap:.4rem; }
.dot { width:7px; height:7px; border-radius:50%; background:#6250d6; display:inline-block; }
.scope-head { display:flex; flex-wrap:wrap; align-items:baseline; gap:.5rem 1rem; margin: .1rem 0 .6rem; }
.scope-head h1 { font-size: 1.55rem; font-weight: 700; margin: 0; letter-spacing: -.01em; }
.scope-sub { color: var(--ink2); font-weight: 500; }
.chips { display:flex; flex-wrap:wrap; gap:.4rem; }
.chip { font-size:.74rem; font-weight:600; border-radius:999px; padding:.18rem .6rem; }
.chip-neutral { background:#eef1f4; color: var(--ink2); }
.stat-grid { display:grid; grid-template-columns: repeat(3, 1fr); gap: 1rem; margin-bottom: .6rem; }
.stat-tile { background:#fff; border:1px solid var(--line); border-radius:12px; padding: .95rem 1.1rem 1rem; min-height: 8.6rem; }
.stat-tile.primary { border-top: 3px solid var(--primary); }
.stat-label { font-size:.82rem; font-weight:600; color: var(--ink2); letter-spacing:.01em; }
.stat-value { font-size: 2.05rem; font-weight: 700; line-height: 1.15; margin-top: .25rem; letter-spacing: -.01em; }
.stat-detail { font-size:.88rem; color: var(--ink); margin-top:.4rem; }
.stat-note { font-size:.8rem; color: var(--ink2); margin-top:.4rem; line-height:1.35; }
.caption { font-size:.76rem; color: var(--ink2); margin: 0 0 1rem .2rem; }
.panel { border:1px solid var(--line); border-radius: 12px; box-shadow:none; }
.panel .card-header { background:#fff; border-bottom: 0; padding: .9rem 1.1rem 0; }
.panel .card-body { padding: .6rem 1.1rem 1rem; }
.panel .card-footer { background:#fff; font-size:.78rem; color: var(--ink2); border-top: 1px solid var(--line); }
.panel-title { font-weight: 650; font-size: 1rem; }
.panel-subtitle { font-size: .82rem; color: var(--ink2); margin-top:.15rem; }
.chart-controls .form-check { margin:0; font-size:.8rem; color: var(--ink2); }
.chart-controls .shiny-input-container { width:auto !important; margin-bottom:0; }
.bar-track { height: 8px; background:#eef1f4; border-radius: 3px; overflow:hidden; flex:1; }
.bar-fill { height:100%; border-radius: 3px; }
.num-bar { display:flex; align-items:center; gap:.6rem; }
.num-bar .n { min-width: 3.6rem; text-align:right; font-variant-numeric: tabular-nums; }
.geo-name { font-weight:600; }
.geo-na { font-size:.78rem; color: var(--ink2); }
.geo-drill { color: var(--primary); font-size: .75rem; margin-left:.5rem; opacity:0; transition: opacity .15s; }
.rt-tr:hover .geo-drill { opacity:1; }
.rate-over { color:#a8650a; font-weight:600; border-bottom:1px dotted #e0b579; cursor:help; }
.scope-mark { border-bottom:1px dotted #9aa4b2; cursor:help; }
.flag-list { display:flex; flex-direction:column; gap:.55rem; }
.flag-row { border:1px solid var(--line); border-radius:10px; padding:.65rem .85rem; background:#fff; }
.flag-head { display:flex; justify-content:space-between; align-items:baseline; gap:1rem; }
.flag-name { font-weight:600; }
.flag-count { font-variant-numeric:tabular-nums; color:var(--ink2); font-size:.85rem; white-space:nowrap; }
.flag-note { color: var(--ink2); font-size:.85rem; margin-top:.2rem; }
.def-list dt { font-weight: 650; margin-top: .7rem; }
.def-list dd { color:#3d4a57; font-size:.9rem; margin-bottom: 0; }
.plain-list { padding-left: 1.1rem; font-size:.9rem; color:#3d4a57; }
.plain-list li { margin-bottom: .35rem; }
.empty-state { text-align:center; padding: 3rem 1rem; background:#fff; border:1px dashed #cfd6de; border-radius: 12px; color: var(--ink2); }
.empty-state h3 { font-size:1.1rem; color: var(--ink); margin-top:.5rem; }
.empty-icon { font-size: 2rem; color:#9aa6b2; }
.app-footer { font-size:.75rem; color:#7b8692; padding: 1.5rem 0 .5rem; text-align:center; }
.app-footer a { color:#55606d; }
.ReactTable, .rt-table { font-size: .88rem; }
.rt-th { font-size:.8rem; color: var(--ink2); font-weight:650; }
@media (max-width: 991.98px) { .stat-grid { grid-template-columns: 1fr 1fr; } }
@media (max-width: 575.98px) {
  .stat-grid { grid-template-columns: 1fr; }
  .filter-fields, .filter-fields .form-group, .filter-fields .shiny-input-container { width: 100% !important; }
  .scope-head h1 { font-size: 1.25rem; }
  .brand-sub { display:none; }
}
"
)))

footer <- tags$div(class = "app-footer",
  "Portfolio demo by Dexin Gong · synthetic data · built with R Shiny · ",
  tags$a(href = "https://github.com/dexinGONG/school-vaccination-dashboard", target = "_blank", "source"))

ui <- page_navbar(
  id = "page",
  title = tags$span(class = "brand",
    tags$span(class = "brand-mark", "SVM"),
    tags$span(tags$span(class = "brand-name", "School Vaccination Monitor"),
      tags$span(class = "brand-sub", "HPV campaign dashboard · synthetic demo"))),
  window_title = "School Vaccination Monitor (demo)",
  theme = bs_theme(version = 5, bg = "#ffffff", fg = palette$ink, primary = palette$primary,
    base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto",
      "Helvetica Neue", "Arial", "sans-serif"),
    "border-radius" = "8px", "font-size-base" = "0.95rem"),
  bg = "#ffffff",
  fillable = FALSE,
  header = tagList(css, tags$div(class = "page-wrap", style = "padding-top:1rem", synthetic_banner, filter_bar)),
  footer = footer,
  nav_panel("Overview", value = "overview", uiOutput("overview")),
  nav_panel("Geography", value = "geography", uiOutput("geography")),
  nav_panel("Data quality", value = "quality", uiOutput("quality")),
  nav_spacer(),
  nav_panel("About", value = "about", about_ui(meta))
)

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {
  region <- reactive(input$region %||% ALL_REGIONS)
  province <- reactive(input$province %||% ALL_PROVINCES)
  district <- reactive(input$district %||% ALL_DISTRICTS)

  # Region -> Province -> District cascade. A broader choice clears the
  # narrower ones so the scope can never contradict itself.
  observeEvent(region(), {
    updateSelectInput(session, "province", choices = province_choices(snapshot, region()), selected = ALL_PROVINCES)
    updateSelectInput(session, "district", choices = district_choices(snapshot, region(), ALL_PROVINCES),
      selected = ALL_DISTRICTS)
  }, ignoreInit = TRUE)

  observeEvent(province(), {
    current <- isolate(district())
    choices <- district_choices(snapshot, region(), province())
    updateSelectInput(session, "district", choices = choices,
      selected = if (current %in% choices) current else ALL_DISTRICTS)
  }, ignoreInit = TRUE)

  observeEvent(input$reset, {
    updateSelectInput(session, "region", selected = ALL_REGIONS)
    updateSelectInput(session, "province", choices = ALL_PROVINCES, selected = ALL_PROVINCES)
    updateSelectInput(session, "district", choices = ALL_DISTRICTS, selected = ALL_DISTRICTS)
  })

  rows <- reactive(scope_rows(snapshot, region(), province(), district()))
  totals <- reactive(scope_totals(rows()))
  label <- reactive(scope_label(region(), province(), district()))
  areas <- reactive(breakdown(rows(), region(), province(), district()))
  bars <- reactive(bar_data(areas()))
  bar_meta <- reactive({
    b <- areas()
    show <- identical(district(), ALL_DISTRICTS) && nrow(b) > 1
    title <- switch(attr(b, "level"), region = "Doses by region", province = "Doses by province",
      "Doses by district")
    list(show = show, title = title, height = max(300, min(540, 52 + 26 * if (show) nrow(bars()) else 0)))
  })

  output$overview <- renderUI({
    if (nrow(rows()) == 0) return(empty_state())
    overview_ui(totals(), label(), bar_meta())
  })

  output$trend_chart <- renderEcharts4r({
    grain <- input$grain %||% "week"
    data <- trend_data(snapshot, rows()$code, grain)
    req(nrow(data) > 0)
    axis_fmt <- switch(grain,
      month = "function(v){return ['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'][+v.slice(5)-1];}",
      week = "function(v){var d=new Date(v+'T00:00:00');return d.toLocaleDateString('en-GB',{day:'numeric',month:'short'});}",
      day = "function(v){var d=new Date(v+'T00:00:00');return d.getDate()%5===0?d.toLocaleDateString('en-GB',{day:'numeric',month:'short'}):'';}")
    title_js <- switch(grain,
      month = "var t=new Date(p[0].axisValue+'-01T00:00:00').toLocaleString('en-GB',{month:'long',year:'numeric'});",
      week = "var t='Week starting '+new Date(p[0].axisValue+'T00:00:00').toLocaleDateString('en-GB',{day:'numeric',month:'short',year:'numeric'});",
      day = "var t=new Date(p[0].axisValue+'T00:00:00').toLocaleDateString('en-GB',{day:'numeric',month:'long',year:'numeric'});")
    echart(list(
      animationDuration = 400,
      grid = list(left = 8, right = 8, top = 12, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
        formatter = htmlwidgets::JS(paste0("function(p){", title_js,
          "return '<b>'+t+'</b><br/>Doses reported: <b>'+(p[0].value||0).toLocaleString('en-US')+'</b><br/>Reports submitted: '+(p[0].data.reports||0).toLocaleString('en-US');}"))),
      xAxis = list(type = "category", data = data$period, axisTick = list(show = FALSE),
        axisLine = list(lineStyle = list(color = palette$muted)),
        axisLabel = c(axis_text, list(formatter = htmlwidgets::JS(axis_fmt)))),
      yAxis = list(type = "value", splitLine = list(lineStyle = list(color = palette$grid)),
        axisLabel = c(axis_text, list(formatter = k_formatter))),
      series = list(list(name = "Doses reported", type = "bar", barCategoryGap = "28%",
        itemStyle = list(color = palette$primary, borderRadius = c(3, 3, 0, 0)),
        data = lapply(seq_len(nrow(data)), function(i) list(value = data$vaccinated[i], reports = data$reports[i]))))
    ))
  })

  output$bar_chart <- renderEcharts4r({
    req(isTRUE(bar_meta()$show))
    data <- bars()
    # ECharts draws the first category at the bottom; reverse so the largest
    # area is on top and "Other" stays last.
    data <- data[rev(seq_len(nrow(data))), , drop = FALSE]
    colours <- ifelse(data$is_other, palette$muted, palette$primary)
    echart(list(
      animationDuration = 400,
      grid = list(left = 8, right = 36, top = 8, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
        backgroundColor = "#ffffff", borderColor = "#e3e7ec", borderWidth = 1, padding = c(8, 10),
        textStyle = list(color = palette$ink, fontSize = 12),
        extraCssText = "box-shadow:0 4px 16px rgba(20,39,51,0.10);border-radius:8px;",
        formatter = htmlwidgets::JS(paste0(
          "function(p){var d=p[0].data;",
          "var r=function(k,v){return '<div style=\"display:flex;justify-content:space-between;gap:22px;line-height:1.55\"><span style=\"color:#55606d\">'+k+'</span><span style=\"font-weight:600\">'+v+'</span></div>';};",
          "var hr='<div style=\"height:1px;background:#edf0f3;margin:5px 0\"></div>';",
          "return '<div style=\"min-width:180px;max-width:240px\"><div style=\"font-weight:700;margin-bottom:5px\">'+d.nm+'</div>'",
          "+r('Doses reported',d.vax)+r('Coverage',d.cov)+r('Eligible',d.elig)+hr",
          "+r('Schools reached',d.sch)+r('Target schools',d.tgt)+r('School coverage',d.comp)+hr",
          "+r('Districts reporting',d.rep)+'</div>';}"))),
      xAxis = list(type = "value", splitLine = list(lineStyle = list(color = palette$grid)),
        axisLabel = c(axis_text, list(hideOverlap = TRUE, formatter = k_formatter))),
      yAxis = list(type = "category", data = as.list(data$name), axisTick = list(show = FALSE),
        axisLabel = c(axis_text, list(width = 118, overflow = "truncate")),
        axisLine = list(lineStyle = list(color = palette$muted))),
      series = list(list(name = "Doses reported", type = "bar", barMaxWidth = 15,
        label = list(show = TRUE, position = "right", color = palette$ink2, fontSize = 11,
          formatter = htmlwidgets::JS("function(p){return p.value>=1000?(p.value/1000).toFixed(1)+'k':p.value;}")),
        itemStyle = list(borderRadius = c(0, 3, 3, 0)),
        data = lapply(seq_len(nrow(data)), function(i) list(
          value = data$vaccinated[i], itemStyle = list(color = colours[i]),
          nm = data$name[i],
          vax = number_label(data$vaccinated[i]),
          cov = rate_with_parts(data$coverage[i], data$coverage_numerator[i], data$eligible_population[i]),
          elig = if (data$eligible_population[i] > 0) number_label(data$eligible_population[i]) else "N/A",
          sch = number_label(data$schools_conducted[i]),
          tgt = if (data$target_schools[i] > 0) number_label(data$target_schools[i]) else "N/A",
          comp = rate_with_parts(data$compliance[i], data$compliance_numerator[i], data$target_schools[i]),
          rep = paste0(number_label(data$district_reporting[i]), " / ", number_label(data$district_total[i]))))))
    ))
  })

  output$geography <- renderUI({
    if (nrow(rows()) == 0) return(empty_state())
    geography_ui(label(), attr(areas(), "level"))
  })

  output$geo_table <- renderReactable({
    data <- areas()
    level <- attr(data, "level")
    header <- switch(level, region = "Region", province = "Province", "District")
    t <- totals()
    clickable <- !identical(level, "name") || identical(district(), ALL_DISTRICTS)
    rate_cell <- function(value) {
      if (is.na(value)) return(tags$span(class = "geo-na", "N/A"))
      if (value > 1) return(tags$span(class = "rate-over",
        title = "Reported value exceeds the recorded target: kept as reported, see Data quality",
        percent_label(value, 1)))
      percent_label(value, 1)
    }
    count_or_na <- function(value) if (is.na(value) || value <= 0) tags$span(class = "geo-na", "N/A") else number_label(value)
    reactable(data,
      defaultSorted = list(vaccinated = "desc"),
      pagination = FALSE, highlight = TRUE, compact = TRUE, borderless = TRUE,
      searchable = nrow(data) > 12,
      onClick = if (clickable) htmlwidgets::JS("function(r){Shiny.setInputValue('geo_click', r.original.name, {priority:'event'})}"),
      rowStyle = if (clickable) list(cursor = "pointer"),
      theme = reactableTheme(headerStyle = list(borderBottom = "1px solid #e3e7ec"),
        rowHighlightStyle = list(background = "#f2f6fb")),
      columns = list(
        name = colDef(name = header, minWidth = 200, footer = "All areas in scope",
          cell = function(value) tags$div(class = "geo-name", value,
            if (clickable) tags$span(class = "geo-drill", switch(level, region = "View provinces ›",
              province = "View districts ›", "Select ›")))),
        district_total = colDef(show = FALSE),
        coverage_numerator = colDef(show = FALSE),
        compliance_numerator = colDef(show = FALSE),
        district_reporting = colDef(name = "Districts reporting", align = "right", minWidth = 110,
          footer = paste0(number_label(t$district_reporting), " / ", number_label(t$district_total)),
          cell = function(value, index) paste0(number_label(value), " / ", number_label(data$district_total[index]))),
        target_schools = colDef(name = "Target schools", align = "right", minWidth = 100,
          cell = count_or_na, footer = number_label(t$compliance_denominator)),
        schools_conducted = colDef(name = "Schools reached", minWidth = 150,
          footer = number_label(t$schools_conducted),
          cell = function(value) tags$div(class = "num-bar", tags$span(class = "n", number_label(value)),
            bar_track(value / max(data$schools_conducted, 1), palette$primary))),
        compliance = colDef(name = "School coverage", align = "right", minWidth = 100,
          footer = rate_label(t$compliance), cell = rate_cell),
        eligible_population = colDef(name = "Eligible", align = "right", minWidth = 100,
          cell = count_or_na, footer = number_label(t$coverage_denominator)),
        vaccinated = colDef(name = "Vaccinated", minWidth = 160, footer = number_label(t$vaccinated),
          cell = function(value) tags$div(class = "num-bar", tags$span(class = "n", number_label(value)),
            bar_track(value / max(data$vaccinated, 1), palette$accent))),
        coverage = colDef(name = "Coverage", align = "right", minWidth = 90,
          footer = rate_label(t$coverage), cell = rate_cell)
      ),
      defaultColDef = colDef(footerStyle = list(fontWeight = 600, color = palette$ink2, borderTop = "1px solid #e3e7ec"))
    )
  })

  observeEvent(input$geo_click, {
    clicked <- input$geo_click
    if (identical(region(), ALL_REGIONS)) {
      updateSelectInput(session, "region", selected = clicked)
    } else if (identical(province(), ALL_PROVINCES)) {
      updateSelectInput(session, "province", choices = province_choices(snapshot, region()), selected = clicked)
    } else {
      updateSelectInput(session, "district", choices = district_choices(snapshot, region(), province()),
        selected = clicked)
    }
  })

  output$quality <- renderUI(quality_ui(meta, flag_summary(rows()), totals(), label()))
}

shinyApp(ui, server)
