# School Vaccination Monitor: synthetic demo dashboard.

# Under an LC_CTYPE=C process, htmltools byte-escapes non-ASCII characters.
# Force a UTF-8 ctype so labels render however the app is launched.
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
P <- PALETTE

# ---- Hex map geometry ----------------------------------------------------------
hex_geojson <- function(districts) {
  feats <- lapply(seq_len(nrow(districts)), function(i) {
    cx <- sqrt(3) * (districts$q[i] + districts$r[i] / 2)
    cy <- -1.5 * districts$r[i]
    ang <- (60 * 0:6 - 30) * pi / 180
    ring <- lapply(seq_along(ang), function(k) c(cx + 0.97 * cos(ang[k]), cy + 0.97 * sin(ang[k])))
    list(type = "Feature", properties = list(name = districts$code[i]),
      geometry = list(type = "Polygon", coordinates = list(ring)))
  })
  list(type = "FeatureCollection", features = feats)
}
HEX <- hex_geojson(snapshot$districts)
snapshot$districts$cx <- sqrt(3) * (snapshot$districts$q + snapshot$districts$r / 2)
snapshot$districts$cy <- -1.5 * snapshot$districts$r

# Boundary segments between hexes of different regions / provinces, plus the
# coastline, computed once. Each segment joins the two corners a hex shares
# with its neighbour.
hex_edges <- function(d) {
  key <- paste(d$q, d$r)
  dq <- c(1, 1, 0, -1, -1, 0); dr <- c(0, -1, -1, 0, 1, 1)
  ang <- (60 * 0:5 - 30) * pi / 180
  out <- list(region = list(), province = list(), coast = list())
  for (i in seq_len(nrow(d))) {
    corners <- cbind(d$cx[i] + 0.995 * cos(ang), d$cy[i] + 0.995 * sin(ang))
    for (k in 1:6) {
      nq <- d$q[i] + dq[k]; nr <- d$r[i] + dr[k]
      j <- match(paste(nq, nr), key)
      nx <- sqrt(3) * (nq + nr / 2); ny <- -1.5 * nr
      mid <- c((d$cx[i] + nx) / 2, (d$cy[i] + ny) / 2)
      two <- order((corners[, 1] - mid[1])^2 + (corners[, 2] - mid[2])^2)[1:2]
      seg <- list(coords = list(round(corners[two[1], ], 3), round(corners[two[2], ], 3)))
      type <- if (is.na(j)) "coast" else if (j < i) NA else if (d$region[j] != d$region[i]) "region" else if (d$province[j] != d$province[i]) "province" else NA
      if (!is.na(type)) out[[type]][[length(out[[type]]) + 1]] <- seg
    }
  }
  out
}
EDGES <- hex_edges(snapshot$districts)
REGION_LABELS <- stats::aggregate(cbind(cx, cy) ~ region, snapshot$districts, mean)

axis_text <- list(color = P$ink2, fontSize = 11)
k_fmt <- htmlwidgets::JS("function(v){return v>=1000?(v/1000)+'k':v;}")
pct_fmt <- htmlwidgets::JS("function(v){return Math.round(v*100)+'%';}")
toolbox <- list(right = 4, top = 0, itemSize = 13, feature = list(
  saveAsImage = list(title = "Save as PNG", pixelRatio = 2, name = "school-vaccination-monitor")))

echart <- function(options) {
  options$textStyle <- list(fontFamily = "Inter, -apple-system, Segoe UI, Roboto, sans-serif")
  options$toolbox <- options$toolbox %||% toolbox
  e_charts(height = NULL) |> e_list(options)
}

# ---- Layout --------------------------------------------------------------------
cohort_choices <- stats::setNames(rev(meta$cohorts),
  vapply(rev(meta$cohorts), function(c) cohort_label(c, meta$current_cohort), character(1)))

filter_bar <- conditionalPanel("input.page !== 'methods'",
  tags$div(class = "filter-bar", role = "region", `aria-label` = "Filters",
    tags$div(class = "filter-fields",
      selectInput("cohort", "Cohort", choices = cohort_choices, width = "250px"),
      selectInput("region", "Region", choices = region_choices(snapshot), width = "210px"),
      selectInput("province", "Province", choices = ALL_PROVINCES, width = "210px"),
      selectInput("district", "District", choices = ALL_DISTRICTS, width = "210px"),
      actionLink("reset", "Reset", class = "reset-link")),
    tags$div(class = "filter-meta", tags$span(class = "dot"),
      paste0("Data to ", format(meta$as_of, "%d %b %Y"), " · synthetic"))))

synthetic_banner <- tags$div(class = "synthetic-banner", role = "note",
  tags$strong("Demo with synthetic data."),
  " Aurelia is a fictional country; every figure is generated from a fixed seed. ",
  "Not affiliated with any government or organisation.")

css_tokens <- sprintf(":root{--primary:%s;--primary-dark:%s;--accent:%s;--ink:%s;--ink2:%s;--line:%s;--canvas:%s;}",
  P$primary, P$primary_dark, P$accent, P$ink, P$ink2, P$line, P$canvas)

css <- tags$style(HTML(paste0(css_tokens, "
body{background:var(--canvas);color:var(--ink);font-family:Inter,-apple-system,'Segoe UI',Roboto,sans-serif;font-feature-settings:'tnum' 1,'cv11' 1;}
.navbar{background:#fff !important;border-bottom:1px solid var(--line);box-shadow:0 1px 0 rgba(20,35,46,.02);padding:.3rem 0;}
.navbar .nav-link{font-weight:550;color:var(--ink2);padding:.95rem .8rem !important;border-bottom:2px solid transparent;font-size:.92rem;}
.navbar .nav-link:hover{color:var(--ink);}
.navbar .nav-link.active{color:var(--primary-dark) !important;border-bottom-color:var(--primary);}
.brand{display:flex;align-items:center;gap:.7rem;line-height:1.1;}
.brand-mark{width:32px;height:32px;border-radius:9px;background:linear-gradient(135deg,#0E7C86 0%,#0B4F5C 55%,#7A5AF8 140%);display:inline-flex;align-items:center;justify-content:center;color:#fff;font-weight:800;font-size:.72rem;letter-spacing:.02em;}
.brand-name{font-weight:750;font-size:1.02rem;color:var(--ink);letter-spacing:-.01em;}
.brand-sub{display:block;font-size:.74rem;color:var(--ink2);font-weight:500;}
.page-wrap,.navbar + .container-fluid > .tab-content,body > .container-fluid > .tab-content{max-width:1440px;margin:0 auto;padding-left:1.25rem;padding-right:1.25rem;}
.synthetic-banner{background:linear-gradient(90deg,#F1EEFF,#EAF6F5);color:#3D2F86;border:1px solid #DDD6FE;border-radius:10px;padding:.5rem .9rem;font-size:.82rem;margin-bottom:.85rem;}
.filter-bar{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-end;gap:.75rem 1.5rem;background:#fff;border:1px solid var(--line);border-radius:14px;padding:.7rem 1rem .05rem;margin-bottom:1.2rem;}
.filter-fields{display:flex;flex-wrap:wrap;gap:.2rem .9rem;align-items:flex-end;}
.filter-bar .form-group{margin-bottom:.65rem;}
.filter-bar label{font-size:.7rem;font-weight:650;letter-spacing:.04em;text-transform:uppercase;color:var(--ink2);margin-bottom:.2rem;}
.reset-link{font-size:.85rem;margin-bottom:1.15rem;color:var(--ink2);}
.filter-meta{font-size:.8rem;color:var(--ink2);margin-bottom:.9rem;display:flex;align-items:center;gap:.4rem;}
.dot{width:7px;height:7px;border-radius:50%;background:var(--accent);display:inline-block;}
.scope-head{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-end;gap:.5rem 1rem;margin:.1rem 0 .9rem;}
.scope-kicker{font-size:.74rem;font-weight:700;letter-spacing:.06em;text-transform:uppercase;color:var(--primary);}
.scope-head h1{font-size:1.75rem;font-weight:780;margin:.1rem 0 0;letter-spacing:-.02em;display:flex;align-items:center;gap:.6rem;flex-wrap:wrap;}
.chips{display:inline-flex;gap:.4rem;}
.chip{font-size:.72rem;font-weight:600;border-radius:999px;padding:.15rem .55rem;background:#EEF2F4;color:var(--ink2);}
.btn-export{background:#fff;border:1px solid var(--line);color:var(--primary-dark);font-weight:600;font-size:.85rem;border-radius:9px;padding:.42rem .85rem;}
.btn-export:hover{background:#EAF6F5;border-color:#A8D8D6;color:var(--primary-dark);}
.hero-grid{display:grid;grid-template-columns:1.35fr 1fr 1fr 1fr;gap:1rem;margin-bottom:1rem;}
.stat-grid{display:grid;grid-template-columns:repeat(3,1fr);gap:1rem;margin-bottom:1rem;}
.stat-grid:has(> :nth-child(4):last-child){grid-template-columns:repeat(4,1fr);}
.stat-tile{background:#fff;border:1px solid var(--line);border-radius:14px;padding:1rem 1.15rem 1.05rem;position:relative;box-shadow:0 1px 2px rgba(20,35,46,.03);}
.stat-tile.primary{background:linear-gradient(160deg,#0B4F5C 0%,#0E7C86 100%);color:#fff;border:0;}
.stat-tile.primary .stat-label,.stat-tile.primary .stat-detail,.stat-tile.primary .stat-note{color:rgba(255,255,255,.86);}
.stat-tile.primary .scope-mark{border-bottom-color:rgba(255,255,255,.6);}
.stat-tile.warn{border-top:3px solid #D1495B;}
.stat-label{font-size:.8rem;font-weight:650;color:var(--ink2);letter-spacing:.01em;}
.stat-value{font-size:2.15rem;font-weight:780;line-height:1.1;margin-top:.3rem;letter-spacing:-.02em;}
.hero .stat-value{font-size:2.9rem;}
.stat-detail{font-size:.86rem;color:var(--ink);margin-top:.45rem;display:flex;flex-wrap:wrap;gap:.3rem .7rem;align-items:center;}
.stat-note{font-size:.76rem;color:var(--ink2);margin-top:.4rem;line-height:1.35;}
.tile-chip{margin-top:.35rem;}
.delta{font-weight:650;font-size:.8rem;border-radius:999px;padding:.05rem .5rem;}
.delta.up{background:rgba(255,255,255,.18);color:#C9F2E6;}
.delta.down{background:rgba(255,255,255,.18);color:#FFD2D8;}
.progress-wrap{margin-top:.7rem;}
.progress-track{position:relative;height:10px;border-radius:999px;background:rgba(255,255,255,.22);}
.progress-fill{height:100%;border-radius:999px;}
.stat-tile.primary .progress-fill{background:#fff !important;}
.progress-target{position:absolute;top:-4px;width:2px;height:18px;background:#FFD166;border-radius:2px;}
.progress-scale{position:relative;height:1rem;font-size:.68rem;margin-top:.3rem;color:rgba(255,255,255,.7);}
.progress-target-label{position:absolute;transform:translateX(-85%);white-space:nowrap;color:#FFD166;font-weight:650;}
.status-chip{display:inline-block;font-size:.74rem;font-weight:650;border-radius:999px;padding:.12rem .55rem;border:1px solid transparent;white-space:nowrap;}
.panel{border:1px solid var(--line);border-radius:14px;box-shadow:0 1px 2px rgba(20,35,46,.03);margin-bottom:1rem;}
.panel .card-header{background:#fff;border-bottom:0;padding:.95rem 1.15rem 0;border-radius:14px 14px 0 0;}
.panel-head{display:flex;justify-content:space-between;align-items:flex-start;gap:1rem;}
.panel-head .form-group{margin:0;}
.panel .card-body{padding:.6rem 1.15rem 1rem;}
.panel .card-footer{background:#fff;font-size:.76rem;color:var(--ink2);border-top:1px solid var(--line);border-radius:0 0 14px 14px;}
.panel-title{font-weight:700;font-size:1rem;letter-spacing:-.005em;}
.panel-subtitle{font-size:.8rem;color:var(--ink2);margin-top:.15rem;}
.messages{list-style:none;padding:0;margin:0;display:flex;flex-direction:column;gap:.65rem;}
.msg{display:flex;gap:.65rem;font-size:.9rem;line-height:1.45;color:#25343F;}
.msg-icon{flex:0 0 8px;height:8px;border-radius:50%;margin-top:.45rem;background:var(--primary);}
.msg-pace .msg-icon{background:#E3A008;} .msg-areas .msg-icon{background:#D1495B;} .msg-refusal .msg-icon{background:#D1495B;}
.msg-completion .msg-icon{background:var(--accent);} .msg-safety .msg-icon{background:#5FB3B5;} .msg-stock .msg-icon{background:#8A96A3;}
.signal-grid{display:grid;grid-template-columns:repeat(4,1fr);gap:1rem;margin-bottom:1rem;}
.signal{background:#fff;border:1px solid var(--line);border-radius:14px;padding:.85rem 1rem;border-left:4px solid var(--muted);}
.signal-red{border-left-color:#D1495B;} .signal-amber{border-left-color:#E3A008;} .signal-green{border-left-color:#1A9E77;}
.signal-title{font-size:.74rem;font-weight:700;letter-spacing:.05em;text-transform:uppercase;color:var(--ink2);}
.signal-value{font-size:1.35rem;font-weight:760;margin-top:.15rem;letter-spacing:-.01em;}
.signal-detail{font-size:.8rem;color:var(--ink2);margin-top:.1rem;}
.chart-controls{display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:.25rem 1rem;}
.chart-controls .form-check{margin:0;font-size:.8rem;color:var(--ink2);}
.chart-controls .shiny-input-container{width:auto !important;margin-bottom:0;}
.funnel{display:flex;flex-direction:column;gap:.55rem;padding-top:.3rem;}
.funnel-label{display:flex;justify-content:space-between;font-size:.84rem;color:var(--ink);}
.funnel-bar-wrap{background:#F0F4F5;border-radius:8px;height:24px;margin-top:.2rem;}
.funnel-bar{height:100%;border-radius:8px;display:flex;align-items:center;justify-content:flex-end;padding-right:.45rem;}
.funnel-bar span{font-size:.72rem;font-weight:700;color:#fff;}
.funnel-drop{font-size:.74rem;color:#B5475A;margin-top:.15rem;}
.bar-track{height:8px;background:#EEF2F4;border-radius:4px;overflow:hidden;flex:1;}
.bar-fill{height:100%;border-radius:4px;}
.num-bar{display:flex;align-items:center;gap:.6rem;}
.num-bar .n{min-width:3.4rem;text-align:right;font-variant-numeric:tabular-nums;}
.cov-cell{display:flex;align-items:center;gap:.55rem;}
.cov-cell .n{min-width:3rem;text-align:right;font-weight:650;}
.cov-track{position:relative;flex:1;height:8px;border-radius:4px;background:#EEF2F4;min-width:70px;}
.cov-fill{height:100%;border-radius:4px;}
.cov-target{position:absolute;top:-3px;width:2px;height:14px;background:#14232E;opacity:.55;}
.geo-name{font-weight:650;}
.geo-sub{font-size:.74rem;color:var(--ink2);}
.geo-na{font-size:.78rem;color:var(--ink2);}
.geo-drill{color:var(--primary);font-size:.74rem;margin-left:.45rem;opacity:0;transition:opacity .15s;}
.rt-tr:hover .geo-drill{opacity:1;}
.rate-over{color:#A8650A;font-weight:650;border-bottom:1px dotted #E0B579;cursor:help;}
.scope-mark{border-bottom:1px dotted #9AA4B2;cursor:help;}
.check-group{font-size:.74rem;font-weight:700;letter-spacing:.05em;text-transform:uppercase;color:var(--ink2);margin:.9rem 0 .35rem;}
.check-group:first-child{margin-top:.2rem;}
.check-row{border:1px solid var(--line);border-radius:10px;background:#fff;margin-bottom:.4rem;}
.check-row summary{list-style:none;display:flex;align-items:center;gap:.65rem;padding:.55rem .8rem;cursor:pointer;}
.check-row summary::-webkit-details-marker{display:none;}
.check-icon{width:22px;height:22px;border-radius:50%;display:inline-flex;align-items:center;justify-content:center;font-size:.75rem;font-weight:800;flex:0 0 22px;}
.is-ok .check-icon{background:#E3F5EE;color:#1A9E77;}
.is-flag .check-icon{background:#FCE8EB;color:#D1495B;}
.check-name{font-weight:600;font-size:.9rem;flex:1;}
.check-count{font-size:.82rem;color:var(--ink2);white-space:nowrap;}
.is-flag .check-count{color:#B5475A;font-weight:650;}
.check-body{padding:0 .8rem .7rem 2.75rem;font-size:.84rem;color:#3D4A57;}
.check-names{margin-top:.35rem;color:var(--ink2);}
.def-list dt{font-weight:700;margin-top:.7rem;font-size:.9rem;}
.def-list dd{color:#3D4A57;font-size:.87rem;margin-bottom:0;}
.empty-state{text-align:center;padding:2.5rem 1rem;background:#fff;border:1px dashed #CFD6DE;border-radius:12px;color:var(--ink2);}
.empty-state h3{font-size:1.05rem;color:var(--ink);margin-top:.5rem;}
.empty-icon{font-size:2rem;color:#9AA6B2;}
.app-footer{font-size:.75rem;color:#7B8692;padding:1.5rem 0 .6rem;text-align:center;}
.app-footer a{color:#55606D;}
.ReactTable,.rt-table{font-size:.86rem;}
.rt-th{font-size:.74rem;color:var(--ink2);font-weight:700;letter-spacing:.03em;text-transform:uppercase;}
.print-only{display:none;}
@media (max-width:1199.98px){.hero-grid{grid-template-columns:1fr 1fr;}.signal-grid{grid-template-columns:1fr 1fr;}.stat-grid,.stat-grid:has(> :nth-child(4):last-child){grid-template-columns:1fr 1fr;}}
@media (max-width:575.98px){.hero-grid,.signal-grid,.stat-grid,.stat-grid:has(> :nth-child(4):last-child){grid-template-columns:1fr;}
 .filter-fields,.filter-fields .form-group,.filter-fields .shiny-input-container{width:100% !important;}
 .scope-head h1{font-size:1.35rem;} .brand-sub{display:none;} .hero .stat-value{font-size:2.3rem;}}
@media print{
 @page{size:A4 landscape;margin:9mm;}
 body{background:#fff;-webkit-print-color-adjust:exact;print-color-adjust:exact;font-size:11px;}
 .navbar,.filter-bar,.btn-export,.app-footer,.synthetic-banner,.chart-controls,.rt-search{display:none !important;}
 .tab-pane:not(.active){display:none !important;}
 .print-only{display:block;font-size:10px;color:#5B6B78;margin:-.4rem 0 .6rem;}
 .page-wrap,.tab-content{max-width:none !important;padding:0 !important;}
 .tab-content{zoom:.74;}
 .hero-grid{grid-template-columns:1.35fr 1fr 1fr 1fr !important;gap:.5rem;}
 .signal-grid{grid-template-columns:repeat(4,1fr) !important;gap:.5rem;}
 .bslib-grid{display:grid !important;grid-template-columns:5fr 7fr !important;gap:.5rem !important;}
 .bslib-grid > *{grid-column:auto / span 1 !important;min-width:0;}
 .html-widget,.html-widget > div{width:100% !important;}
 .html-widget canvas{max-width:100% !important;height:auto !important;}
 .status-panel{break-before:page;}
 .ReactTable{font-size:10px !important;} .rt-table{overflow:visible !important;}
 .messages{gap:.35rem;} .msg{font-size:10.5px;}
 .panel,.stat-tile,.signal{break-inside:avoid;box-shadow:none;margin-bottom:.5rem;}
 .stat-value{font-size:1.6rem;} .hero .stat-value{font-size:2rem;}
 .scope-head h1{font-size:1.3rem;}
}
")))

footer <- tags$div(class = "app-footer",
  "Portfolio demo by Dexin Gong · synthetic data · R Shiny · ",
  tags$a(href = "https://github.com/dexinGONG/school-vaccination-dashboard", target = "_blank", "source code"))

ui <- page_navbar(
  id = "page",
  title = tags$span(class = "brand",
    tags$span(class = "brand-mark", "SVM"),
    tags$span(tags$span(class = "brand-name", "School Vaccination Monitor"),
      tags$span(class = "brand-sub", "HPV programme · synthetic demo"))),
  window_title = "School Vaccination Monitor (demo)",
  theme = bs_theme(version = 5, bg = "#ffffff", fg = P$ink, primary = P$primary,
    base_font = font_collection("Inter", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
    "border-radius" = "9px", "font-size-base" = "0.94rem"),
  bg = "#ffffff",
  fillable = FALSE,
  header = tagList(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    css, tags$div(class = "page-wrap", style = "padding-top:1rem", synthetic_banner, filter_bar)),
  footer = footer,
  nav_panel("Summary", value = "summary", uiOutput("summary")),
  nav_panel("Progress", value = "progress", uiOutput("progress")),
  nav_panel("Map & equity", value = "map", uiOutput("map_page")),
  nav_panel("Safety & supply", value = "safety", uiOutput("safety")),
  nav_panel("Areas", value = "areas", uiOutput("areas")),
  nav_panel("Data quality", value = "quality", uiOutput("quality")),
  nav_spacer(),
  nav_panel("Methods", value = "methods", methods_ui(meta))
)

# ---- Server ---------------------------------------------------------------------
server <- function(input, output, session) {
  cohort <- reactive(as.integer(input$cohort %||% meta$current_cohort))
  region <- reactive(input$region %||% ALL_REGIONS)
  province <- reactive(input$province %||% ALL_PROVINCES)
  district <- reactive(input$district %||% ALL_DISTRICTS)
  drill <- reactiveValues(province = NULL, district = NULL)

  # Shareable links: ?tab=map&cohort=2025&region=Southern%20Valley
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    if (!is.null(q$cohort) && q$cohort %in% meta$cohorts) updateSelectInput(session, "cohort", selected = q$cohort)
    if (!is.null(q$region) && q$region %in% snapshot$districts$region) updateSelectInput(session, "region", selected = q$region)
    if (!is.null(q$tab) && q$tab %in% c("summary", "progress", "map", "safety", "areas", "quality", "methods")) nav_select("page", q$tab)
  }, once = TRUE)

  # Region -> Province -> District cascade. A pending drill (from a map or table
  # click) carries the narrower choice through the cascade.
  observeEvent(region(), {
    sel <- drill$province; drill$province <- NULL
    updateSelectInput(session, "province", choices = province_choices(snapshot, region()),
      selected = sel %||% ALL_PROVINCES)
    if (is.null(sel)) updateSelectInput(session, "district",
      choices = district_choices(snapshot, region(), ALL_PROVINCES), selected = ALL_DISTRICTS)
  }, ignoreInit = TRUE)

  observeEvent(province(), {
    sel <- drill$district; drill$district <- NULL
    current <- isolate(district())
    choices <- district_choices(snapshot, region(), province())
    updateSelectInput(session, "district", choices = choices,
      selected = if (!is.null(sel) && sel %in% choices) sel else if (current %in% choices) current else ALL_DISTRICTS)
  }, ignoreInit = TRUE)

  observeEvent(input$reset, {
    drill$province <- NULL; drill$district <- NULL
    updateSelectInput(session, "region", selected = ALL_REGIONS)
    updateSelectInput(session, "province", choices = ALL_PROVINCES, selected = ALL_PROVINCES)
    updateSelectInput(session, "district", choices = ALL_DISTRICTS, selected = ALL_DISTRICTS)
  })

  focus_district <- function(code) {
    d <- snapshot$districts[snapshot$districts$code == code, ]
    if (nrow(d) != 1) return()
    if (!identical(region(), d$region)) {
      drill$province <- d$province; drill$district <- d$name
      updateSelectInput(session, "region", selected = d$region)
    } else if (!identical(province(), d$province)) {
      drill$district <- d$name
      updateSelectInput(session, "province", choices = province_choices(snapshot, region()), selected = d$province)
    } else {
      updateSelectInput(session, "district", selected = d$name)
    }
  }

  focus_area <- function(name) {
    if (identical(region(), ALL_REGIONS)) {
      updateSelectInput(session, "region", selected = name)
    } else if (identical(province(), ALL_PROVINCES)) {
      updateSelectInput(session, "province", choices = province_choices(snapshot, region()), selected = name)
    } else {
      updateSelectInput(session, "district", choices = district_choices(snapshot, region(), province()), selected = name)
    }
  }
  observeEvent(input$area_click, focus_area(input$area_click))
  observeEvent(input$map_click, focus_district(input$map_click))

  codes <- reactive(scope_codes(snapshot, region(), province(), district()))
  rows <- reactive(cohort_rows(snapshot, codes(), cohort()))
  prev_rows <- reactive(if (cohort() > min(meta$cohorts)) cohort_rows(snapshot, codes(), cohort() - 1) else NULL)
  totals <- reactive(scope_totals(rows(), snapshot, cohort()))
  prev_totals <- reactive(if (!is.null(prev_rows())) scope_totals(prev_rows(), snapshot, cohort() - 1) else NULL)
  label <- reactive(scope_label(region(), province(), district()))
  level <- reactive(breakdown_level(region(), province(), district()))
  areas <- reactive(breakdown(rows(), level(), snapshot, cohort(), prev_rows()))
  stock <- reactive(stock_status(snapshot, codes()))
  dose2_started <- reactive(round_info(snapshot, cohort(), 2)$started)

  # ---- Summary -------------------------------------------------------------------
  output$summary <- renderUI({
    req(nrow(rows()) > 0)
    t <- totals(); a <- areas(); st <- stock()
    pts <- summary_points(t, a, level_label(level()), prev_totals(), st, label())
    hes <- if (nrow(a) > 1) a[which.max(a$refusal_rate), ] else NULL
    signals <- tagList(
      signal_card("Refusal hotspot",
        if (!is.null(hes)) hes$name else rate_label(t$refusal_rate),
        if (!is.null(hes)) paste0(rate_label(hes$refusal_rate), " of girls on the roll refused · overall ", rate_label(t$refusal_rate))
        else "Share of girls on the roll whose parent refused",
        tone = if (!is.na(t$refusal_rate) && (if (!is.null(hes)) hes$refusal_rate else t$refusal_rate) > 0.08) "red" else "amber"),
      signal_card("Vaccine stock", if (is.null(st)) "N/A" else paste0(st$at_risk, " district", if (st$at_risk == 1) "" else "s"),
        "Under two weeks of stock at the current pace", tone = if (!is.null(st) && st$at_risk > 0) "red" else "green"),
      signal_card("Vaccine safety", paste0(t$aefi_serious, " serious AEFI"),
        paste0(t$aefi_nonserious, " non-serious · ", if (is.na(t$aefi_rate)) "N/A" else round(t$aefi_rate), " per 100,000 doses"),
        tone = if (t$aefi_serious > 0) "amber" else "green"),
      signal_card("Data confidence", if (is.na(t$confidence)) "N/A" else paste0(confidence_band(t$confidence), " · ", round(t$confidence)),
        paste0(rate_label(t$timeliness, 0), " of reports on time · ", t$flagged_districts, " districts flagged"),
        tone = switch(confidence_band(t$confidence), High = "green", Medium = "amber", "red")))
    summary_ui(t, prev_totals(), pts, label(), cohort(), meta, signals)
  })

  output$curve_chart <- renderEcharts4r({
    curves <- cumulative_curves(snapshot, codes())
    req(!is.null(curves), nrow(curves) > 0)
    t <- totals()
    n_weeks <- ceiling(as.integer(round_info(snapshot, cohort(), 1)$end - round_info(snapshot, cohort(), 1)$start + 1) / 7)
    weeks <- paste0("W", seq_len(n_weeks))
    cohorts <- rev(sort(unique(curves$cohort)))
    series <- lapply(seq_along(cohorts), function(i) {
      c <- cohorts[i]; cv <- curves[curves$cohort == c, ]
      current <- c == cohort()
      list(name = paste0(c, " cohort"), type = "line", smooth = TRUE, symbol = if (current) "circle" else "none",
        symbolSize = 5, z = if (current) 5 else 2,
        lineStyle = list(width = if (current) 3.2 else 1.6, type = if (current) "solid" else "dashed",
          color = if (current) P$primary else c("#8B6FD1", "#A6B1BB", "#C5CED6")[min(3, i)]),
        itemStyle = list(color = if (current) P$primary else c("#8B6FD1", "#A6B1BB", "#C5CED6")[min(3, i)]),
        areaStyle = if (current) list(color = list(type = "linear", x = 0, y = 0, x2 = 0, y2 = 1,
          colorStops = list(list(offset = 0, color = "rgba(14,124,134,0.18)"), list(offset = 1, color = "rgba(14,124,134,0)")))) else NULL,
        data = lapply(seq_len(n_weeks), function(w) { v <- cv$coverage[cv$week == w]; if (length(v)) round(v, 4) else NULL }),
        markLine = if (i == 1) list(silent = TRUE, symbol = "none",
          lineStyle = list(color = "#E3A008", type = "solid", width = 1.5),
          label = list(formatter = paste0("Target ", round(100 * t$target), "%"), position = "insideEndTop", color = "#B07A00", fontWeight = 600),
          data = list(list(yAxis = t$target))) else NULL)
    })
    cur <- curves[curves$cohort == cohort(), ]
    if (isTRUE(t$round_open) && nrow(cur) && !is.na(t$projected)) {
      last <- max(cur$week)
      proj <- vector("list", n_weeks)
      proj[[last]] <- round(cur$coverage[cur$week == last], 4)
      proj[[n_weeks]] <- round(t$projected, 4)
      series[[length(series) + 1]] <- list(name = "Projection", type = "line", connectNulls = TRUE, symbol = "emptyCircle",
        symbolSize = 6, lineStyle = list(type = "dashed", width = 2, color = P$primary), itemStyle = list(color = P$primary),
        data = proj)
    }
    echart(list(
      animationDuration = 500,
      grid = list(left = 6, right = 14, top = 38, bottom = 4, containLabel = TRUE),
      legend = list(top = 0, left = 0, icon = "roundRect", itemWidth = 14, itemHeight = 4, textStyle = list(color = P$ink2, fontSize = 11)),
      tooltip = list(trigger = "axis", valueFormatter = htmlwidgets::JS("function(v){return v==null?'–':(v*100).toFixed(1)+'%';}")),
      xAxis = list(type = "category", data = weeks, boundaryGap = FALSE, axisTick = list(show = FALSE),
        axisLine = list(lineStyle = list(color = P$muted)), axisLabel = axis_text),
      yAxis = list(type = "value", min = 0, max = 1, splitLine = list(lineStyle = list(color = P$grid)),
        axisLabel = c(axis_text, list(formatter = pct_fmt))),
      series = series))
  })

  output$status_table <- renderReactable({
    a <- areas()
    order_key <- match(a$status, STATUS_LEVELS)
    a <- a[order(order_key, a$coverage), , drop = FALSE]
    target <- meta$target_coverage
    reactable(a[, c("name", "coverage", "projected", "status", "target_gap", "refusal_rate", "completion_prev", "confidence")],
      pagination = nrow(a) > 15, defaultPageSize = 15, highlight = TRUE, compact = TRUE, borderless = TRUE,
      onClick = if (identical(district(), ALL_DISTRICTS) || level() != "name")
        htmlwidgets::JS("function(r){Shiny.setInputValue('area_click', r.original.name, {priority:'event'})}"),
      rowStyle = list(cursor = "pointer"),
      theme = reactableTheme(headerStyle = list(borderBottom = "1px solid #E3E8EC"), rowHighlightStyle = list(background = "#F2F8F8")),
      columns = list(
        name = colDef(name = level_label(level()), minWidth = 170, cell = function(v) tags$div(class = "geo-name", v, tags$span(class = "geo-drill", "Focus ›"))),
        coverage = colDef(name = "Dose 1 coverage", minWidth = 200, cell = function(v) coverage_cell(v, target)),
        projected = colDef(name = "Projected", align = "right", minWidth = 90, cell = function(v) rate_label(v, 0)),
        status = colDef(name = "Status", minWidth = 105, cell = function(v) status_chip(v)),
        target_gap = colDef(name = "Still to vaccinate", align = "right", minWidth = 120,
          cell = function(v) if (is.na(v)) tags$span(class = "geo-na", "N/A") else number_label(v)),
        refusal_rate = colDef(name = "Refusal", align = "right", minWidth = 80, cell = function(v) rate_label(v)),
        completion_prev = colDef(name = "Dose 2 completion*", align = "right", minWidth = 120, cell = function(v) rate_label(v)),
        confidence = colDef(name = "Data confidence", minWidth = 130, cell = function(v) band_chip(v))
      ))
  })

  coverage_cell <- function(v, target) {
    if (is.na(v)) return(tags$span(class = "geo-na", "N/A"))
    col <- if (v >= target) P$status[["On track"]] else if (v >= target - 0.25) P$primary else "#D1495B"
    tags$div(class = "cov-cell", tags$span(class = "n", rate_label(v)),
      tags$div(class = "cov-track", tags$div(class = "cov-fill", style = sprintf("width:%.1f%%;background:%s", 100 * min(1, v), col)),
        tags$div(class = "cov-target", style = sprintf("left:%.1f%%", 100 * target))))
  }

  # ---- Progress -------------------------------------------------------------------
  bars <- reactive(bar_data(areas()))
  bar_meta <- reactive({
    show <- identical(district(), ALL_DISTRICTS) && nrow(areas()) > 1
    list(show = show, title = paste0("Dose 1 by ", tolower(level_label(level()))),
      height = max(300, min(540, 52 + 26 * if (show) nrow(bars()) else 0)))
  })

  output$progress <- renderUI({
    req(nrow(rows()) > 0)
    progress_ui(totals(), label(), cohort(), meta, bar_meta(), dose2_started())
  })

  output$trend_chart <- renderEcharts4r({
    grain <- input$grain %||% "week"
    dose <- as.integer(input$trend_dose %||% 1)
    data <- trend_data(snapshot, codes(), cohort(), dose, grain)
    validate(need(nrow(data) > 0, "The dose 2 round for this cohort has not started yet."))
    axis_fmt <- switch(grain,
      month = "function(v){return ['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'][+v.slice(5)-1];}",
      week = "function(v){var d=new Date(v+'T00:00:00');return d.toLocaleDateString('en-GB',{day:'numeric',month:'short'});}",
      day = "function(v){var d=new Date(v+'T00:00:00');return d.getDate()%7===1?d.toLocaleDateString('en-GB',{day:'numeric',month:'short'}):'';}")
    colour <- if (dose == 1) P$primary else P$accent
    echart(list(
      animationDuration = 400,
      grid = list(left = 6, right = 8, top = 26, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"),
        formatter = htmlwidgets::JS("function(p){return '<b>'+p[0].axisValue+'</b><br/>Doses: <b>'+(p[0].value||0).toLocaleString('en-US')+'</b><br/>Reports: '+(p[0].data.reports||0).toLocaleString('en-US');}")),
      xAxis = list(type = "category", data = data$period, axisTick = list(show = FALSE),
        axisLine = list(lineStyle = list(color = P$muted)), axisLabel = c(axis_text, list(formatter = htmlwidgets::JS(axis_fmt)))),
      yAxis = list(type = "value", splitLine = list(lineStyle = list(color = P$grid)), axisLabel = c(axis_text, list(formatter = k_fmt))),
      series = list(list(name = "Doses", type = "bar", barCategoryGap = "26%",
        itemStyle = list(color = colour, borderRadius = c(4, 4, 0, 0)),
        data = lapply(seq_len(nrow(data)), function(i) list(value = data$vaccinated[i], reports = data$reports[i]))))))
  })

  output$bar_chart <- renderEcharts4r({
    req(isTRUE(bar_meta()$show))
    data <- bars()
    data <- data[rev(seq_len(nrow(data))), , drop = FALSE]
    target <- meta$target_coverage
    colours <- ifelse(data$is_other, P$muted, ifelse(!is.na(data$coverage) & data$coverage >= target, P$status[["On track"]], P$primary))
    echart(list(
      animationDuration = 400,
      grid = list(left = 6, right = 40, top = 22, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"), confine = TRUE,
        formatter = htmlwidgets::JS(paste0("function(p){var d=p[0].data;return '<b>'+d.nm+'</b><br/>Dose 1: <b>'+d.vax+'</b><br/>Coverage: '+d.cov+'<br/>Eligible: '+d.elig+'<br/>Schools reached: '+d.sch;}"))),
      xAxis = list(type = "value", splitLine = list(lineStyle = list(color = P$grid)), axisLabel = c(axis_text, list(formatter = k_fmt, hideOverlap = TRUE))),
      yAxis = list(type = "category", data = as.list(data$name), axisTick = list(show = FALSE),
        axisLabel = c(axis_text, list(width = 120, overflow = "truncate")), axisLine = list(lineStyle = list(color = P$muted))),
      series = list(list(type = "bar", barMaxWidth = 15,
        label = list(show = TRUE, position = "right", color = P$ink2, fontSize = 11,
          formatter = htmlwidgets::JS("function(p){return p.value>=1000?(p.value/1000).toFixed(1)+'k':p.value;}")),
        itemStyle = list(borderRadius = c(0, 4, 4, 0)),
        data = lapply(seq_len(nrow(data)), function(i) list(value = data$vaccinated[i], itemStyle = list(color = colours[i]),
          nm = data$name[i], vax = number_label(data$vaccinated[i]),
          cov = rate_with_parts(data$coverage[i], data$coverage_numerator[i], data$eligible[i]),
          elig = if (data$eligible[i] > 0) number_label(data$eligible[i]) else "N/A",
          sch = number_label(data$schools_reached[i])))))))
  })

  output$funnel <- renderUI(funnel_ui(funnel_data(rows())))

  output$reasons_chart <- renderEcharts4r({
    r <- reasons_by_area(rows(), level())
    validate(need(nrow(r) > 0, "No dose 1 sessions in this selection."))
    r <- utils::head(r, 12)
    r <- r[rev(seq_len(nrow(r))), ]
    keys <- names(REASON_LABELS)
    echart(list(
      grid = list(left = 6, right = 12, top = 34, bottom = 4, containLabel = TRUE),
      legend = list(top = 0, left = 0, itemWidth = 10, itemHeight = 10, textStyle = list(color = P$ink2, fontSize = 11)),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"),
        valueFormatter = htmlwidgets::JS("function(v){return (v*100).toFixed(1)+'%';}")),
      xAxis = list(type = "value", axisLabel = c(axis_text, list(formatter = pct_fmt)), splitLine = list(lineStyle = list(color = P$grid))),
      yAxis = list(type = "category", data = as.list(r$name), axisTick = list(show = FALSE),
        axisLabel = c(axis_text, list(width = 110, overflow = "truncate"))),
      series = lapply(keys, function(k) list(name = REASON_LABELS[[k]], type = "bar", stack = "r", barMaxWidth = 16,
        itemStyle = list(color = P$reasons[[k]]), data = round(r[[k]], 4)))))
  })

  # ---- Map & equity ------------------------------------------------------------------
  output$map_page <- renderUI({
    req(nrow(rows()) > 0)
    map_ui(label(), cohort(), meta)
  })

  map_values <- reactive({
    metric <- input$map_metric %||% "coverage"
    r <- rows()
    v <- switch(metric,
      coverage = ifelse(is.na(r$eligible) | r$eligible <= 0, NA, r$vacc_d1 / r$eligible),
      refusal_rate = ifelse(r$on_roll_d1 > 0, r$refused / r$on_roll_d1, NA),
      completion = {
        src <- if (dose2_started()) r else prev_rows()
        if (is.null(src)) rep(NA, nrow(r)) else {
          s <- src[match(r$code, src$code), ]
          ifelse(s$vacc_d1 > 0 & s$on_roll_d2 > 0, s$vacc_d2 / s$vacc_d1, NA)
        }
      },
      confidence = r$confidence,
      weeks_of_stock = { st <- stock(); w <- st$districts$weeks_of_stock[match(r$code, st$districts$code)]; pmin(w, 26) })
    list(metric = metric, codes = r$code, value = v, names = r$name, region = r$region)
  })

  output$hex_map <- renderEcharts4r({
    mv <- map_values()
    spec <- switch(mv$metric,
      coverage = list(min = 0.3, max = 1, colors = P$seq, fmt = "pct", label = "Dose 1 coverage"),
      refusal_rate = list(min = 0, max = 0.25, colors = P$warm, fmt = "pct", label = "Parental refusal"),
      completion = list(min = 0.6, max = 1, colors = P$seq, fmt = "pct", label = "Dose 2 completion"),
      confidence = list(min = 40, max = 100, colors = P$seq, fmt = "num", label = "Data confidence"),
      weeks_of_stock = list(min = 0, max = 12, colors = rev(P$warm), fmt = "wk", label = "Weeks of stock"))
    fmt_js <- switch(spec$fmt, pct = "(v*100).toFixed(1)+'%'", num = "Math.round(v)", wk = "v>=26?'26+ weeks':v.toFixed(1)+' weeks'")
    keep <- !is.na(mv$value)
    data <- lapply(which(keep), function(i) list(name = mv$codes[i], value = round(mv$value[i], 4), nm = mv$names[i], rg = mv$region[i]))
    # Frame the selected area; a single district is shown within its province.
    d <- snapshot$districts[snapshot$districts$code %in% scope_codes(snapshot, region(), province()), ]
    all <- snapshot$districts
    zoom <- min(diff(range(all$cx)) / max(4, diff(range(d$cx))), diff(range(all$cy)) / max(4, diff(range(d$cy)))) * 0.92
    show_provinces <- !identical(region(), ALL_REGIONS)
    line_series <- function(segs, colour, width) list(type = "lines", coordinateSystem = "geo", polyline = FALSE, silent = TRUE,
      z = 5, lineStyle = list(color = colour, width = width, opacity = 1), data = segs)
    series <- list(
      list(type = "map", geoIndex = 0, data = data),
      line_series(EDGES$coast, "#8A96A3", 1.1),
      line_series(EDGES$region, P$ink, 1.8))
    if (show_provinces) series[[length(series) + 1]] <- line_series(EDGES$province, "#5B6B78", 0.8)
    if (identical(region(), ALL_REGIONS)) series[[length(series) + 1]] <- list(type = "scatter", coordinateSystem = "geo",
      silent = TRUE, z = 6, symbolSize = 0,
      label = list(show = TRUE, formatter = "{b}", color = P$ink, fontSize = 11, fontWeight = 700,
        textBorderColor = "rgba(255,255,255,0.9)", textBorderWidth = 3),
      data = lapply(seq_len(nrow(REGION_LABELS)), function(i) list(name = REGION_LABELS$region[i],
        value = c(REGION_LABELS$cx[i], REGION_LABELS$cy[i]))))
    e <- echart(list(
      tooltip = list(trigger = "item", formatter = htmlwidgets::JS(paste0(
        "function(p){if(!p.data||p.seriesType!=='map')return '';var v=p.data.value;return '<b>'+p.data.nm+'</b><br/><span style=\"color:#5B6B78\">'+p.data.rg+'</span><br/>",
        spec$label, ": <b>'+(", fmt_js, ")+'</b>';}"))),
      visualMap = list(type = "continuous", seriesIndex = 0, min = spec$min, max = spec$max, calculable = FALSE, orient = "horizontal",
        left = "center", bottom = 0, itemWidth = 12, itemHeight = 220, inRange = list(color = spec$colors),
        text = list(if (spec$fmt == "pct") paste0(round(100 * spec$max), "%") else spec$max,
          if (spec$fmt == "pct") paste0(round(100 * spec$min), "%") else spec$min),
        textStyle = list(color = P$ink2, fontSize = 11)),
      geo = list(map = "aurelia", roam = TRUE, aspectScale = 1, selectedMode = FALSE,
        center = c(mean(range(d$cx)), mean(range(d$cy))), zoom = max(1, min(4, zoom)),
        top = 10, bottom = 50, scaleLimit = list(min = 0.8, max = 10),
        label = list(show = FALSE),
        itemStyle = list(areaColor = "#E9EDF0", borderColor = "#ffffff", borderWidth = 0.8),
        emphasis = list(label = list(show = FALSE), itemStyle = list(areaColor = "#F2C94C"))),
      series = series))
    e |> e_map_register("aurelia", HEX) |>
      e_on(list(), "function(p){if(p.name && /^[0-9]{6}$/.test(p.name)){Shiny.setInputValue('map_click', p.name, {priority:'event'});}}")
  })

  output$equity_chart <- renderEcharts4r({
    eq <- equity_urbanicity(rows())
    validate(need(nrow(eq) > 0, "No data."))
    echart(list(
      grid = list(left = 6, right = 16, top = 30, bottom = 4, containLabel = TRUE),
      legend = list(top = 0, left = 0, itemWidth = 10, itemHeight = 10, textStyle = list(color = P$ink2, fontSize = 11)),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"), valueFormatter = htmlwidgets::JS("function(v){return v==null?'N/A':(v*100).toFixed(1)+'%';}")),
      xAxis = list(type = "value", max = 1, axisLabel = c(axis_text, list(formatter = pct_fmt)), splitLine = list(lineStyle = list(color = P$grid))),
      yAxis = list(type = "category", data = as.list(rev(eq$group)), axisTick = list(show = FALSE), axisLabel = axis_text),
      series = list(
        list(name = "Dose 1 coverage", type = "bar", barMaxWidth = 14, itemStyle = list(color = P$primary, borderRadius = c(0, 4, 4, 0)),
          label = list(show = TRUE, position = "right", fontSize = 11, color = P$ink2, formatter = htmlwidgets::JS("function(p){return (p.value*100).toFixed(0)+'%';}")),
          data = round(rev(eq$coverage), 4),
          markLine = list(silent = TRUE, symbol = "none", lineStyle = list(color = "#E3A008"), label = list(show = FALSE),
            data = list(list(xAxis = meta$target_coverage)))),
        list(name = "Parental refusal", type = "bar", barMaxWidth = 14, itemStyle = list(color = "#D1495B", borderRadius = c(0, 4, 4, 0)),
          data = round(rev(eq$refusal_rate), 4)))))
  })

  output$school_type_chart <- renderEcharts4r({
    st <- equity_school_type(snapshot, codes(), cohort())
    validate(need(nrow(st) > 0, "No school data."))
    echart(list(
      grid = list(left = 6, right = 30, top = 10, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow"),
        formatter = htmlwidgets::JS("function(p){var d=p[0].data;return '<b>'+p[0].axisValue+' schools</b><br/>Coverage: <b>'+(d.value*100).toFixed(1)+'%</b><br/>'+d.v+' of '+d.e+' enrolled girls';}")),
      xAxis = list(type = "value", max = 1, axisLabel = c(axis_text, list(formatter = pct_fmt)), splitLine = list(lineStyle = list(color = P$grid))),
      yAxis = list(type = "category", data = as.list(st$group), axisTick = list(show = FALSE), axisLabel = axis_text),
      series = list(list(type = "bar", barMaxWidth = 18,
        label = list(show = TRUE, position = "right", fontSize = 11, color = P$ink2, formatter = htmlwidgets::JS("function(p){return (p.value*100).toFixed(0)+'%';}")),
        data = lapply(seq_len(nrow(st)), function(i) list(value = round(st$coverage[i], 4), v = number_label(st$vaccinated[i]), e = number_label(st$enrolled[i]),
          itemStyle = list(color = c("#8B6FD1", P$primary)[i %% 2 + 1], borderRadius = c(0, 4, 4, 0))))))))
  })

  output$heatmap <- renderEcharts4r({
    lv <- if (level() == "name" && !identical(district(), ALL_DISTRICTS)) "name" else level()
    hm <- coverage_heatmap(snapshot, rows(), lv, cohort())
    validate(need(length(hm$groups) > 0, "No districts with a recorded eligible population."))
    groups <- rev(hm$groups)
    data <- lapply(seq_len(nrow(hm$cells)), function(i) list(hm$cells$week[i] - 1, match(hm$cells$group[i], groups) - 1, round(hm$cells$coverage[i], 4)))
    echart(list(
      grid = list(left = 6, right = 10, top = 6, bottom = 46, containLabel = TRUE),
      tooltip = list(formatter = htmlwidgets::JS(paste0("function(p){var w=", jsonlite::toJSON(hm$weeks), ";var g=", jsonlite::toJSON(groups),
        ";return '<b>'+g[p.value[1]]+'</b><br/>Week of '+w[p.value[0]]+': <b>'+(p.value[2]*100).toFixed(1)+'%</b>';}"))),
      xAxis = list(type = "category", data = hm$weeks, axisTick = list(show = FALSE), axisLabel = c(axis_text, list(interval = 1)), splitArea = list(show = FALSE)),
      yAxis = list(type = "category", data = as.list(groups), axisTick = list(show = FALSE), axisLabel = c(axis_text, list(width = 120, overflow = "truncate"))),
      visualMap = list(min = 0, max = meta$target_coverage, calculable = FALSE, orient = "horizontal", left = "center", bottom = 0,
        itemWidth = 12, itemHeight = 200, inRange = list(color = P$seq), text = list(paste0(round(100 * meta$target_coverage), "%+"), "0%"),
        textStyle = list(color = P$ink2, fontSize = 11)),
      series = list(list(type = "heatmap", data = data, itemStyle = list(borderColor = "#fff", borderWidth = 2, borderRadius = 3),
        emphasis = list(itemStyle = list(borderColor = P$ink, borderWidth = 1))))))
  })

  # ---- Safety & supply ----------------------------------------------------------------
  output$safety <- renderUI({
    req(nrow(rows()) > 0)
    safety_ui(totals(), stock(), label(), cohort(), meta)
  })

  output$aefi_chart <- renderEcharts4r({
    a <- aefi_breakdown(snapshot, codes(), cohort())
    validate(need(nrow(a) > 0, "No adverse events reported in this selection."))
    a <- a[rev(seq_len(nrow(a))), ]
    echart(list(
      grid = list(left = 6, right = 30, top = 10, bottom = 4, containLabel = TRUE),
      tooltip = list(trigger = "axis", axisPointer = list(type = "shadow")),
      xAxis = list(type = "value", minInterval = 1, axisLabel = axis_text, splitLine = list(lineStyle = list(color = P$grid))),
      yAxis = list(type = "category", data = as.list(paste0(a$category, ifelse(a$severity == "Serious", " (serious)", ""))),
        axisTick = list(show = FALSE), axisLabel = c(axis_text, list(width = 170, overflow = "truncate"))),
      series = list(list(type = "bar", barMaxWidth = 16, label = list(show = TRUE, position = "right", color = P$ink2, fontSize = 11),
        data = lapply(seq_len(nrow(a)), function(i) list(value = a$n[i],
          itemStyle = list(color = if (a$severity[i] == "Serious") "#D1495B" else "#5FB3B5", borderRadius = c(0, 4, 4, 0))))))))
  })

  output$stock_chart <- renderEcharts4r({
    st <- stock()
    validate(need(!is.null(st), "No stock records."))
    m <- st$monthly
    labels <- format(as.Date(paste0(m$month, "-01")), "%b")
    echart(list(
      grid = list(left = 6, right = 8, top = 34, bottom = 4, containLabel = TRUE),
      legend = list(top = 0, left = 0, itemWidth = 10, itemHeight = 10, textStyle = list(color = P$ink2, fontSize = 11)),
      tooltip = list(trigger = "axis"),
      xAxis = list(type = "category", data = labels, axisTick = list(show = FALSE), axisLabel = axis_text),
      yAxis = list(type = "value", axisLabel = c(axis_text, list(formatter = k_fmt)), splitLine = list(lineStyle = list(color = P$grid))),
      series = list(
        list(name = "Received", type = "bar", barMaxWidth = 14, itemStyle = list(color = "#A8D8D6", borderRadius = c(3, 3, 0, 0)), data = m$received),
        list(name = "Administered", type = "bar", barMaxWidth = 14, itemStyle = list(color = P$primary, borderRadius = c(3, 3, 0, 0)), data = m$administered),
        list(name = "In stock at month end", type = "line", smooth = FALSE, symbolSize = 5, lineStyle = list(color = P$accent, width = 2.4),
          itemStyle = list(color = P$accent), data = m$closing))))
  })

  output$stock_table <- renderReactable({
    st <- stock()
    req(!is.null(st))
    d <- merge(st$districts, snapshot$districts[, c("code", "name", "region")], by = "code")
    d <- d[order(d$weeks_of_stock), c("name", "region", "closing", "weekly_use", "weeks_of_stock")]
    reactable(utils::head(d, 25), compact = TRUE, borderless = TRUE, pagination = FALSE,
      columns = list(
        name = colDef(name = "District", minWidth = 150, cell = function(v) tags$span(class = "geo-name", v)),
        region = colDef(name = "Region", minWidth = 150),
        closing = colDef(name = paste0("In stock (", format(as.Date(paste0(st$month, "-01")), "%b"), ")"), align = "right", format = colFormat(separators = TRUE)),
        weekly_use = colDef(name = "Doses per week", align = "right", cell = function(v) number_label(round(v))),
        weeks_of_stock = colDef(name = "Weeks of stock", align = "right", cell = function(v) {
          if (!is.finite(v)) return(tags$span(class = "geo-na", "No recent use"))
          tags$span(class = "status-chip", style = if (v < 2) "background:#FCE8EB;color:#D1495B" else if (v < 4) "background:#FDF3DC;color:#B07A00" else "background:#E3F5EE;color:#1A9E77",
            formatC(v, format = "f", digits = 1))
        })))
  })

  # ---- Areas ---------------------------------------------------------------------------
  output$areas <- renderUI({
    req(nrow(rows()) > 0)
    areas_ui(label(), level(), cohort(), meta)
  })

  output$geo_table <- renderReactable({
    data <- areas()
    t <- totals()
    clickable <- !identical(level(), "name") || identical(district(), ALL_DISTRICTS)
    rate_cell <- function(value) {
      if (is.na(value)) return(tags$span(class = "geo-na", "N/A"))
      if (value > 1) return(tags$span(class = "rate-over", title = "Above the recorded target: kept as reported, see Data quality", percent_label(value, 1)))
      percent_label(value, 1)
    }
    count_or_na <- function(v) if (is.na(v) || v <= 0) tags$span(class = "geo-na", "N/A") else number_label(v)
    cols <- c("name", "district_reporting", "district_total", "eligible", "vaccinated", "coverage", "projected", "status",
      "schools_reached", "target_schools", "compliance", "refusal_rate", "confidence")
    reactable(data[, cols],
      pagination = FALSE, highlight = TRUE, compact = TRUE, borderless = TRUE, searchable = nrow(data) > 12,
      onClick = if (clickable) htmlwidgets::JS("function(r){Shiny.setInputValue('area_click', r.original.name, {priority:'event'})}"),
      rowStyle = if (clickable) list(cursor = "pointer"),
      theme = reactableTheme(headerStyle = list(borderBottom = "1px solid #E3E8EC"), rowHighlightStyle = list(background = "#F2F8F8")),
      defaultColDef = colDef(footerStyle = list(fontWeight = 700, color = P$ink2, borderTop = "1px solid #E3E8EC")),
      columns = list(
        name = colDef(name = level_label(level()), minWidth = 170, footer = "All areas in scope",
          cell = function(v) tags$div(class = "geo-name", v, if (clickable) tags$span(class = "geo-drill", "Focus ›"))),
        district_total = colDef(show = FALSE),
        district_reporting = colDef(name = "Districts reporting", align = "right", minWidth = 100,
          footer = paste0(t$district_reporting, " / ", t$district_total),
          cell = function(v, i) paste0(v, " / ", data$district_total[i])),
        eligible = colDef(name = "Eligible", align = "right", cell = count_or_na, footer = number_label(t$coverage_denominator)),
        vaccinated = colDef(name = "Vaccinated", minWidth = 150, footer = number_label(t$vaccinated),
          cell = function(v) tags$div(class = "num-bar", tags$span(class = "n", number_label(v)), bar_track(v / max(data$vaccinated, 1), P$primary))),
        coverage = colDef(name = "Coverage", align = "right", cell = rate_cell, footer = rate_label(t$coverage)),
        projected = colDef(name = "Projected", align = "right", cell = function(v) rate_label(v, 0), footer = rate_label(t$projected, 0)),
        status = colDef(name = "Status", minWidth = 100, cell = function(v) status_chip(v)),
        schools_reached = colDef(name = "Schools reached", align = "right", format = colFormat(separators = TRUE), footer = number_label(t$schools_reached)),
        target_schools = colDef(name = "Target schools", align = "right", cell = count_or_na, footer = number_label(t$compliance_denominator)),
        compliance = colDef(name = "School coverage", align = "right", cell = rate_cell, footer = rate_label(t$compliance)),
        refusal_rate = colDef(name = "Refusal", align = "right", cell = function(v) rate_label(v), footer = rate_label(t$refusal_rate)),
        confidence = colDef(name = "Confidence", minWidth = 120, cell = function(v) band_chip(v))
      ))
  })

  output$download_areas <- downloadHandler(
    filename = function() paste0("vaccination-progress-", gsub("[^A-Za-z0-9]+", "-", tolower(label())), "-", cohort(), ".csv"),
    content = function(file) {
      d <- areas()
      out <- data.frame(area = d$name, level = level_label(level()), cohort = cohort(),
        districts = d$district_total, districts_reporting = d$district_reporting,
        eligible = d$eligible, vaccinated_dose1 = d$vaccinated, coverage_dose1 = round(d$coverage, 4),
        projected = round(d$projected, 4), status = d$status, still_to_vaccinate = d$target_gap,
        schools_reached = d$schools_reached, target_schools = d$target_schools, school_coverage = round(d$compliance, 4),
        refusal_rate = round(d$refusal_rate, 4), data_confidence = round(d$confidence, 1),
        data_as_of = format(meta$as_of), note = "Synthetic demo data")
      utils::write.csv(out, file, row.names = FALSE, na = "")
    })

  # ---- Data quality ------------------------------------------------------------------------
  output$quality <- renderUI({
    req(nrow(rows()) > 0)
    quality_ui(check_results(snapshot, rows()), totals(), label(), cohort(), meta)
  })

  output$confidence_table <- renderReactable({
    a <- areas()
    a <- a[order(a$confidence), c("name", "confidence", "timeliness", "flagged", "district_total")]
    reactable(a, compact = TRUE, borderless = TRUE, pagination = nrow(a) > 15, defaultPageSize = 15,
      columns = list(
        name = colDef(name = level_label(level()), minWidth = 170, cell = function(v) tags$span(class = "geo-name", v)),
        confidence = colDef(name = "Data confidence", minWidth = 140, cell = function(v) band_chip(v)),
        timeliness = colDef(name = "Reports on time", align = "right", cell = function(v) rate_label(v, 0)),
        flagged = colDef(name = "Districts flagged", align = "right", cell = function(v, i) paste0(v, " / ", a$district_total[i])),
        district_total = colDef(show = FALSE)))
  })

  # ---- Methods ---------------------------------------------------------------------------
  output$dictionary <- renderReactable({
    reactable(METRICS_DICTIONARY, compact = TRUE, borderless = TRUE, pagination = FALSE, searchable = TRUE,
      columns = list(
        metric = colDef(name = "Metric", minWidth = 140, cell = function(v) tags$span(class = "geo-name", v)),
        definition = colDef(name = "Definition", minWidth = 260),
        scope = colDef(name = "Scope", minWidth = 220, style = list(color = P$ink2))))
  })
}

shinyApp(ui, server)
