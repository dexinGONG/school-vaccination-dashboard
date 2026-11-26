# Capture README screenshots and the sample one-page PDF from a running app.
#
# Start the app first:   Rscript -e 'shiny::runApp("app", port = 4422)'
# Then run:              Rscript docs/capture_screenshots.R
# Requires the webshot2 package and a local Chrome.

base <- Sys.getenv("APP_URL", "http://127.0.0.1:4422")
out <- file.path("docs", "screenshots")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

shots <- list(
  summary = list(query = "?tab=summary", height = 1900),
  progress = list(query = "?tab=progress", height = 1500),
  map = list(query = "?tab=map", height = 1400),
  safety = list(query = "?tab=safety", height = 1250),
  quality = list(query = "?tab=quality", height = 1500),
  region = list(query = "?tab=summary&region=Southern%20Valley", height = 1900)
)

for (name in names(shots)) {
  s <- shots[[name]]
  webshot2::webshot(paste0(base, "/", s$query), file.path(out, paste0(name, ".png")),
    vwidth = 1440, vheight = s$height, delay = 7, zoom = 1)
}

# One-page summary PDF, rendered with the app's print stylesheet.
session <- chromote::ChromoteSession$new(width = 1440, height = 1000)
session$Page$navigate(paste0(base, "/?tab=summary"))
Sys.sleep(8)
pdf <- session$Page$printToPDF(landscape = TRUE, printBackground = TRUE, paperWidth = 11.69, paperHeight = 8.27,
  marginTop = 0.35, marginBottom = 0.35, marginLeft = 0.35, marginRight = 0.35, preferCSSPageSize = TRUE)
writeBin(jsonlite::base64_dec(pdf$data), file.path("docs", "sample-summary.pdf"))
session$close()
message("Screenshots written to ", out)
