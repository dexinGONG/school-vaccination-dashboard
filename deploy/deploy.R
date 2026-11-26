# Publish the app/ directory to shinyapps.io.
#
# Uses an account already registered on this machine with
# rsconnect::setAccountInfo(); no credential is read from or written to the
# repository. Override the account or app name with environment variables:
#   SHINYAPPS_ACCOUNT, SHINYAPPS_APP_NAME
#
# Usage: Rscript deploy/deploy.R

account <- Sys.getenv("SHINYAPPS_ACCOUNT", "gm0t2u-dexin")
app_name <- Sys.getenv("SHINYAPPS_APP_NAME", "school-vaccination-monitor")

files <- c("app.R", "R/metrics.R", "R/views.R", "data/snapshot.json")
stopifnot(all(file.exists(file.path("app", files))))

rsconnect::deployApp(
  appDir = "app",
  appFiles = files,
  appName = app_name,
  appTitle = "School Vaccination Monitor (demo)",
  account = account,
  server = "shinyapps.io",
  forceUpdate = TRUE,
  launch.browser = FALSE
)
