# =============================================================================
# File: deploy.R
# Purpose: One-command deployment to shinyapps.io
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================
#
# PREREQUISITES:
#   1. Install rsconnect:  install.packages("rsconnect")
#   2. Configure credentials (run once):
#      rsconnect::setAccountInfo(
#        name   = "your-account-name",
#        token  = "YOUR_TOKEN",
#        secret = "YOUR_SECRET"
#      )
#
# USAGE:
#   source("deploy.R")
#
# =============================================================================

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  stop("Package 'rsconnect' is required. Install it with: install.packages('rsconnect')")
}
if (!requireNamespace("here", quietly = TRUE)) {
  stop("Package 'here' is required. Install it with: install.packages('here')")
}

app_dir <- here::here()
required_files <- c("app.R", "global.R", "DESCRIPTION", "renv.lock")
missing_files <- required_files[!file.exists(file.path(app_dir, required_files))]
if (length(missing_files) > 0L) {
  stop("Deployment preflight failed; missing: ", paste(missing_files, collapse = ", "))
}

# Use a positive allow-list so credentials, local databases, generated badges,
# tests, and unrelated workstation files can never enter the upload bundle.
deployment_files <- c(
  "app.R", "global.R", "DESCRIPTION", "renv.lock",
  file.path("R", list.files(
    file.path(app_dir, "R"), pattern = "[.]R$", full.names = FALSE
  )),
  "www/styles.css"
)
missing_bundle_files <- deployment_files[
  !file.exists(file.path(app_dir, deployment_files))
]
if (length(missing_bundle_files) > 0L) {
  stop(
    "Deployment preflight failed; allow-listed files are missing: ",
    paste(missing_bundle_files, collapse = ", ")
  )
}

if (!nzchar(Sys.getenv("GOOGLE_SHEET_ID"))) {
  warning(
    "GOOGLE_SHEET_ID is not set in this local process. Confirm it is configured ",
    "in the shinyapps.io application settings before launch."
  )
}

rsconnect::deployApp(
  appDir       = app_dir,
  appFiles     = deployment_files,
  appName      = "asu-somss-event-manager",
  appTitle     = "ASU SoMSS Event Manager",
  forceUpdate  = TRUE,
  launch.browser = FALSE
)
