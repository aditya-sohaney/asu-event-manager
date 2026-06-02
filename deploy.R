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

rsconnect::deployApp(
  appDir       = here::here(),
  appName      = "asu-somss-event-manager",
  appTitle     = "ASU SoMSS Event Manager",
  forceUpdate  = TRUE,
  launch.browser = FALSE
)
