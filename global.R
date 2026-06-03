# =============================================================================
# File: global.R
# Purpose: Load packages, source files, initialize Google Sheets tabs.
#          Shiny sources this file before app.R.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

# -- Load packages -------------------------------------------------------------
library(shiny)
library(bslib)
library(shinyjs)
library(googlesheets4)
library(DT)
library(dplyr)
library(readr)
library(openxlsx)
library(ggplot2)
library(htmltools)
library(jsonlite)
library(lubridate)

# -- Google Sheets auth -------------------------------------------------------
if (nchar(Sys.getenv("GOOGLE_SHEET_ID")) == 0L && file.exists(".Renviron")) {
  readRenviron(".Renviron")
}
SHEET_ID <<- Sys.getenv("GOOGLE_SHEET_ID")
if (nchar(SHEET_ID) == 0L) {
  stop("GOOGLE_SHEET_ID is not set. ",
       "Please set it in .Renviron or as an environment variable.")
}

json_path <- Sys.getenv("GOOGLE_APPLICATION_CREDENTIALS")
json_content <- Sys.getenv("GOOGLE_SERVICE_ACCOUNT_JSON")

tryCatch({
  if (nchar(json_path) > 0 && file.exists(json_path)) {
    googlesheets4::gs4_auth(path = json_path)
  } else if (nchar(json_content) > 0) {
    tmp <- tempfile(fileext = ".json")
    writeLines(json_content, tmp)
    on.exit(unlink(tmp), add = TRUE)
    googlesheets4::gs4_auth(path = tmp)
  } else {
    stop("No Google credentials found. Set either ",
         "GOOGLE_APPLICATION_CREDENTIALS (path to JSON key file) or ",
         "GOOGLE_SERVICE_ACCOUNT_JSON (JSON content) in .Renviron ",
         "or as environment variables.")
  }
}, error = function(e) {
  stop("Google Sheets authentication failed: ", conditionMessage(e),
       "\nCheck your credentials configuration.")
})

# -- Source helper files -------------------------------------------------------
source(file.path("R", "ui_theme.R"))
source(file.path("R", "db.R"))
source(file.path("R", "qr_utils.R"))
source(file.path("R", "badge_render.R"))

# -- Source modules ------------------------------------------------------------
source(file.path("R", "mod_events.R"))
source(file.path("R", "mod_students.R"))
source(file.path("R", "mod_scanner.R"))
source(file.path("R", "mod_id_designer.R"))
source(file.path("R", "mod_teams.R"))
source(file.path("R", "mod_reports.R"))

# -- Initialize sheet tabs -----------------------------------------------------
init_db()
