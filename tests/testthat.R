library(testthat)

# Load packages required by the app (subset needed for tests)
library(jsonlite)
library(htmltools)
library(base64enc)
library(qrcode)
library(bslib)

# Source the files under test (skip global.R which requires Google auth)
source(file.path("..", "..", "R", "ui_theme.R"))
source(file.path("..", "..", "R", "qr_utils.R"))
source(file.path("..", "..", "R", "badge_render.R"))
source(file.path("..", "..", "R", "db.R"))

test_dir(".", reporter = "summary")
