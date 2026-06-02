# ASU SoMSS Event Manager

A Shiny-based event management system built for the Arizona State University School of Mathematical & Statistical Sciences. Manage events, register students, check in attendees with USB barcode scanners, design printable ID badges, and view real-time analytics — all backed by Google Sheets.

The app runs locally or on shinyapps.io and is designed for single-user operation (e.g., a professor or department coordinator). It supports dual USB HID barcode scanners for simultaneous check-in at registration tables, generates unique QR codes per student, and prints Avery 5395 badge sheets.

## Local Setup

1. **Clone the repository**
   ```bash
   git clone <repo-url>
   cd asu-event-manager
   ```

2. **Install R** (>= 4.3.0) and ensure `Rscript` is on your PATH.

3. **Install dependencies**
   ```r
   # If using renv:
   renv::restore()

   # Or install manually:
   install.packages(c(
     "shiny", "bslib", "shinyjs", "googlesheets4", "DT", "dplyr",
     "readr", "openxlsx", "ggplot2", "htmltools", "jsonlite",
     "lubridate", "qrcode", "base64enc", "later"
   ))
   ```

4. **Set up `.Renviron`** in the project root:
   ```
   GOOGLE_SHEET_ID=<your-google-sheet-id>
   GOOGLE_APPLICATION_CREDENTIALS=<path-to-service-account-json>
   ```

5. **Run the app**
   ```r
   shiny::runApp()
   ```

## Google Sheets Setup

1. Create a new Google Sheet (or use an existing one).
2. Create a Google Cloud service account with the Google Sheets API enabled.
3. Download the service account JSON key file.
4. Share the Google Sheet with the service account email (Editor access).
5. Set `GOOGLE_SHEET_ID` and `GOOGLE_APPLICATION_CREDENTIALS` in `.Renviron`.
6. On first launch, the app automatically creates four tabs: `events`, `students`, `id_badge_templates`, `checkin_log`.

## Scanner Setup

1. Plug in one or two USB HID barcode scanners (keyboard-wedge type, e.g., EY-H2).
2. Open the app and navigate to the **Check-in** tab.
3. Click the Scanner 1 or Scanner 2 input field.
4. Start scanning — barcodes are auto-submitted on Enter.
5. For manual check-in, use the **Manual Check-in** button.

## Seed Data

To populate the app with sample data for testing:

```r
source("data/seed_data.R")
```

This creates two events with 28 total students and 12 pre-checked-in records.

## Deployment to shinyapps.io

1. Install `rsconnect`: `install.packages("rsconnect")`
2. Configure your shinyapps.io account: `rsconnect::setAccountInfo(...)`
3. Set environment variables in the shinyapps.io dashboard (`GOOGLE_SHEET_ID`, `GOOGLE_SERVICE_ACCOUNT_JSON`).
4. Run: `source("deploy.R")`

**Note:** For shinyapps.io, embed the service account JSON content in `GOOGLE_SERVICE_ACCOUNT_JSON` env var instead of a file path, since file system access is restricted.

## Project Structure

```
asu-event-manager/
├── app.R                  # UI + server definition
├── global.R               # Package loading, file sourcing, DB init
├── R/
│   ├── ui_theme.R         # ASU brand colors and bslib theme
│   ├── db.R               # All Google Sheets CRUD operations
│   ├── qr_utils.R         # QR code generation
│   ├── badge_render.R     # Badge HTML rendering for preview & print
│   ├── mod_events.R       # Event CRUD module
│   ├── mod_students.R     # Student registration module
│   ├── mod_scanner.R      # Barcode scanner check-in module
│   ├── mod_id_designer.R  # Badge designer module
│   └── mod_reports.R      # Analytics & reports module
├── www/
│   ├── styles.css         # Custom CSS
│   └── asu_logo.png       # ASU logo
├── data/
│   └── seed_data.R        # Sample data generator
├── deploy.R               # One-command shinyapps.io deployment
├── DESCRIPTION            # Package metadata for deployment
└── .gitignore
```

## Version

1.0.0 — Google Sheets backend, full module implementation.
