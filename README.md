# ASU SoMSS Event Manager

Production-oriented R Shiny software for creating events, registering students, printing QR badges, checking attendees in, managing teams, and exporting attendance data. Google Sheets is the persistent data store so records survive app restarts and shinyapps.io redeployments.

## Current capabilities

- Event create/edit/delete with one persistently active event
- Manual student entry and validated CSV import
- Unique QR tokens in the form `ASUEVENT-{event_id}-{student_id}-{random6}`
- Check-in by the student’s stored ASU ID value, generated QR badge, or manual search
- Explicit success, duplicate, not-found, and error scan outcomes
- Team status, stranded-student regrouping, and ghost-team cleanup
- Badge designer with protected image upload and private in-browser print preview
- Avery 5395 eight-up and optional credit-card ten-up print layouts
- Attendance, missing-student, scan-log, and full-data backup exports
- Shared refresh state across modules and serialized writes for concurrent sessions

## Scanner compatibility

The app works with a handheld **2D scanner configured as a USB/Bluetooth HID keyboard wedge**. It must be able to decode QR Code symbols and send an Enter/Return suffix after each scan. No custom driver or scanner SDK is required.

Important operational details:

- A 1D-only scanner cannot read the app’s generated QR badges.
- Click the scanner input once before scanning. The app clears and refocuses it after each scan.
- Two HID scanners connected to one computer are indistinguishable keyboards and type into whichever field currently has OS focus. For genuinely simultaneous two-volunteer check-in, use two browser stations/devices, both connected to the same deployed app and Google Sheet.
- Before event day, test the exact scanner with one printed badge at the intended print scale and verify that it sends Enter automatically.

## Local setup

Prerequisites: R 4.3 or newer, a Google Sheet, and a Google Cloud service account with Google Sheets API access.

```bash
git clone https://github.com/aditya-sohaney/asu-event-manager.git
cd asu-event-manager
Rscript -e 'install.packages("renv"); renv::restore()'
```

Share the target Google Sheet with the service-account email as Editor. Then create a project-local `.Renviron` file:

```text
GOOGLE_SHEET_ID=your-google-sheet-id
GOOGLE_APPLICATION_CREDENTIALS=/absolute/path/to/service-account.json
```

Protect both credential files:

```bash
chmod 600 .Renviron /absolute/path/to/service-account.json
```

Run the app:

```bash
Rscript -e 'shiny::runApp(host="127.0.0.1", port=7878, launch.browser=TRUE)'
```

On first launch the app creates or verifies four tabs: `events`, `students`, `id_badge_templates`, and `checkin_log`. Existing installations are migrated idempotently to correct legacy scan-result labels and persist an active event.

## CSV import

The required columns are `first_name` and `last_name`. Optional columns are `asu_id`, `email`, and `team`. Download the canonical template from the Students tab. Imports reject wrong file types, oversized files, missing names, invalid records, and duplicate ASU IDs within the event.

## Printing badges

The default stock is Avery 5395: 3-3/8 × 2-1/3 inches, eight badges per US Letter sheet. The designer also offers a 3.375 × 2.125-inch, ten-up credit-card layout for compatible stock. Print at **100% / Actual Size** with browser headers and footers disabled; do not use “Fit to page.” Always test one sheet on plain paper before loading badge stock.

The print preview is sent to the active browser as a temporary Blob URL. It is not written into `www/` and is not exposed as a public app URL.

## Tests

Run the regression suite from the project root:

```bash
Rscript --vanilla tests/testthat.R
```

The suite covers scanner outcomes, QR contracts, badge payload privacy and pagination, timeline accuracy, active-event persistence, form and upload validation, and all Shiny module initialization paths.

For an isolated demo Sheet only, `ALLOW_SEED_DATA=TRUE Rscript data/seed_data.R` creates two events, 30 students across three team labels, and 15 successful check-ins. The explicit flag prevents accidental seeding of the production Sheet.

## shinyapps.io deployment

1. Restore dependencies with `renv::restore()`.
2. Configure the publisher once with `rsconnect::setAccountInfo(...)`.
3. In the deployed app settings, define:
   - `GOOGLE_SHEET_ID`
   - `GOOGLE_SERVICE_ACCOUNT_JSON` containing the full service-account JSON
4. Restrict the app to authorized staff before using real student data.
5. Deploy from the project root with `source("deploy.R")`.

The `.rscignore` manifest excludes local secrets, tests, the old SQLite file, backups, locks, and generated badge files from the bundle.

## Security and operations

- Never commit `.Renviron` or service-account JSON.
- Keep the deployed app private or behind institutional authentication/access controls.
- Grant the service account access only to the dedicated event-data Sheet.
- Use Reports → Full Data Backup before bulk changes and after each event.
- Scan logs contain raw identifiers and are sensitive student records; limit Sheet and app access accordingly.

See [HANDOFF.md](HANDOFF.md) for the deployment acceptance checklist and [SECURITY.md](SECURITY.md) for disclosure and data-handling guidance.

## Architecture

```text
app.R                     app shell and shared reactive state
global.R                  dependencies, auth, schema initialization
R/db.R                    all Google Sheets reads/writes and data rules
R/qr_utils.R              QR token and PNG generation
R/badge_render.R          safe badge HTML and print pagination
R/mod_*.R                 isolated Shiny feature modules
www/styles.css            ASU brand and responsive styling
tests/testthat/            regression and module smoke tests
deploy.R / .rscignore     controlled shinyapps.io deployment
```

Version 1.1.0.
