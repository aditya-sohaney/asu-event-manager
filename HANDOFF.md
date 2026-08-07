# ASU Event Manager — Handoff and Acceptance Guide

## Handoff status

Version 1.1.0 is ready for owner acceptance testing. The repository contains the application, a reproducible `renv.lock`, deployment controls, and automated regression tests. Credentials and live student records are intentionally excluded from Git.

The handoff owner still controls three external production decisions: the Google Cloud service account, the target Google Sheet, and access restrictions for the deployed app. Do not load real student data until access is limited to authorized staff.

## Required credentials

- Google Sheet ID
- Google service-account JSON key
- shinyapps.io publishing account/token

Store credentials in deployment environment variables, never in the repository:

```text
GOOGLE_SHEET_ID=...
GOOGLE_SERVICE_ACCOUNT_JSON={...complete JSON...}
```

For local use, `GOOGLE_APPLICATION_CREDENTIALS=/absolute/key/path.json` may be used instead of inline JSON.

## Deployment

```bash
git clone https://github.com/aditya-sohaney/asu-event-manager.git
cd asu-event-manager
Rscript -e 'install.packages("renv"); renv::restore()'
Rscript --vanilla tests/testthat.R
Rscript -e 'rsconnect::setAccountInfo(name="...", token="...", secret="...")'
Rscript -e 'source("deploy.R")'
```

After deployment, configure the two Google environment variables in shinyapps.io, restrict application access, and restart the instance.

## Acceptance checklist

- [ ] App URL requires authorized access.
- [ ] Events page loads and the intended event is marked Active.
- [ ] Add one test student with a non-production ID.
- [ ] Import the downloaded CSV template and confirm duplicates are skipped.
- [ ] Print one QR badge at Actual Size / 100%.
- [ ] A 2D HID scanner reads that QR and submits with Enter.
- [ ] A second scan displays Duplicate and does not increase Checked In.
- [ ] An unknown scan displays Not Found and appears in the log.
- [ ] Manual check-in works by name.
- [ ] Team and report totals refresh without reloading the app.
- [ ] Missing Students CSV, Scan Log CSV, attendance workbook, and Full Data Backup download.
- [ ] Avery stock aligns after a plain-paper overlay test.
- [ ] Service-account access is limited to the dedicated Sheet.
- [ ] A designated owner is responsible for credential rotation and backups.

## Scanner station setup

Use a scanner that supports QR Code symbols and HID keyboard mode. Configure an Enter suffix. One browser station can use whichever scanner input currently has focus. For two simultaneous volunteers, use separate computers/tablets (or separately focused kiosk stations), each pointed at the same app; the shared write lock prevents double check-in races within an app instance and the duplicate rule protects attendance totals.

## Event-day workflow

1. Open the intended event from Events and confirm it is Active.
2. Import/register students and verify totals.
3. Save the badge template and print badges.
4. Download a Full Data Backup.
5. Open Check-in at each station and run a known/duplicate/unknown test.
6. During the event, monitor Reports and Teams.
7. Export attendance, missing students, and scan logs after check-in closes.
8. Download another Full Data Backup.

## Recovery

The authoritative data store is Google Sheets. Use Google Sheets version history for point-in-time recovery, or use the Reports → Full Data Backup workbook for an offline record. Never restore by overwriting live tabs during an event without first making another backup.

## Known operational boundary

HID scanners behave like keyboards; a browser cannot identify which physical keyboard sent a keystroke. The two on-screen inputs are station labels, not hardware routing. Separate focused stations are the reliable two-scanner configuration.
