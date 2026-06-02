# ASU SoMSS Event Manager — Deployment Guide

## What this app does
Manages student events for the ASU math department. Professors can
create events, register students, design and print ID badges, check
students in using USB barcode scanners, and view attendance reports.
All data is stored in a dedicated Google Sheet that persists across
sessions and redeployments.

## Credentials you will receive
Along with this project folder you will receive:
- The Google Sheet ID (a long alphanumeric string)
- The service account JSON file contents (a block of JSON text)
Keep these secure. Do not share them or commit them to git.

## Deploying to shinyapps.io

### Step 1 — Log into your shinyapps.io account
Go to https://www.shinyapps.io and log in.

### Step 2 — Create a new app
Click New App, give it the name: asu-somss-event-manager

### Step 3 — Upload the project
Upload the entire project folder (or zip file) you received.

### Step 4 — Set environment variables (CRITICAL — do before launch)
In the app dashboard go to: Settings → Environment Variables
Add exactly these two variables:

  Name: GOOGLE_SHEET_ID
  Value: (the Sheet ID you received)

  Name: GOOGLE_SERVICE_ACCOUNT_JSON
  Value: (paste the entire JSON file contents as-is,
          including the curly braces)

### Step 5 — Launch the app
Click Launch. The app will start and automatically create 4 tabs
in the Google Sheet on first run.

### Step 6 — Verify it works
- Go to the Events tab and create a test event
- Check the Google Sheet — a row should appear in the events tab
- If you see an authentication error, double-check the
  GOOGLE_SERVICE_ACCOUNT_JSON value was pasted completely

## Scanner setup
1. Plug USB scanners into the computer running the browser
2. Open the Check-in tab in the app
3. Click inside the Scanner 1 or Scanner 2 input field
4. Scan a badge — the result appears instantly
5. No drivers or software installation needed

## First time workflow
1. Events tab → create your event
2. Students tab → import students via CSV or add manually
3. Badge Designer tab → design your ID badge layout, save template
4. Badge Designer → Print All Badges → print on Avery 5395 stock
5. Check-in tab on event day → use scanners to check students in
6. Reports tab → view live attendance stats and export data

## CSV import format
When importing students, use this exact column order:
first_name, last_name, asu_id, email, team

Download the template from the Students tab for a pre-formatted file.

## Support contact
Built by: Aditya Sohaney
Google account managing data: eventmanagerasu@gmail.com
