# Security and Student Data

## Supported deployment posture

This application handles names, university identifiers, email addresses, team assignments, and attendance records. Deploy it only with access restricted to authorized staff. The Git repository contains no production credentials or student data.

## Secrets

- Do not commit `.Renviron` or service-account JSON keys.
- Prefer `GOOGLE_SERVICE_ACCOUNT_JSON` in the deployment environment and a file with mode `600` locally.
- Restrict the service account to the dedicated Google Sheet.
- Rotate a key immediately if it is exposed and remove the compromised key in Google Cloud IAM.

## Data handling

- Badge print previews use temporary browser Blob URLs and are never written to the public `www/` directory.
- Raw scan values are retained in `checkin_log` for audit purposes; treat exports as sensitive.
- The app validates CSV/image uploads and HTML-escapes user data rendered in tables or badges.
- Full backup workbooks should be stored only in approved institutional locations.

## Reporting a vulnerability

Open a private security advisory in the GitHub repository or contact the repository owner directly. Do not include credentials, live student records, or service-account key material in an issue.
