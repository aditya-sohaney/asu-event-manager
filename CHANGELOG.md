# Changelog

## 1.1.0 — 2026-08-07

- Corrected scan audit outcomes and excluded duplicates/misses from attendance timelines.
- Fixed printed badge QR payloads to use the stored unique check-in token.
- Added persistent active-event state and cross-module refresh signaling.
- Added process-level write serialization and duplicate ASU ID protection.
- Added validated CSV and logo uploads plus safer escaped table rendering.
- Removed public badge HTML generation; previews now use session-scoped Blob URLs.
- Added accurate Avery 5395 eight-up and optional credit-card ten-up layouts.
- Added scanner activity reporting, missing-student/scan-log exports, and full backups.
- Linked and polished responsive styling; replaced the unusable zero-byte logo asset.
- Added automated scanner, badge, validation, persistence, and module smoke tests.
- Hardened credential handling and deployment exclusions; expanded handoff documentation.

## 1.0.0 — 2026-05

- Initial Google Sheets-backed event manager implementation.
