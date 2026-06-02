# =============================================================================
# File: data/seed_data.R
# Purpose: Populate the Google Sheet with sample events, students, and
#          check-in data for testing and demos.
# Usage:  source("data/seed_data.R")
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

cat("Loading app environment...\n")
source("global.R")

cat("Seeding data to Google Sheets...\n")

# =============================================================================
# Event 1: DataFest 2026
# =============================================================================
cat("Creating event: DataFest 2026\n")
df_id <- create_event(
  name        = "DataFest 2026",
  description = "ASA DataFest 2026 — 48-hour data analysis competition hosted by ASU SoMSS.",
  date        = "2026-05-24",
  location    = "WXLR A206, Tempe Campus"
)

datafest_students <- data.frame(
  first_name = c("Aiden", "Bella", "Carlos", "Diana", "Ethan",
                  "Fiona", "Gabriel", "Hannah", "Isaac", "Julia",
                  "Kevin", "Lily", "Marcus", "Nadia", "Oliver",
                  "Priya", "Quinn", "Rosa", "Samuel", "Tanya"),
  last_name = c("Chen", "Rivera", "Lopez", "Nguyen", "Johnson",
                 "O'Brien", "Martinez", "Kim", "Patel", "Williams",
                 "Zhang", "Anderson", "Brown", "Kaur", "Davis",
                 "Sharma", "Taylor", "Garcia", "Wilson", "Moore"),
  asu_id = sprintf("12%06d", seq(100001, 100020)),
  email = paste0(
    tolower(c("achen", "brivera", "clopez", "dnguyen", "ejohnson",
              "fobrien", "gmartinez", "hkim", "ipatel", "jwilliams",
              "kzhang", "landerson", "mbrown", "nkaur", "odavis",
              "psharma", "qtaylor", "rgarcia", "swilson", "tmoore")),
    "@asu.edu"
  ),
  team = rep(c("Team 1", "Team 2", "Team 3", "Team 4"), each = 5),
  stringsAsFactors = FALSE
)

cat("Adding 20 students to DataFest 2026...\n")
student_ids <- integer(20)
for (i in seq_len(nrow(datafest_students))) {
  s <- datafest_students[i, ]
  sid <- create_student(
    event_id   = df_id,
    first_name = s$first_name,
    last_name  = s$last_name,
    asu_id     = s$asu_id,
    email      = s$email,
    team       = s$team
  )
  student_ids[i] <- sid
  cat("  Added:", s$first_name, s$last_name, "(ID:", sid, ")\n")
}

# Check in 12 of the 20 students with timestamps between 9am-11am today
cat("Checking in 12 students...\n")
checkin_indices <- c(1, 2, 3, 5, 6, 8, 9, 10, 12, 14, 16, 19)
for (idx in checkin_indices) {
  s <- datafest_students[idx, ]
  result <- checkin_student(
    scan_value     = s$asu_id,
    event_id       = df_id,
    scanner_number = sample(1:2, 1)
  )
  cat("  Checked in:", s$first_name, s$last_name, "->", result$status, "\n")
}

# =============================================================================
# Event 2: Math Competition Spring 2026
# =============================================================================
cat("\nCreating event: Math Competition Spring 2026\n")
mc_id <- create_event(
  name        = "Math Competition Spring 2026",
  description = "Annual undergraduate mathematics competition.",
  date        = "2026-06-15",
  location    = "PSA 101, Tempe Campus"
)

math_students <- data.frame(
  first_name = c("Alice", "Brandon", "Claire", "Derek",
                  "Elena", "Frank", "Grace", "Henry"),
  last_name = c("Thompson", "Lee", "Jackson", "White",
                 "Rodriguez", "Campbell", "Mitchell", "Scott"),
  asu_id = sprintf("12%06d", seq(200001, 200008)),
  email = paste0(
    tolower(c("athompson", "blee", "cjackson", "dwhite",
              "erodriguez", "fcampbell", "gmitchell", "hscott")),
    "@asu.edu"
  ),
  stringsAsFactors = FALSE
)

cat("Adding 8 students to Math Competition...\n")
for (i in seq_len(nrow(math_students))) {
  s <- math_students[i, ]
  sid <- create_student(
    event_id   = mc_id,
    first_name = s$first_name,
    last_name  = s$last_name,
    asu_id     = s$asu_id,
    email      = s$email
  )
  cat("  Added:", s$first_name, s$last_name, "(ID:", sid, ")\n")
}

cat("\nSeed data complete!\n")
cat("  DataFest 2026: 20 students, 12 checked in\n")
cat("  Math Competition Spring 2026: 8 students, 0 checked in\n")
