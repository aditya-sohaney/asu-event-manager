# =============================================================================
# File: data/seed_data.R
# Purpose: Populate the Google Sheet with sample events, students, and
#          check-in data for testing and demos.
# Usage:  source("data/seed_data.R")
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

if (!identical(Sys.getenv("ALLOW_SEED_DATA"), "TRUE")) {
  stop(
    "Seeding is disabled by default. Set ALLOW_SEED_DATA=TRUE only for a ",
    "dedicated demo Google Sheet, then rerun this script.",
    call. = FALSE
  )
}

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
  team = rep(c("Team 1", "Team 2", "Team 3"), length.out = 20),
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
  cat("  Added student", i, "of", nrow(datafest_students), "\n")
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
                  "Elena", "Frank", "Grace", "Henry", "Irene", "Jamal"),
  last_name = c("Thompson", "Lee", "Jackson", "White",
                 "Rodriguez", "Campbell", "Mitchell", "Scott", "Young", "Reed"),
  asu_id = sprintf("12%06d", seq(200001, 200010)),
  email = paste0(
    tolower(c("athompson", "blee", "cjackson", "dwhite",
              "erodriguez", "fcampbell", "gmitchell", "hscott",
              "iyoung", "jreed")),
    "@asu.edu"
  ),
  team = rep(c("Team 1", "Team 2", "Team 3"), length.out = 10),
  stringsAsFactors = FALSE
)

cat("Adding 10 students to Math Competition...\n")
for (i in seq_len(nrow(math_students))) {
  s <- math_students[i, ]
  sid <- create_student(
    event_id   = mc_id,
    first_name = s$first_name,
    last_name  = s$last_name,
    asu_id     = s$asu_id,
    email      = s$email,
    team       = s$team
  )
  cat("  Added student", i, "of", nrow(math_students), "\n")
}

cat("Checking in 3 Math Competition students...\n")
for (idx in 1:3) {
  result <- checkin_student(
    scan_value = math_students$asu_id[idx],
    event_id = mc_id,
    scanner_number = sample(1:2, 1)
  )
  cat("  Processed demo check-in", idx, "of 3 ->", result$status, "\n")
}

cat("\nSeed data complete!\n")
cat("  DataFest 2026: 20 students, 12 checked in\n")
cat("  Math Competition Spring 2026: 10 students, 3 checked in\n")
cat("  Total: 30 students, 15 checked in, 3 team labels\n")
