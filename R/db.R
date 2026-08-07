# =============================================================================
# File: R/db.R
# Purpose: Database initialization and all CRUD helpers for events, students,
#          badge templates, and check-in log. This is the ONLY file that
#          touches the Google Sheet — no raw sheet calls anywhere else.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

# =============================================================================
# Internal helpers
# =============================================================================

#' Return the Google Sheet ID (set in global.R)
#'
#' @return Character. The Google Sheet ID.
get_sheet_id <- function() {
  sid <- if (exists("APP_GOOGLE_SHEET_ID", inherits = TRUE)) {
    get("APP_GOOGLE_SHEET_ID", inherits = TRUE)
  } else {
    Sys.getenv("GOOGLE_SHEET_ID")
  }
  if (nchar(sid) == 0L) stop("GOOGLE_SHEET_ID environment variable is not set")
  sid
}

#' Read a sheet tab, returning an empty data.frame with correct columns if empty
#'
#' @param sheet_name Character. The tab name in the Google Sheet.
#' @return A data.frame (tibble).
read_tab <- function(sheet_name) {
  df <- googlesheets4::read_sheet(get_sheet_id(), sheet = sheet_name,
                                  col_types = "c")
  if (is.null(df) || nrow(df) == 0L) return(data.frame())
  df
}

#' Generate the next integer ID for a sheet tab
#'
#' @param sheet_name Character.
#' @return Integer.
next_id <- function(sheet_name) {
  tryCatch({
    df <- read_tab(sheet_name)
    if (nrow(df) == 0L) return(1L)
    max_id <- suppressWarnings(max(as.integer(df$id), na.rm = TRUE))
    if (is.finite(max_id)) as.integer(max_id + 1L) else 1L
  }, error = function(e) {
    stop(
      paste0("Unable to allocate an ID for '", sheet_name, "': ",
             conditionMessage(e)),
      call. = FALSE
    )
  })
}

#' Run a database write while holding a process-safe filesystem lock
#'
#' @param lock_name Character. Short identifier for the protected resource.
#' @param operation Function with no arguments containing the protected write.
#' @param timeout_seconds Numeric. Maximum time to wait for another writer.
#' @return The value returned by `operation`.
#' @details The lock serializes writes across Shiny sessions sharing an app
#'   instance. It is intentionally stored under the writable data directory.
with_db_lock <- function(lock_name, operation, timeout_seconds = 15) {
  stopifnot(is.function(operation))

  lock_root <- file.path("data", ".locks")
  dir.create(lock_root, recursive = TRUE, showWarnings = FALSE)
  safe_name <- gsub("[^A-Za-z0-9_-]", "_", lock_name)
  lock_path <- file.path(lock_root, paste0(safe_name, ".lock"))
  started_at <- Sys.time()

  repeat {
    if (dir.create(lock_path, showWarnings = FALSE)) break

    lock_info <- suppressWarnings(file.info(lock_path))
    if (nrow(lock_info) == 1L && !is.na(lock_info$mtime) &&
        as.numeric(difftime(Sys.time(), lock_info$mtime, units = "secs")) > 60) {
      unlink(lock_path, recursive = TRUE, force = TRUE)
      next
    }

    if (as.numeric(difftime(Sys.time(), started_at, units = "secs")) >=
        timeout_seconds) {
      stop("The database is busy. Please retry in a few seconds.", call. = FALSE)
    }
    Sys.sleep(0.05)
  }

  on.exit(unlink(lock_path, recursive = TRUE, force = TRUE), add = TRUE)
  operation()
}

#' Find the 1-based sheet row index (accounting for header) for a given id
#'
#' @param df A data.frame read from a sheet tab.
#' @param id Integer. The row id to find.
#' @return Integer row index in the sheet (header = row 1, data starts row 2),
#'   or NULL if not found.
sheet_row_index <- function(df, id) {
  idx <- which(as.integer(df$id) == as.integer(id))
  if (length(idx) == 0L) return(NULL)
  idx[1] + 1L
}

#' Repair legacy check-in result labels
#'
#' @return Integer. Number of log rows whose `match_type` was corrected.
#' @details Older releases stored blank values for misses and recorded repeat
#'   scans as successful matches. This migration is idempotent and keeps only
#'   the first matched scan for each event/student pair as a success.
repair_checkin_match_types <- function() {
  tryCatch({
    log_df <- read_tab("checkin_log")
    if (nrow(log_df) == 0L) return(0L)

    original <- ifelse(is.na(log_df$match_type), "", log_df$match_type)
    student_id <- ifelse(is.na(log_df$student_id), "", log_df$student_id)
    missing_student <- !nzchar(student_id)
    log_df$match_type[missing_student] <- "not_found"

    matched_indices <- which(!missing_student)
    if (length(matched_indices) > 0L) {
      match_keys <- paste(log_df$event_id, student_id, sep = "::")
      for (key in unique(match_keys[matched_indices])) {
        key_indices <- which(match_keys == key)
        ordering <- order(
          log_df$scanned_at[key_indices],
          suppressWarnings(as.integer(log_df$id[key_indices])),
          na.last = TRUE
        )
        ordered_indices <- key_indices[ordering]
        first_index <- ordered_indices[1]
        first_value <- ifelse(is.na(log_df$scan_value[first_index]), "",
                              log_df$scan_value[first_index])
        log_df$match_type[first_index] <- if (
          grepl("^ASUEVENT-[0-9]+-[0-9]+-[A-Z0-9]{6}$", first_value)
        ) "qr_code" else "asu_id"

        if (length(ordered_indices) > 1L) {
          log_df$match_type[ordered_indices[-1]] <- "duplicate"
        }
      }
    }

    changed <- sum(original != log_df$match_type)
    if (changed > 0L) {
      with_db_lock("database", function() {
        googlesheets4::sheet_write(
          log_df, ss = get_sheet_id(), sheet = "checkin_log"
        )
      })
    }
    as.integer(changed)
  }, error = function(e) {
    warning("[db.R] repair_checkin_match_types: ", conditionMessage(e))
    0L
  })
}

# =============================================================================
# Schema initialisation
# =============================================================================

#' Initialise the Google Sheet tabs (idempotent)
#'
#' @param con Ignored. Kept for API compatibility.
#' @return NULL (invisible). Called for side effects only.
#' @details Creates all four tabs with header rows if they do not already exist.
init_db <- function(con = NULL) {
  tryCatch({
    existing <- googlesheets4::sheet_names(get_sheet_id())

    # events
    if (!("events" %in% existing)) {
      googlesheets4::sheet_add(get_sheet_id(), sheet = "events")
      googlesheets4::sheet_write(
        data.frame(
          id = integer(0), name = character(0), description = character(0),
          event_date = character(0), location = character(0),
          is_active = integer(0), created_at = character(0),
          stringsAsFactors = FALSE
        ),
        ss = get_sheet_id(), sheet = "events"
      )
    }

    # students
    if (!("students" %in% existing)) {
      googlesheets4::sheet_add(get_sheet_id(), sheet = "students")
      googlesheets4::sheet_write(
        data.frame(
          id = integer(0), event_id = integer(0),
          first_name = character(0), last_name = character(0),
          asu_id = character(0), email = character(0),
          team = character(0), custom_qr_code = character(0),
          checked_in = integer(0), checked_in_at = character(0),
          created_at = character(0),
          stringsAsFactors = FALSE
        ),
        ss = get_sheet_id(), sheet = "students"
      )
    }

    # id_badge_templates
    if (!("id_badge_templates" %in% existing)) {
      googlesheets4::sheet_add(get_sheet_id(), sheet = "id_badge_templates")
      googlesheets4::sheet_write(
        data.frame(
          id = integer(0), event_id = integer(0),
          template_json = character(0), updated_at = character(0),
          stringsAsFactors = FALSE
        ),
        ss = get_sheet_id(), sheet = "id_badge_templates"
      )
    }

    # checkin_log
    if (!("checkin_log" %in% existing)) {
      googlesheets4::sheet_add(get_sheet_id(), sheet = "checkin_log")
      googlesheets4::sheet_write(
        data.frame(
          id = integer(0), event_id = integer(0),
          student_id = integer(0), scan_value = character(0),
          match_type = character(0), scanner_number = integer(0),
          scanned_at = character(0),
          stringsAsFactors = FALSE
        ),
        ss = get_sheet_id(), sheet = "checkin_log"
      )
    }

    # Remove default "Sheet1" if it exists and our tabs are present
    updated <- googlesheets4::sheet_names(get_sheet_id())
    if ("Sheet1" %in% updated && length(updated) > 1L) {
      tryCatch(
        googlesheets4::sheet_delete(get_sheet_id(), sheet = "Sheet1"),
        error = function(e) NULL
      )
    }

    repair_checkin_match_types()

    # A newly migrated installation may have events but no persisted selection.
    # Select the newest event once so every module is usable after restart.
    events <- get_events()
    if (nrow(events) > 0L && !any(
      suppressWarnings(as.integer(events$is_active)) == 1L,
      na.rm = TRUE
    )) {
      set_active_event(event_id = events$id[1])
    }

  }, error = function(e) {
    warning("[db.R] Schema init failed: ", conditionMessage(e))
  })

  invisible(NULL)
}

# =============================================================================
# Events CRUD
# =============================================================================

#' Fetch all events ordered by creation date (newest first)
#'
#' @param con Ignored.
#' @return A data.frame with all rows from events. Empty data.frame if none.
get_events <- function(con = NULL) {
  tryCatch({
    df <- read_tab("events")
    if (nrow(df) == 0L) return(data.frame())
    df$id <- as.integer(df$id)
    df <- df[order(df$created_at, decreasing = TRUE), , drop = FALSE]
    as.data.frame(df)
  }, error = function(e) {
    warning("[db.R] get_events: ", conditionMessage(e))
    data.frame()
  })
}

#' Fetch a single event by ID
#'
#' @param con Ignored.
#' @param event_id Integer. Primary key of the event.
#' @return A one-row data.frame, or NULL if not found.
get_event <- function(con = NULL, event_id) {
  tryCatch({
    df <- read_tab("events")
    if (nrow(df) == 0L) return(NULL)
    df$id <- as.integer(df$id)
    row <- df[df$id == as.integer(event_id), , drop = FALSE]
    if (nrow(row) == 0L) NULL else as.data.frame(row[1, , drop = FALSE])
  }, error = function(e) {
    warning("[db.R] get_event: ", conditionMessage(e))
    NULL
  })
}

#' Fetch the persistently active event
#'
#' @param con Ignored.
#' @return A one-row data.frame, or NULL when no event is active.
get_active_event <- function(con = NULL) {
  tryCatch({
    df <- read_tab("events")
    if (nrow(df) == 0L) return(NULL)
    df$id <- as.integer(df$id)
    active <- suppressWarnings(as.integer(df$is_active)) == 1L
    row <- df[!is.na(active) & active, , drop = FALSE]
    if (nrow(row) == 0L) NULL else as.data.frame(row[1, , drop = FALSE])
  }, error = function(e) {
    warning("[db.R] get_active_event: ", conditionMessage(e))
    NULL
  })
}

#' Persist one event as the globally active event
#'
#' @param con Ignored.
#' @param event_id Integer. Event to mark active.
#' @return Logical TRUE on success, FALSE on failure.
#' @details Clears the active flag from every other event in the same write.
set_active_event <- function(con = NULL, event_id) {
  tryCatch({
    with_db_lock("database", function() {
      df <- read_tab("events")
      if (nrow(df) == 0L) return(FALSE)
      ids <- suppressWarnings(as.integer(df$id))
      target <- which(ids == as.integer(event_id))
      if (length(target) == 0L) return(FALSE)
      df$is_active <- "0"
      df$is_active[target[1]] <- "1"
      googlesheets4::sheet_write(df, ss = get_sheet_id(), sheet = "events")
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] set_active_event: ", conditionMessage(e))
    FALSE
  })
}

#' Create a new event
#'
#' @param con Ignored.
#' @param name Character. Event name (required).
#' @param description Character or NULL.
#' @param date Character or NULL. ISO-8601 date string.
#' @param location Character or NULL.
#' @return Integer row ID of the newly inserted event, or NULL on failure.
create_event <- function(con = NULL, name, description = NULL, date = NULL,
                         location = NULL) {
  tryCatch({
    with_db_lock("database", function() {
      events_before <- read_tab("events")
      new_id <- if (nrow(events_before) == 0L) {
        1L
      } else {
        max_id <- suppressWarnings(max(as.integer(events_before$id), na.rm = TRUE))
        if (!is.finite(max_id)) 1L else as.integer(max_id + 1L)
      }
      has_active <- nrow(events_before) > 0L &&
        any(suppressWarnings(as.integer(events_before$is_active)) == 1L,
            na.rm = TRUE)
      new_row <- data.frame(
        id          = as.character(new_id),
        name        = name,
        description = ifelse(is.null(description), "", description),
        event_date  = ifelse(is.null(date), "", date),
        location    = ifelse(is.null(location), "", location),
        is_active   = if (has_active) "0" else "1",
        created_at  = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        stringsAsFactors = FALSE
      )
      googlesheets4::sheet_append(get_sheet_id(), new_row, sheet = "events")
      as.integer(new_id)
    })
  }, error = function(e) {
    warning("[db.R] create_event: ", conditionMessage(e))
    NULL
  })
}

#' Update an existing event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @param name Character.
#' @param description Character or NULL.
#' @param date Character or NULL.
#' @param location Character or NULL.
#' @return Logical TRUE on success, FALSE on failure.
update_event <- function(con = NULL, event_id, name, description = NULL,
                         date = NULL, location = NULL) {
  tryCatch({
    with_db_lock("database", function() {
      df <- read_tab("events")
      row_idx <- sheet_row_index(df, event_id)
      if (is.null(row_idx)) return(FALSE)

      df_idx <- row_idx - 1L
      df$name[df_idx]        <- name
      df$description[df_idx] <- ifelse(is.null(description), "", description)
      df$event_date[df_idx]  <- ifelse(is.null(date), "", date)
      df$location[df_idx]    <- ifelse(is.null(location), "", location)

      updated_row <- df[df_idx, , drop = FALSE]
      range_str <- paste0("events!A", row_idx, ":G", row_idx)
      googlesheets4::range_write(get_sheet_id(), updated_row, sheet = "events",
                                 range = range_str, col_names = FALSE)
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] update_event: ", conditionMessage(e))
    FALSE
  })
}

#' Delete an event and all associated data
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return Logical TRUE on success, FALSE on failure.
delete_event <- function(con = NULL, event_id) {
  tryCatch({
    with_db_lock("database", function() {
      eid <- as.integer(event_id)

      # Delete child rows from checkin_log
      cl <- read_tab("checkin_log")
      if (nrow(cl) > 0L) {
        cl$event_id <- as.integer(cl$event_id)
        keep <- cl[cl$event_id != eid, , drop = FALSE]
        googlesheets4::sheet_write(keep, ss = get_sheet_id(), sheet = "checkin_log")
      }

      # Delete child rows from students
      st <- read_tab("students")
      if (nrow(st) > 0L) {
        st$event_id <- as.integer(st$event_id)
        keep <- st[st$event_id != eid, , drop = FALSE]
        googlesheets4::sheet_write(keep, ss = get_sheet_id(), sheet = "students")
      }

      # Delete child rows from id_badge_templates
      bt <- read_tab("id_badge_templates")
      if (nrow(bt) > 0L) {
        bt$event_id <- as.integer(bt$event_id)
        keep <- bt[bt$event_id != eid, , drop = FALSE]
        googlesheets4::sheet_write(
          keep, ss = get_sheet_id(), sheet = "id_badge_templates"
        )
      }

      # Delete the event itself
      ev <- read_tab("events")
      ev$id <- as.integer(ev$id)
      keep <- ev[ev$id != eid, , drop = FALSE]
      if (nrow(keep) > 0L && !any(as.integer(keep$is_active) == 1L, na.rm = TRUE)) {
        keep$is_active[1] <- 1L
      }
      googlesheets4::sheet_write(keep, ss = get_sheet_id(), sheet = "events")

      TRUE
    })
  }, error = function(e) {
    warning("[db.R] delete_event: ", conditionMessage(e))
    FALSE
  })
}

# =============================================================================
# Students CRUD
# =============================================================================

#' Fetch all students for a given event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A data.frame of student rows ordered by last_name, first_name.
get_students_for_event <- function(con = NULL, event_id) {
  tryCatch({
    df <- read_tab("students")
    if (nrow(df) == 0L) return(data.frame())
    df$id         <- as.integer(df$id)
    df$event_id   <- as.integer(df$event_id)
    df$checked_in <- as.integer(df$checked_in)
    rows <- df[df$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(rows) == 0L) return(data.frame())
    rows <- rows[order(rows$last_name, rows$first_name), , drop = FALSE]
    as.data.frame(rows)
  }, error = function(e) {
    warning("[db.R] get_students_for_event: ", conditionMessage(e))
    data.frame()
  })
}

#' Fetch a single student by ID
#'
#' @param con Ignored.
#' @param student_id Integer.
#' @return A one-row data.frame, or NULL if not found.
get_student <- function(con = NULL, student_id) {
  tryCatch({
    df <- read_tab("students")
    if (nrow(df) == 0L) return(NULL)
    df$id         <- as.integer(df$id)
    df$checked_in <- as.integer(df$checked_in)
    row <- df[df$id == as.integer(student_id), , drop = FALSE]
    if (nrow(row) == 0L) NULL else as.data.frame(row[1, , drop = FALSE])
  }, error = function(e) {
    warning("[db.R] get_student: ", conditionMessage(e))
    NULL
  })
}

#' Check whether an ASU ID is already registered for an event
#'
#' @param event_id Integer. Event to search.
#' @param asu_id Character or NULL. ASU ID to check.
#' @param exclude_student_id Integer or NULL. Existing student to ignore while
#'   validating an edit.
#' @return Logical. TRUE when another student already uses the ASU ID.
asu_id_exists <- function(event_id, asu_id, exclude_student_id = NULL) {
  if (is.null(asu_id) || is.na(asu_id) || !nzchar(trimws(asu_id))) return(FALSE)
  students <- get_students_for_event(event_id = event_id)
  if (nrow(students) == 0L) return(FALSE)
  matches <- !is.na(students$asu_id) &
    trimws(students$asu_id) == trimws(asu_id)
  if (!is.null(exclude_student_id)) {
    matches <- matches & as.integer(students$id) != as.integer(exclude_student_id)
  }
  any(matches)
}

#' Validate an optional email address
#'
#' @param email Character or NULL.
#' @return Logical. TRUE for blank values or a structurally valid email.
valid_email_address <- function(email) {
  if (is.null(email) || is.na(email) || !nzchar(trimws(email))) return(TRUE)
  grepl("^[^[:space:]@]+@[^[:space:]@]+\\.[^[:space:]@]+$", trimws(email))
}

#' Create a new student and auto-generate a unique QR code
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @param first_name Character.
#' @param last_name Character.
#' @param asu_id Character or NULL.
#' @param email Character or NULL.
#' @param team Character or NULL.
#' @return Integer row ID of the newly inserted student, or NULL on failure.
create_student <- function(con = NULL, event_id, first_name, last_name,
                           asu_id = NULL, email = NULL, team = NULL) {
  tryCatch({
    with_db_lock("database", function() {
      first_name <- trimws(first_name)
      last_name <- trimws(last_name)
      asu_id <- if (is.null(asu_id)) "" else trimws(asu_id)
      email <- if (is.null(email)) "" else trimws(email)
      team <- if (is.null(team)) "" else trimws(team)
      if (!nzchar(first_name) || !nzchar(last_name)) {
        stop("First name and last name are required.", call. = FALSE)
      }
      if (nchar(first_name) > 100L || nchar(last_name) > 100L ||
          nchar(asu_id) > 100L || nchar(email) > 254L || nchar(team) > 100L) {
        stop("One or more student fields exceed the allowed length.", call. = FALSE)
      }
      if (!valid_email_address(email)) {
        stop("Enter a valid email address.", call. = FALSE)
      }

      all_students <- read_tab("students")
      if (nrow(all_students) > 0L && nzchar(asu_id)) {
        duplicate_asu <- as.integer(all_students$event_id) == as.integer(event_id) &
          !is.na(all_students$asu_id) & trimws(all_students$asu_id) == asu_id
        if (any(duplicate_asu, na.rm = TRUE)) {
          stop("That ASU ID is already registered for this event.", call. = FALSE)
        }
      }

      student_id <- if (nrow(all_students) == 0L) {
        1L
      } else {
        max_id <- suppressWarnings(max(as.integer(all_students$id), na.rm = TRUE))
        if (!is.finite(max_id)) 1L else as.integer(max_id + 1L)
      }

      existing_qr <- if (nrow(all_students) > 0L) all_students$custom_qr_code
                     else character(0)
      qr_code <- generate_qr_string(event_id, student_id)
      attempts <- 1L
      while (qr_code %in% existing_qr && attempts < 5L) {
        qr_code <- generate_qr_string(event_id, student_id)
        attempts <- attempts + 1L
      }
      if (qr_code %in% existing_qr) {
        stop("Unable to generate a unique QR code. Please retry.", call. = FALSE)
      }

      new_row <- data.frame(
        id              = as.character(student_id),
        event_id        = as.character(as.integer(event_id)),
        first_name      = first_name,
        last_name       = last_name,
        asu_id          = asu_id,
        email           = email,
        team            = team,
        custom_qr_code  = qr_code,
        checked_in      = "0",
        checked_in_at   = "",
        created_at      = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        stringsAsFactors = FALSE
      )
      googlesheets4::sheet_append(get_sheet_id(), new_row, sheet = "students")
      as.integer(student_id)
    })
  }, error = function(e) {
    warning("[db.R] create_student: ", conditionMessage(e))
    NULL
  })
}

#' Update an existing student's profile fields
#'
#' @param con Ignored.
#' @param student_id Integer.
#' @param first_name Character.
#' @param last_name Character.
#' @param asu_id Character or NULL.
#' @param email Character or NULL.
#' @param team Character or NULL.
#' @return Logical TRUE on success, FALSE on failure.
update_student <- function(con = NULL, student_id, first_name, last_name,
                           asu_id = NULL, email = NULL, team = NULL) {
  tryCatch({
    with_db_lock("database", function() {
      first_name <- trimws(first_name)
      last_name <- trimws(last_name)
      asu_id <- if (is.null(asu_id)) "" else trimws(asu_id)
      email <- if (is.null(email)) "" else trimws(email)
      team <- if (is.null(team)) "" else trimws(team)
      if (!nzchar(first_name) || !nzchar(last_name)) return(FALSE)
      if (nchar(first_name) > 100L || nchar(last_name) > 100L ||
          nchar(asu_id) > 100L || nchar(email) > 254L || nchar(team) > 100L) {
        return(FALSE)
      }
      if (!valid_email_address(email)) return(FALSE)

      df <- read_tab("students")
      row_idx <- sheet_row_index(df, student_id)
      if (is.null(row_idx)) return(FALSE)
      df_idx <- row_idx - 1L

      if (nzchar(asu_id)) {
        same_event <- as.integer(df$event_id) == as.integer(df$event_id[df_idx])
        duplicate_asu <- same_event & as.integer(df$id) != as.integer(student_id) &
          !is.na(df$asu_id) & trimws(df$asu_id) == asu_id
        if (any(duplicate_asu, na.rm = TRUE)) return(FALSE)
      }

      df$first_name[df_idx] <- first_name
      df$last_name[df_idx]  <- last_name
      df$asu_id[df_idx]     <- asu_id
      df$email[df_idx]      <- email
      df$team[df_idx]       <- team

      updated_row <- df[df_idx, , drop = FALSE]
      range_str <- paste0("students!A", row_idx, ":K", row_idx)
      googlesheets4::range_write(get_sheet_id(), updated_row, sheet = "students",
                                 range = range_str, col_names = FALSE)
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] update_student: ", conditionMessage(e))
    FALSE
  })
}

#' Delete a student and their check-in log entries
#'
#' @param con Ignored.
#' @param student_id Integer.
#' @return Logical TRUE on success, FALSE on failure.
delete_student <- function(con = NULL, student_id) {
  tryCatch({
    with_db_lock("database", function() {
      sid <- as.integer(student_id)

      # Remove from checkin_log
      cl <- read_tab("checkin_log")
      if (nrow(cl) > 0L) {
        cl$student_id <- suppressWarnings(as.integer(cl$student_id))
        keep <- cl[is.na(cl$student_id) | cl$student_id != sid, , drop = FALSE]
        googlesheets4::sheet_write(
          keep, ss = get_sheet_id(), sheet = "checkin_log"
        )
      }

      # Remove student
      st <- read_tab("students")
      st$id <- as.integer(st$id)
      keep <- st[st$id != sid, , drop = FALSE]
      googlesheets4::sheet_write(keep, ss = get_sheet_id(), sheet = "students")

      TRUE
    })
  }, error = function(e) {
    warning("[db.R] delete_student: ", conditionMessage(e))
    FALSE
  })
}

#' Bulk-import students from a data.frame (CSV import)
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @param df A data.frame. Required columns: first_name, last_name.
#' @return A list with imported (integer) and skipped (integer) counts.
import_students_csv <- function(con = NULL, event_id, df) {
  imported <- 0L
  skipped  <- 0L

  if (!all(c("first_name", "last_name") %in% names(df))) {
    warning("[db.R] import_students_csv: missing required columns")
    return(list(imported = imported, skipped = as.integer(nrow(df))))
  }

  safe_col <- function(row, col) {
    if (!(col %in% names(row))) return(NULL)
    val <- row[[col]]
    if (is.null(val) || is.na(val) || trimws(as.character(val)) == "") NULL
    else trimws(as.character(val))
  }

  eid <- as.integer(event_id)

  # Pre-load existing ASU IDs for duplicate detection
  existing_students <- tryCatch({
    st <- read_tab("students")
    if (nrow(st) == 0L) character(0)
    else {
      st$event_id <- as.integer(st$event_id)
      evt_students <- st[st$event_id == eid, , drop = FALSE]
      evt_asu <- evt_students$asu_id
      evt_asu[!is.na(evt_asu) & evt_asu != ""]
    }
  }, error = function(e) character(0))

  existing_asu_ids <- existing_students

  for (i in seq_len(nrow(df))) {
    row <- df[i, , drop = FALSE]
    first <- safe_col(row, "first_name")
    last  <- safe_col(row, "last_name")
    if (is.null(first) || is.null(last)) {
      skipped <- skipped + 1L
      next
    }

    asu   <- safe_col(row, "asu_id")
    email <- safe_col(row, "email")
    team  <- safe_col(row, "team")

    if (!is.null(asu) && asu %in% existing_asu_ids) {
      skipped <- skipped + 1L
      next
    }

    result <- create_student(NULL, eid, first, last,
                             asu_id = asu, email = email, team = team)
    if (is.null(result)) {
      skipped <- skipped + 1L
    } else {
      imported <- imported + 1L
      if (!is.null(asu)) existing_asu_ids <- c(existing_asu_ids, asu)
    }
  }

  list(imported = imported, skipped = skipped)
}

# =============================================================================
# Check-in
# =============================================================================

#' Process a barcode-scanner check-in
#'
#' @param con Ignored.
#' @param scan_value Character. The raw string sent by the barcode scanner.
#' @param event_id Integer. The currently active event.
#' @param scanner_number Integer. 1 or 2.
#' @return A named list with status, student, match_field, message.
checkin_student <- function(con = NULL, scan_value, event_id, scanner_number = 1L) {
  eid     <- as.integer(event_id)
  scanner <- as.integer(scanner_number)
  scan_value <- trimws(scan_value)

  tryCatch({
    if (is.na(eid) || !nzchar(scan_value)) {
      stop("A scan value and active event are required.", call. = FALSE)
    }
    if (is.na(scanner) || !scanner %in% c(0L, 1L, 2L)) scanner <- 1L

    with_db_lock("database", function() {
    # Read students for this event
    all_students <- read_tab("students")
    if (nrow(all_students) == 0L) all_students <- data.frame()

    student <- NULL
    match_field <- NULL

    if (nrow(all_students) > 0L) {
      all_students$id         <- as.integer(all_students$id)
      all_students$event_id   <- as.integer(all_students$event_id)
      all_students$checked_in <- as.integer(all_students$checked_in)

      evt_students <- all_students[all_students$event_id == eid, , drop = FALSE]

      # Match by asu_id first
      match_asu <- evt_students[!is.na(evt_students$asu_id) &
                                  evt_students$asu_id != "" &
                                  evt_students$asu_id == scan_value, , drop = FALSE]
      if (nrow(match_asu) > 0L) {
        student <- match_asu[1, , drop = FALSE]
        match_field <- "asu_id"
      } else {
        # Then by custom_qr_code
        match_qr <- evt_students[!is.na(evt_students$custom_qr_code) &
                                   evt_students$custom_qr_code == scan_value, , drop = FALSE]
        if (nrow(match_qr) > 0L) {
          student <- match_qr[1, , drop = FALSE]
          match_field <- "qr_code"
        }
      }
    }

    now_ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    # Not found
    if (is.null(student)) {
      log_row <- data.frame(
        id             = as.character(next_id("checkin_log")),
        event_id       = as.character(eid),
        student_id     = "",
        scan_value     = scan_value,
        match_type     = "not_found",
        scanner_number = as.character(scanner),
        scanned_at     = now_ts,
        stringsAsFactors = FALSE
      )
      googlesheets4::sheet_append(get_sheet_id(), log_row, sheet = "checkin_log")
      return(list(
        status      = "not_found",
        student     = NULL,
        match_field = NULL,
        message     = paste0("Not found: ", scan_value)
      ))
    }

    sid <- as.integer(student$id[1])

    # Already checked in
    if (student$checked_in[1] == 1L) {
      log_row <- data.frame(
        id             = as.character(next_id("checkin_log")),
        event_id       = as.character(eid),
        student_id     = as.character(sid),
        scan_value     = scan_value,
        match_type     = "duplicate",
        scanner_number = as.character(scanner),
        scanned_at     = now_ts,
        stringsAsFactors = FALSE
      )
      googlesheets4::sheet_append(get_sheet_id(), log_row, sheet = "checkin_log")
      return(list(
        status      = "duplicate",
        student     = as.data.frame(student),
        match_field = match_field,
        message     = paste0(
          "Already checked in: ",
          student$first_name[1], " ", student$last_name[1],
          " (at ", student$checked_in_at[1], ")"
        )
      ))
    }

    # Success: mark checked in using the same locked snapshot.
    row_idx <- sheet_row_index(all_students, sid)
    if (!is.null(row_idx)) {
      df_idx <- row_idx - 1L
      all_students$checked_in[df_idx]    <- "1"
      all_students$checked_in_at[df_idx] <- now_ts
      updated_row <- all_students[df_idx, , drop = FALSE]
      range_str <- paste0("students!A", row_idx, ":K", row_idx)
      googlesheets4::range_write(get_sheet_id(), updated_row, sheet = "students",
                                 range = range_str, col_names = FALSE)
    }

    # Log the scan
    log_row <- data.frame(
      id             = as.character(next_id("checkin_log")),
      event_id       = as.character(eid),
      student_id     = as.character(sid),
      scan_value     = scan_value,
      match_type     = match_field,
      scanner_number = as.character(scanner),
      scanned_at     = now_ts,
      stringsAsFactors = FALSE
    )
    googlesheets4::sheet_append(get_sheet_id(), log_row, sheet = "checkin_log")

    # Update return object
    student$checked_in[1]    <- 1L
    student$checked_in_at[1] <- now_ts

    team_part <- if (!is.na(student$team[1]) && nchar(student$team[1]) > 0) {
      paste0(" \u2014 ", student$team[1])
    } else {
      ""
    }

    list(
      status      = "success",
      student     = as.data.frame(student),
      match_field = match_field,
      message     = paste0("Welcome, ", student$first_name[1], " ",
                           student$last_name[1], team_part)
    )
    })
  }, error = function(e) {
    warning("[db.R] checkin_student: ", conditionMessage(e))
    list(
      status      = "error",
      student     = NULL,
      match_field = NULL,
      message     = paste0("Check-in error: ", conditionMessage(e))
    )
  })
}

# =============================================================================
# Check-in log & stats (reports)
# =============================================================================

#' Get the check-in log for an event (most recent first)
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @param limit Integer or NULL.
#' @return A data.frame with scan identifiers, match type, timestamp, scanner,
#'   raw value, and joined student display fields.
get_checkin_log <- function(con = NULL, event_id, limit = NULL) {
  tryCatch({
    cl <- read_tab("checkin_log")
    if (nrow(cl) == 0L) return(data.frame())
    cl$event_id <- as.integer(cl$event_id)
    cl <- cl[cl$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(cl) == 0L) return(data.frame())

    # Join with students for names
    st <- read_tab("students")
    if (nrow(st) > 0L) {
      st$id <- as.integer(st$id)
      cl$student_id_int <- suppressWarnings(as.integer(cl$student_id))
      cl <- merge(cl, st[, c("id", "first_name", "last_name", "team"), drop = FALSE],
                  by.x = "student_id_int", by.y = "id", all.x = TRUE)
    } else {
      cl$first_name <- NA_character_
      cl$last_name  <- NA_character_
      cl$team       <- NA_character_
    }

    cl <- cl[order(cl$scanned_at, decreasing = TRUE), , drop = FALSE]

    if (!is.null(limit)) {
      cl <- utils::head(cl, as.integer(limit))
    }

    result <- data.frame(
      id             = cl$id,
      student_id     = cl$student_id,
      scan_value     = cl$scan_value,
      match_type     = cl$match_type,
      scanner_number = cl$scanner_number,
      scanned_at     = cl$scanned_at,
      first_name     = cl$first_name,
      last_name      = cl$last_name,
      team           = cl$team,
      stringsAsFactors = FALSE
    )
    as.data.frame(result)
  }, error = function(e) {
    warning("[db.R] get_checkin_log: ", conditionMessage(e))
    data.frame()
  })
}

#' Get summary check-in statistics for an event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A named list: total, checked_in, not_checked_in, pct.
get_checkin_stats <- function(con = NULL, event_id) {
  tryCatch({
    df <- read_tab("students")
    if (nrow(df) == 0L) {
      return(list(total = 0L, checked_in = 0L, not_checked_in = 0L, pct = 0))
    }
    df$event_id   <- as.integer(df$event_id)
    df$checked_in <- as.integer(df$checked_in)
    evt <- df[df$event_id == as.integer(event_id), , drop = FALSE]
    total      <- nrow(evt)
    checked_in <- sum(evt$checked_in == 1L, na.rm = TRUE)
    list(
      total          = as.integer(total),
      checked_in     = as.integer(checked_in),
      not_checked_in = as.integer(total - checked_in),
      pct            = if (total > 0L) round(checked_in / total * 100, 1) else 0
    )
  }, error = function(e) {
    warning("[db.R] get_checkin_stats: ", conditionMessage(e))
    list(total = 0L, checked_in = 0L, not_checked_in = 0L, pct = 0)
  })
}

#' Get per-team check-in breakdown for an event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A data.frame with columns: team, registered, checked_in.
get_team_stats <- function(con = NULL, event_id) {
  tryCatch({
    df <- read_tab("students")
    if (nrow(df) == 0L) {
      return(data.frame(team = character(0), registered = integer(0),
                        checked_in = integer(0)))
    }
    df$event_id   <- as.integer(df$event_id)
    df$checked_in <- as.integer(df$checked_in)
    evt <- df[df$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(evt) == 0L) {
      return(data.frame(team = character(0), registered = integer(0),
                        checked_in = integer(0)))
    }
    evt$team <- ifelse(is.na(evt$team) | evt$team == "", "(No team)", evt$team)
    result <- stats::aggregate(
      checked_in ~ team,
      data = evt,
      FUN = function(x) c(registered = length(x), checked_in = sum(x == 1L))
    )
    out <- data.frame(
      team       = result$team,
      registered = result$checked_in[, "registered"],
      checked_in = result$checked_in[, "checked_in"],
      stringsAsFactors = FALSE
    )
    out[order(out$team), , drop = FALSE]
  }, error = function(e) {
    warning("[db.R] get_team_stats: ", conditionMessage(e))
    data.frame(team = character(0), registered = integer(0),
               checked_in = integer(0))
  })
}

#' Get per-scanner scan counts for an event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A data.frame with columns: scanner_number, scans.
get_scanner_stats <- function(con = NULL, event_id) {
  tryCatch({
    cl <- read_tab("checkin_log")
    if (nrow(cl) == 0L) {
      return(data.frame(scanner_number = integer(0), scans = integer(0)))
    }
    cl$event_id <- as.integer(cl$event_id)
    evt <- cl[cl$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(evt) == 0L) {
      return(data.frame(scanner_number = integer(0), scans = integer(0)))
    }
    result <- as.data.frame(table(scanner_number = evt$scanner_number))
    names(result) <- c("scanner_number", "scans")
    result$scanner_number <- as.integer(result$scanner_number)
    result$scans <- as.integer(result$scans)
    result[order(result$scanner_number), , drop = FALSE]
  }, error = function(e) {
    warning("[db.R] get_scanner_stats: ", conditionMessage(e))
    data.frame(scanner_number = integer(0), scans = integer(0))
  })
}

#' Get check-in timeline data in 15-minute buckets (cumulative)
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A data.frame with columns: time_bucket (POSIXct), cumulative_count.
get_checkin_timeline <- function(con = NULL, event_id) {
  tryCatch({
    cl <- read_tab("checkin_log")
    if (nrow(cl) == 0L) {
      return(data.frame(time_bucket = as.POSIXct(character(0)),
                        cumulative_count = integer(0)))
    }
    cl$event_id <- as.integer(cl$event_id)
    evt_cl <- cl[cl$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(evt_cl) == 0L) {
      return(data.frame(time_bucket = as.POSIXct(character(0)),
                        cumulative_count = integer(0)))
    }

    # Only first-time successful check-ins; exclude duplicates and misses.
    evt_cl <- evt_cl[
      !is.na(evt_cl$student_id) & nzchar(evt_cl$student_id) &
        evt_cl$match_type %in% c("asu_id", "qr_code"),
      , drop = FALSE
    ]
    if (nrow(evt_cl) == 0L) {
      return(data.frame(time_bucket = as.POSIXct(character(0)),
                        cumulative_count = integer(0)))
    }

    timestamps <- as.POSIXct(evt_cl$scanned_at, format = "%Y-%m-%d %H:%M:%S")
    timestamps <- timestamps[!is.na(timestamps)]
    if (length(timestamps) == 0L) {
      return(data.frame(time_bucket = as.POSIXct(character(0)),
                        cumulative_count = integer(0)))
    }

    # Floor to 15-minute intervals
    bucket <- as.POSIXct(floor(as.numeric(timestamps) / 900) * 900,
                         origin = "1970-01-01")
    counts <- as.data.frame(table(bucket = bucket), stringsAsFactors = FALSE)
    counts$bucket <- as.POSIXct(counts$bucket)
    counts <- counts[order(counts$bucket), , drop = FALSE]
    counts$cumulative_count <- cumsum(counts$Freq)

    data.frame(
      time_bucket      = counts$bucket,
      cumulative_count = as.integer(counts$cumulative_count),
      stringsAsFactors = FALSE
    )
  }, error = function(e) {
    warning("[db.R] get_checkin_timeline: ", conditionMessage(e))
    data.frame(time_bucket = as.POSIXct(character(0)),
               cumulative_count = integer(0))
  })
}

# =============================================================================
# Badge templates CRUD
# =============================================================================

#' Get the badge template for an event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return A parsed list from the stored JSON, or NULL if no template exists.
get_badge_template <- function(con = NULL, event_id) {
  tryCatch({
    df <- read_tab("id_badge_templates")
    if (nrow(df) == 0L) return(NULL)
    df$event_id <- as.integer(df$event_id)
    row <- df[df$event_id == as.integer(event_id), , drop = FALSE]
    if (nrow(row) == 0L) return(NULL)
    jsonlite::fromJSON(row$template_json[1], simplifyVector = FALSE)
  }, error = function(e) {
    warning("[db.R] get_badge_template: ", conditionMessage(e))
    NULL
  })
}

#' Save or update a badge template for an event (upsert)
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @param template_list A list representing the badge layout.
#' @return Logical TRUE on success, FALSE on failure.
save_badge_template <- function(con = NULL, event_id, template_list) {
  tryCatch({
    with_db_lock("database", function() {
      eid  <- as.integer(event_id)
      json <- as.character(jsonlite::toJSON(template_list, auto_unbox = TRUE))

      df <- read_tab("id_badge_templates")
      if (nrow(df) > 0L) {
        df$event_id <- as.integer(df$event_id)
      }

      existing <- if (nrow(df) > 0L) df[df$event_id == eid, , drop = FALSE]
                  else data.frame()

      if (nrow(existing) == 0L) {
        new_id <- if (nrow(df) == 0L) 1L else {
          max_id <- suppressWarnings(max(as.integer(df$id), na.rm = TRUE))
          if (is.finite(max_id)) as.integer(max_id + 1L) else 1L
        }
        new_row <- data.frame(
          id            = as.character(new_id),
          event_id      = as.character(eid),
          template_json = json,
          updated_at    = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          stringsAsFactors = FALSE
        )
        googlesheets4::sheet_append(
          get_sheet_id(), new_row, sheet = "id_badge_templates"
        )
      } else {
        row_idx <- sheet_row_index(df, existing$id[1])
        if (!is.null(row_idx)) {
          df_idx <- row_idx - 1L
          df$template_json[df_idx] <- json
          df$updated_at[df_idx] <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
          updated_row <- df[df_idx, , drop = FALSE]
          range_str <- paste0("id_badge_templates!A", row_idx, ":D", row_idx)
          googlesheets4::range_write(
            get_sheet_id(), updated_row, sheet = "id_badge_templates",
            range = range_str, col_names = FALSE
          )
        }
      }
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] save_badge_template: ", conditionMessage(e))
    FALSE
  })
}

#' Delete the badge template for an event
#'
#' @param con Ignored.
#' @param event_id Integer.
#' @return Logical TRUE on success, FALSE on failure.
delete_badge_template <- function(con = NULL, event_id) {
  tryCatch({
    with_db_lock("database", function() {
      df <- read_tab("id_badge_templates")
      if (nrow(df) == 0L) return(TRUE)
      df$event_id <- as.integer(df$event_id)
      keep <- df[df$event_id != as.integer(event_id), , drop = FALSE]
      googlesheets4::sheet_write(
        keep, ss = get_sheet_id(), sheet = "id_badge_templates"
      )
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] delete_badge_template: ", conditionMessage(e))
    FALSE
  })
}

# =============================================================================
# Teams helpers
# =============================================================================

#' Update a single student's team field
#'
#' @param student_id Integer. The student ID.
#' @param new_team Character. The new team name (use "" to unassign).
#' @return Logical TRUE on success, FALSE on failure.
update_student_team <- function(student_id, new_team) {
  tryCatch({
    with_db_lock("database", function() {
      clean_team <- trimws(as.character(new_team))
      if (nchar(clean_team) > 100L) return(FALSE)
      df <- read_tab("students")
      row_idx <- sheet_row_index(df, as.integer(student_id))
      if (is.null(row_idx)) return(FALSE)

      df_idx <- row_idx - 1L
      df$team[df_idx] <- clean_team

      updated_row <- df[df_idx, , drop = FALSE]
      range_str <- paste0("students!A", row_idx, ":K", row_idx)
      googlesheets4::range_write(
        get_sheet_id(), updated_row, sheet = "students",
        range = range_str, col_names = FALSE
      )
      TRUE
    })
  }, error = function(e) {
    warning("[db.R] update_student_team: ", conditionMessage(e))
    FALSE
  })
}

#' Get stranded students — checked in but team has fewer than min_size checked in
#'
#' @param event_id Integer. The event ID.
#' @param min_size Integer. Minimum team size threshold.
#' @return A data.frame with columns: id, first_name, last_name, team,
#'   team_checked_in, team_registered.
get_stranded_students <- function(event_id, min_size = 3L) {
  tryCatch({
    df <- read_tab("students")
    if (nrow(df) == 0L) {
      return(data.frame(id = integer(0), first_name = character(0),
                        last_name = character(0), team = character(0),
                        team_checked_in = integer(0),
                        team_registered = integer(0)))
    }
    df$event_id   <- as.integer(df$event_id)
    df$id         <- as.integer(df$id)
    df$checked_in <- as.integer(df$checked_in)
    evt <- df[df$event_id == as.integer(event_id), , drop = FALSE]

    # Exclude students with no team
    evt <- evt[!is.na(evt$team) & evt$team != "", , drop = FALSE]
    if (nrow(evt) == 0L) {
      return(data.frame(id = integer(0), first_name = character(0),
                        last_name = character(0), team = character(0),
                        team_checked_in = integer(0),
                        team_registered = integer(0)))
    }

    # Compute per-team stats
    team_stats <- stats::aggregate(
      checked_in ~ team,
      data = evt,
      FUN = function(x) c(registered = length(x), checked_in = sum(x == 1L))
    )
    team_reg <- team_stats$checked_in[, "registered"]
    team_ci  <- team_stats$checked_in[, "checked_in"]
    ts_df <- data.frame(team = team_stats$team,
                        team_registered = as.integer(team_reg),
                        team_checked_in = as.integer(team_ci),
                        stringsAsFactors = FALSE)

    # Filter to small teams
    small_teams <- ts_df[ts_df$team_checked_in < as.integer(min_size), , drop = FALSE]
    if (nrow(small_teams) == 0L) {
      return(data.frame(id = integer(0), first_name = character(0),
                        last_name = character(0), team = character(0),
                        team_checked_in = integer(0),
                        team_registered = integer(0)))
    }

    # Get checked-in students from those small teams
    stranded <- evt[evt$checked_in == 1L &
                    evt$team %in% small_teams$team, , drop = FALSE]
    if (nrow(stranded) == 0L) {
      return(data.frame(id = integer(0), first_name = character(0),
                        last_name = character(0), team = character(0),
                        team_checked_in = integer(0),
                        team_registered = integer(0)))
    }

    result <- merge(
      stranded[, c("id", "first_name", "last_name", "team"), drop = FALSE],
      small_teams,
      by = "team",
      all.x = TRUE
    )
    result[order(result$team, result$last_name), , drop = FALSE]
  }, error = function(e) {
    warning("[db.R] get_stranded_students: ", conditionMessage(e))
    data.frame(id = integer(0), first_name = character(0),
               last_name = character(0), team = character(0),
               team_checked_in = integer(0), team_registered = integer(0))
  })
}

#' Dissolve a team — set team = "" for all members of a team in an event
#'
#' @param event_id Integer. The event ID.
#' @param team_name Character. The team name to dissolve.
#' @return Integer. Number of students updated.
dissolve_team <- function(event_id, team_name) {
  tryCatch({
    with_db_lock("database", function() {
      df <- read_tab("students")
      if (nrow(df) == 0L) return(0L)
      event_ids <- suppressWarnings(as.integer(df$event_id))
      member_indices <- which(
        event_ids == as.integer(event_id) &
          !is.na(df$team) & df$team == team_name
      )
      if (length(member_indices) == 0L) return(0L)

      df$team[member_indices] <- ""
      googlesheets4::sheet_write(
        df, ss = get_sheet_id(), sheet = "students"
      )
      as.integer(length(member_indices))
    })
  }, error = function(e) {
    warning("[db.R] dissolve_team: ", conditionMessage(e))
    0L
  })
}
