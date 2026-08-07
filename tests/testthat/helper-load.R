project_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))

source(file.path(project_root, "R", "qr_utils.R"), local = globalenv())
source(file.path(project_root, "R", "db.R"), local = globalenv())
source(file.path(project_root, "R", "badge_render.R"), local = globalenv())
source(file.path(project_root, "R", "ui_theme.R"), local = globalenv())
source(file.path(project_root, "R", "mod_events.R"), local = globalenv())
source(file.path(project_root, "R", "mod_students.R"), local = globalenv())
source(file.path(project_root, "R", "mod_scanner.R"), local = globalenv())
source(file.path(project_root, "R", "mod_id_designer.R"), local = globalenv())
source(file.path(project_root, "R", "mod_teams.R"), local = globalenv())
source(file.path(project_root, "R", "mod_reports.R"), local = globalenv())

make_student_rows <- function() {
  data.frame(
    id = c("1", "2"), event_id = c("10", "10"),
    first_name = c("Ada", "Grace"), last_name = c("Lovelace", "Hopper"),
    asu_id = c("1200000001", "1200000002"),
    email = c("ada@asu.edu", "grace@asu.edu"),
    team = c("Team Alpha", "Team Beta"),
    custom_qr_code = c("ASUEVENT-10-1-ABC123", "ASUEVENT-10-2-DEF456"),
    checked_in = c("0", "0"), checked_in_at = c("", ""),
    created_at = c("2026-08-01 10:00:00", "2026-08-01 10:01:00"),
    stringsAsFactors = FALSE
  )
}

make_log_rows <- function() {
  data.frame(
    id = character(), event_id = character(), student_id = character(),
    scan_value = character(), match_type = character(),
    scanner_number = character(), scanned_at = character(),
    stringsAsFactors = FALSE
  )
}

mock_sheet_store <- function(students = make_student_rows(),
                             events = data.frame()) {
  state <- new.env(parent = emptyenv())
  state$tabs <- list(
    students = students,
    checkin_log = make_log_rows(),
    events = events,
    id_badge_templates = data.frame()
  )

  rlang::local_bindings(
    read_tab = function(sheet_name) state$tabs[[sheet_name]],
    get_sheet_id = function() "test-sheet",
    .env = globalenv(),
    .frame = parent.frame()
  )
  testthat::local_mocked_bindings(
    sheet_append = function(ss, data, sheet, ...) {
      existing <- state$tabs[[sheet]]
      state$tabs[[sheet]] <- if (nrow(existing) == 0L) data else rbind(existing, data)
      invisible(NULL)
    },
    range_write = function(ss, data, sheet, range, ...) {
      existing <- state$tabs[[sheet]]
      idx <- which(as.character(existing$id) == as.character(data$id[1]))
      stopifnot(length(idx) == 1L)
      existing[idx, names(data)] <- data[1, names(data), drop = FALSE]
      state$tabs[[sheet]] <- existing
      invisible(NULL)
    },
    sheet_write = function(data, ss, sheet, ...) {
      state$tabs[[sheet]] <- as.data.frame(data, stringsAsFactors = FALSE)
      invisible(NULL)
    },
    .package = "googlesheets4",
    .env = parent.frame()
  )
  state
}
