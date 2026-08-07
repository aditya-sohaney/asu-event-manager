test_that("check-in records ASU ID, QR, duplicate, and miss outcomes correctly", {
  state <- mock_sheet_store()

  asu_result <- checkin_student(
    scan_value = "1200000001", event_id = 10L, scanner_number = 1L
  )
  expect_identical(asu_result$status, "success")
  expect_identical(asu_result$match_field, "asu_id")
  expect_identical(state$tabs$students$checked_in[1], "1")
  expect_identical(state$tabs$checkin_log$match_type[1], "asu_id")

  duplicate_result <- checkin_student(
    scan_value = "1200000001", event_id = 10L, scanner_number = 2L
  )
  expect_identical(duplicate_result$status, "duplicate")
  expect_identical(state$tabs$checkin_log$match_type[2], "duplicate")

  qr_result <- checkin_student(
    scan_value = "ASUEVENT-10-2-DEF456", event_id = 10L, scanner_number = 2L
  )
  expect_identical(qr_result$status, "success")
  expect_identical(qr_result$match_field, "qr_code")
  expect_identical(state$tabs$checkin_log$match_type[3], "qr_code")

  miss_result <- checkin_student(
    scan_value = "DOES-NOT-EXIST", event_id = 10L, scanner_number = 1L
  )
  expect_identical(miss_result$status, "not_found")
  expect_identical(state$tabs$checkin_log$match_type[4], "not_found")
  expect_identical(state$tabs$checkin_log$student_id[4], "")
})

test_that("timeline excludes duplicates and failed scans", {
  state <- mock_sheet_store()
  state$tabs$checkin_log <- data.frame(
    id = as.character(1:4), event_id = rep("10", 4),
    student_id = c("1", "1", "2", ""),
    scan_value = c("1200000001", "1200000001", "ASUEVENT-10-2-DEF456", "BAD"),
    match_type = c("asu_id", "duplicate", "qr_code", "not_found"),
    scanner_number = c("1", "1", "2", "2"),
    scanned_at = c("2026-08-07 09:01:00", "2026-08-07 09:02:00",
                   "2026-08-07 09:16:00", "2026-08-07 09:17:00"),
    stringsAsFactors = FALSE
  )

  timeline <- get_checkin_timeline(event_id = 10L)
  expect_equal(nrow(timeline), 2L)
  expect_equal(tail(timeline$cumulative_count, 1), 2L)
})

test_that("persistent active event has exactly one selected row", {
  events <- data.frame(
    id = c("1", "2"), name = c("First", "Second"),
    description = c("", ""), event_date = c("", ""), location = c("", ""),
    is_active = c("1", "0"), created_at = c("2026-01-01", "2026-01-02"),
    stringsAsFactors = FALSE
  )
  state <- mock_sheet_store(events = events)

  expect_true(set_active_event(event_id = 2L))
  expect_equal(sum(as.integer(state$tabs$events$is_active)), 1L)
  expect_identical(get_active_event()$name[1], "Second")
})
