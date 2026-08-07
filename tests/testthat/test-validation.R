test_that("email and form validation reject malformed records", {
  expect_true(valid_email_address("student@asu.edu"))
  expect_true(valid_email_address(""))
  expect_false(valid_email_address("not-an-email"))
  expect_false(valid_email_address("a b@asu.edu"))

  rlang::local_bindings(
    asu_id_exists = function(...) FALSE,
    .env = globalenv()
  )
  expect_null(validate_student_values(
    "Ada", "Lovelace", "1200000001", "ada@asu.edu", "Team Alpha", event_id = 10L
  ))
  expect_match(validate_student_values(
    "", "Lovelace", "", "", "", event_id = 10L
  ), "required", ignore.case = TRUE)
  expect_match(validate_student_values(
    "Ada", "Lovelace", "", "invalid", "", event_id = 10L
  ), "valid email", ignore.case = TRUE)
})

test_that("duplicate ASU IDs are rejected within an event", {
  rlang::local_bindings(
    asu_id_exists = function(...) TRUE,
    .env = globalenv()
  )
  error <- validate_student_values(
    "Ada", "Lovelace", "1200000001", "", "", event_id = 10L
  )
  expect_match(error, "already registered", ignore.case = TRUE)
})

test_that("logo upload validation accepts image signatures and rejects HTML", {
  png_path <- tempfile(fileext = ".png")
  writeBin(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)), png_path)
  on.exit(unlink(png_path), add = TRUE)
  good <- validate_logo_upload(data.frame(
    name = "logo.png", size = file.info(png_path)$size,
    type = "image/png", datapath = png_path, stringsAsFactors = FALSE
  ))
  expect_true(good$valid)
  expect_identical(good$mime, "image/png")

  bad_path <- tempfile(fileext = ".png")
  writeBin(charToRaw("<html>not an image</html>"), bad_path)
  on.exit(unlink(bad_path), add = TRUE)
  bad <- validate_logo_upload(data.frame(
    name = "logo.png", size = file.info(bad_path)$size,
    type = "image/png", datapath = bad_path, stringsAsFactors = FALSE
  ))
  expect_false(bad$valid)
})

test_that("CSV imports handle empty, missing, duplicate, and invalid rows", {
  state <- mock_sheet_store()

  empty <- data.frame(first_name = character(), last_name = character())
  empty_result <- import_students_csv(event_id = 10L, df = empty)
  expect_identical(empty_result, list(imported = 0L, skipped = 0L))

  wrong_columns <- data.frame(name = "Ada")
  expect_warning(
    wrong_result <- import_students_csv(event_id = 10L, df = wrong_columns),
    "missing required columns"
  )
  expect_identical(wrong_result, list(imported = 0L, skipped = 1L))

  mixed <- data.frame(
    first_name = c("Katherine", "Duplicate", "", "Invalid"),
    last_name = c("Johnson", "Person", "Missing", "Email"),
    asu_id = c("1200000099", "1200000001", "1200000098", "1200000097"),
    email = c("kjohnson@asu.edu", "dup@asu.edu", "missing@asu.edu", "bad-email"),
    team = c("Team Gamma", "Team Alpha", "Team Gamma", "Team Gamma"),
    stringsAsFactors = FALSE
  )
  result <- suppressWarnings(import_students_csv(event_id = 10L, df = mixed))
  expect_identical(result, list(imported = 1L, skipped = 3L))
  expect_equal(nrow(state$tabs$students), 3L)
  expect_identical(tail(state$tabs$students$asu_id, 1), "1200000099")
  expect_match(tail(state$tabs$students$custom_qr_code, 1),
               "^ASUEVENT-10-3-[A-Z0-9]{6}$")
})
