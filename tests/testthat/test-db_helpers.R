# =============================================================================
# Tests for R/db.R — pure helper functions (no Google Sheets required)
# =============================================================================

# -- get_sheet_id --------------------------------------------------------------

test_that("get_sheet_id returns the env var value when set", {
  withr::with_envvar(c(GOOGLE_SHEET_ID = "abc123xyz"), {
    expect_equal(get_sheet_id(), "abc123xyz")
  })
})

test_that("get_sheet_id errors when env var is empty", {
  withr::with_envvar(c(GOOGLE_SHEET_ID = ""), {
    expect_error(get_sheet_id(), "GOOGLE_SHEET_ID")
  })
})

test_that("get_sheet_id errors when env var is unset", {
  withr::with_envvar(c(GOOGLE_SHEET_ID = NA), {
    expect_error(get_sheet_id(), "GOOGLE_SHEET_ID")
  })
})

# -- sheet_row_index -----------------------------------------------------------

test_that("sheet_row_index finds correct 1-based sheet row", {
  df <- data.frame(id = c("1", "2", "3"), name = c("A", "B", "C"),
                   stringsAsFactors = FALSE)
  # id=1 is df row 1, sheet row 2 (header is row 1)
  expect_equal(sheet_row_index(df, 1), 2L)
  expect_equal(sheet_row_index(df, 2), 3L)
  expect_equal(sheet_row_index(df, 3), 4L)
})

test_that("sheet_row_index returns NULL for missing id", {
  df <- data.frame(id = c("1", "2"), name = c("A", "B"),
                   stringsAsFactors = FALSE)
  expect_null(sheet_row_index(df, 99))
})

test_that("sheet_row_index handles string vs integer comparison", {
  df <- data.frame(id = c("10", "20", "30"), stringsAsFactors = FALSE)
  expect_equal(sheet_row_index(df, "20"), 3L)
  expect_equal(sheet_row_index(df, 20), 3L)
})

test_that("sheet_row_index returns first match for duplicate ids", {
  df <- data.frame(id = c("1", "1", "2"), stringsAsFactors = FALSE)
  expect_equal(sheet_row_index(df, 1), 2L)
})

test_that("sheet_row_index handles empty data.frame", {
  df <- data.frame(id = character(0), stringsAsFactors = FALSE)
  expect_null(sheet_row_index(df, 1))
})
