# =============================================================================
# Tests for R/qr_utils.R
# =============================================================================

# -- generate_qr_string --------------------------------------------------------

test_that("generate_qr_string returns expected format", {
  result <- generate_qr_string(3, 142)
  expect_match(result, "^ASUEVENT-3-142-[A-Z0-9]{6}$")
})

test_that("generate_qr_string encodes event_id and student_id", {
  result <- generate_qr_string(10, 55)
  expect_match(result, "^ASUEVENT-10-55-")
})

test_that("generate_qr_string produces unique random suffixes", {
  set.seed(NULL)
  results <- replicate(50, generate_qr_string(1, 1))
  # With 36^6 possibilities, 50 draws should be distinct
  expect_gt(length(unique(results)), 1)
})

test_that("generate_qr_string handles single-digit ids", {
  result <- generate_qr_string(1, 1)
  expect_match(result, "^ASUEVENT-1-1-[A-Z0-9]{6}$")
})

test_that("generate_qr_string handles large ids", {
  result <- generate_qr_string(9999, 99999)
  expect_match(result, "^ASUEVENT-9999-99999-[A-Z0-9]{6}$")
})

# -- generate_qr_png_base64 ---------------------------------------------------

test_that("generate_qr_png_base64 returns a data URI", {
  result <- generate_qr_png_base64("HELLO")
  expect_match(result, "^data:image/png;base64,")
})

test_that("generate_qr_png_base64 returns non-empty base64 payload", {
  result <- generate_qr_png_base64("TEST-STRING")
  payload <- sub("^data:image/png;base64,", "", result)
  expect_gt(nchar(payload), 100)
})

test_that("generate_qr_png_base64 respects custom size", {
  small <- generate_qr_png_base64("X", size = 50L)
  large <- generate_qr_png_base64("X", size = 500L)
  # Larger image should produce a larger base64 string
  expect_gt(nchar(large), nchar(small))
})

test_that("generate_qr_png_base64 returns empty string on error", {
  # Pass something that should cause qr_code to fail
  result <- generate_qr_png_base64(NULL)
  expect_equal(result, "")
})

# -- generate_student_qr ------------------------------------------------------

test_that("generate_student_qr returns list with qr_string and qr_base64", {
  result <- generate_student_qr(1, 2)
  expect_type(result, "list")
  expect_named(result, c("qr_string", "qr_base64"))
  expect_match(result$qr_string, "^ASUEVENT-1-2-")
  expect_match(result$qr_base64, "^data:image/png;base64,")
})

test_that("generate_student_qr reuses existing qr_string", {
  result <- generate_student_qr(1, 2, qr_string = "EXISTING-QR-CODE")
  expect_equal(result$qr_string, "EXISTING-QR-CODE")
  expect_match(result$qr_base64, "^data:image/png;base64,")
})

test_that("generate_student_qr uses field_values as JSON when provided", {
  fv <- list(f1 = "Alice Smith", f2 = "Team A")
  result <- generate_student_qr(1, 2, field_values = fv)
  parsed <- jsonlite::fromJSON(result$qr_string)
  expect_equal(parsed$f1, "Alice Smith")
  expect_equal(parsed$f2, "Team A")
})

test_that("generate_student_qr ignores empty qr_string and generates new one", {
  result <- generate_student_qr(5, 10, qr_string = "")
  expect_match(result$qr_string, "^ASUEVENT-5-10-")
})

test_that("generate_student_qr ignores NA qr_string and generates new one", {
  result <- generate_student_qr(5, 10, qr_string = NA)
  expect_match(result$qr_string, "^ASUEVENT-5-10-")
})

test_that("generate_student_qr field_values takes priority over qr_string", {
  fv <- list(name = "Bob")
  result <- generate_student_qr(1, 1, qr_string = "OLD", field_values = fv)
  parsed <- jsonlite::fromJSON(result$qr_string)
  expect_equal(parsed$name, "Bob")
})
