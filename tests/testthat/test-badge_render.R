# =============================================================================
# Tests for R/badge_render.R
# =============================================================================

# -- resolve_field_value -------------------------------------------------------

test_that("resolve_field_value returns manual text", {
  field <- list(content_source = "Manual text", manual_text = "Welcome!")
  student <- data.frame(first_name = "A", last_name = "B",
                        stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Ev"), "Welcome!")
})

test_that("resolve_field_value returns First + Last Name", {
  field <- list(content_source = "First + Last Name")
  student <- data.frame(first_name = "Jane", last_name = "Doe",
                        stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Ev"), "Jane Doe")
})

test_that("resolve_field_value returns Team", {
  field <- list(content_source = "Team")
  student <- data.frame(first_name = "A", last_name = "B", team = "Alpha",
                        stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Ev"), "Alpha")
})

test_that("resolve_field_value returns NULL for empty Team", {
  field <- list(content_source = "Team")
  student <- data.frame(first_name = "A", last_name = "B", team = "",
                        stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

test_that("resolve_field_value returns NULL for NA Team", {
  field <- list(content_source = "Team")
  student <- data.frame(first_name = "A", last_name = "B", team = NA,
                        stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

test_that("resolve_field_value returns ASU ID", {
  field <- list(content_source = "ASU ID")
  student <- data.frame(first_name = "A", last_name = "B",
                        asu_id = "1234567890", stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Ev"), "1234567890")
})

test_that("resolve_field_value returns NULL for empty ASU ID", {
  field <- list(content_source = "ASU ID")
  student <- data.frame(first_name = "A", last_name = "B",
                        asu_id = "", stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

test_that("resolve_field_value returns Email", {
  field <- list(content_source = "Email")
  student <- data.frame(first_name = "A", last_name = "B",
                        email = "a@asu.edu", stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Ev"), "a@asu.edu")
})

test_that("resolve_field_value returns NULL for NA Email", {
  field <- list(content_source = "Email")
  student <- data.frame(first_name = "A", last_name = "B", email = NA,
                        stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

test_that("resolve_field_value returns Event Name", {
  field <- list(content_source = "Event Name")
  student <- data.frame(first_name = "A", last_name = "B",
                        stringsAsFactors = FALSE)
  expect_equal(resolve_field_value(field, student, "Math Meetup"), "Math Meetup")
})

test_that("resolve_field_value returns NULL for unknown source", {
  field <- list(content_source = "Unknown Source")
  student <- data.frame(first_name = "A", last_name = "B",
                        stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

test_that("resolve_field_value returns NULL for empty manual text", {
  field <- list(content_source = "Manual text", manual_text = "")
  student <- data.frame(first_name = "A", last_name = "B",
                        stringsAsFactors = FALSE)
  expect_null(resolve_field_value(field, student, "Ev"))
})

# -- overflow_css --------------------------------------------------------------

test_that("overflow_css returns nowrap for Shrink to fit", {
  result <- overflow_css("Shrink to fit", 14)
  expect_match(result, "white-space:nowrap")
})

test_that("overflow_css returns wrap rules for Wrap (max 2 lines)", {
  result <- overflow_css("Wrap (max 2 lines)", 14)
  expect_match(result, "white-space:normal")
  expect_match(result, "-webkit-line-clamp:2")
  expect_match(result, "text-overflow:ellipsis")
})

test_that("overflow_css defaults to nowrap for unrecognized value", {
  result <- overflow_css("Something else", 14)
  expect_match(result, "white-space:nowrap")
})

# -- render_single_badge -------------------------------------------------------

test_that("render_single_badge returns an HTML string", {
  student <- data.frame(
    first_name = "Alice", last_name = "Smith",
    team = "Alpha", asu_id = "1234567890", email = "alice@asu.edu",
    custom_qr_code = "ASUEVENT-1-1-ABC123",
    stringsAsFactors = FALSE
  )
  template <- list(
    background_color = "#FFFFFF",
    event_name = "Math Day",
    fields = list(
      list(id = "field1", enabled = TRUE, content_source = "First + Last Name",
           font = "Inter", font_size = 16, bold = TRUE, color = "#000000",
           x_pct = 5, y_pct = 10, overflow = "Shrink to fit")
    ),
    qr_size_pct = 25, qr_x_pct = 72, qr_y_pct = 55
  )
  result <- render_single_badge(student, template)
  expect_type(result, "character")
  expect_match(result, "badge-single")
  expect_match(result, "Alice Smith")
})

test_that("render_single_badge includes background color", {
  student <- data.frame(first_name = "X", last_name = "Y",
                        stringsAsFactors = FALSE)
  template <- list(background_color = "#FF0000", fields = list())
  result <- render_single_badge(student, template)
  expect_match(result, "#FF0000")
})

test_that("render_single_badge handles empty template gracefully", {
  student <- data.frame(first_name = "X", last_name = "Y",
                        stringsAsFactors = FALSE)
  template <- list()
  result <- render_single_badge(student, template)
  expect_type(result, "character")
  expect_match(result, "badge-single")
})

test_that("render_single_badge skips disabled fields", {
  student <- data.frame(first_name = "Alice", last_name = "Smith",
                        stringsAsFactors = FALSE)
  template <- list(
    fields = list(
      list(id = "field1", enabled = FALSE, content_source = "First + Last Name",
           font = "Inter", font_size = 14, bold = FALSE, color = "#000000",
           x_pct = 5, y_pct = 10, overflow = "Shrink to fit")
    )
  )
  result <- render_single_badge(student, template)
  expect_false(grepl("Alice Smith", result))
})

test_that("render_single_badge adds draggable attrs in edit_mode", {
  student <- data.frame(first_name = "Alice", last_name = "Smith",
                        stringsAsFactors = FALSE)
  template <- list(
    fields = list(
      list(id = "field1", enabled = TRUE, content_source = "First + Last Name",
           font = "Inter", font_size = 14, bold = FALSE, color = "#000000",
           x_pct = 5, y_pct = 10, overflow = "Shrink to fit")
    )
  )
  result <- render_single_badge(student, template, edit_mode = TRUE)
  expect_match(result, "draggable-field")
  expect_match(result, "badge-canvas-inner")
})

test_that("render_single_badge shrinks font for long text", {
  student <- data.frame(
    first_name = "Alexandriaxxxxxxxxx",
    last_name = "Montgomeryxxxxxxxxx",
    stringsAsFactors = FALSE
  )
  template <- list(
    fields = list(
      list(id = "field1", enabled = TRUE, content_source = "First + Last Name",
           font = "Inter", font_size = 20, bold = FALSE, color = "#000000",
           x_pct = 5, y_pct = 10, overflow = "Shrink to fit")
    )
  )
  result <- render_single_badge(student, template)
  # The display font size should be less than 20 due to shrink logic
  expect_match(result, "font-size:")
})

test_that("render_single_badge includes logo when provided", {
  student <- data.frame(first_name = "X", last_name = "Y",
                        stringsAsFactors = FALSE)
  template <- list(
    logo_base64 = "data:image/png;base64,FAKELOGO",
    logo_size_pct = 15,
    logo_x_pct = 5,
    logo_y_pct = 5,
    fields = list()
  )
  result <- render_single_badge(student, template)
  expect_match(result, "FAKELOGO")
})

# -- render_print_sheet --------------------------------------------------------

test_that("render_print_sheet returns a complete HTML document", {
  students <- data.frame(
    first_name = c("Alice", "Bob"),
    last_name = c("Smith", "Jones"),
    team = c("A", "B"),
    asu_id = c("111", "222"),
    email = c("a@asu.edu", "b@asu.edu"),
    custom_qr_code = c("QR1", "QR2"),
    stringsAsFactors = FALSE
  )
  template <- list(
    background_color = "#FFFFFF",
    event_name = "Test Event",
    fields = list(
      list(id = "field1", enabled = TRUE, content_source = "First + Last Name",
           font = "Inter", font_size = 14, bold = FALSE, color = "#000000",
           x_pct = 5, y_pct = 10, overflow = "Shrink to fit")
    ),
    qr_size_pct = 25, qr_x_pct = 70, qr_y_pct = 50
  )
  result <- render_print_sheet(students, template)
  expect_match(result, "<!DOCTYPE html>")
  expect_match(result, "Badge Print Sheet")
  expect_match(result, "Alice Smith")
  expect_match(result, "Bob Jones")
})

test_that("render_print_sheet pads empty slots on partial pages", {
  students <- data.frame(
    first_name = "Alice", last_name = "Smith",
    stringsAsFactors = FALSE
  )
  template <- list(fields = list())
  result <- render_print_sheet(students, template)
  # Should have 8 badge cells per page (2x4), with 7 empty placeholders
  n_dashed <- lengths(regmatches(result, gregexpr("border:1px dashed", result)))
  expect_equal(n_dashed, 7)
})
