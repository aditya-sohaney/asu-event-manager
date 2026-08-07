badge_template <- function(stock = "avery_5395") {
  list(
    background_color = "#FFFFFF", event_name = "Audit Event",
    fields = list(list(
      id = "field1", enabled = TRUE, content_source = "First + Last Name",
      font = "Arial", font_size = 14, bold = TRUE, color = "#000000",
      x_pct = 5, y_pct = 10, overflow = "Shrink to fit"
    )),
    qr_size_pct = 25, qr_x_pct = 70, qr_y_pct = 55,
    print_stock = stock
  )
}

test_that("generated QR strings follow the scanner contract and are unique", {
  set.seed(42)
  values <- vapply(1:250, function(i) generate_qr_string(8L, i), character(1))
  expect_true(all(grepl("^ASUEVENT-8-[0-9]+-[A-Z0-9]{6}$", values)))
  expect_length(unique(values), 250L)
})

test_that("badges encode only each student's persisted QR token", {
  captured <- character()
  rlang::local_bindings(
    generate_qr_png_base64 = function(qr_string, size = 200L) {
      captured <<- c(captured, qr_string)
      "data:image/png;base64,TEST"
    },
    .env = globalenv()
  )

  students <- make_student_rows()
  html <- render_print_sheet(students, badge_template())
  expect_identical(captured, students$custom_qr_code)
  expect_false(any(grepl("first_name|last_name|asu_id", captured, fixed = FALSE)))
  expect_match(html, "Avery 5395 Badge Print Sheet", fixed = TRUE)
})

test_that("print sheets paginate to the selected physical stock", {
  students <- make_student_rows()[rep(1, 11), , drop = FALSE]
  students$id <- as.character(seq_len(nrow(students)))
  students$custom_qr_code <- paste0("ASUEVENT-10-", students$id, "-ABC123")
  rlang::local_bindings(
    generate_qr_png_base64 = function(qr_string, size = 200L) {
      "data:image/png;base64,TEST"
    },
    .env = globalenv()
  )

  avery_html <- render_print_sheet(students, badge_template("avery_5395"))
  ten_up_html <- render_print_sheet(students, badge_template("credit_card_10up"))

  expect_equal(lengths(regmatches(
    avery_html, gregexpr('<div class="print-page"', avery_html, fixed = TRUE)
  )), 2L)
  expect_equal(lengths(regmatches(
    ten_up_html, gregexpr('<div class="print-page"', ten_up_html, fixed = TRUE)
  )), 2L)
  expect_match(avery_html, "height:224px", fixed = TRUE)
  expect_match(ten_up_html, "height:204px", fixed = TRUE)
})

test_that("badge text is HTML escaped", {
  student <- make_student_rows()[1, , drop = FALSE]
  student$first_name <- '<script>alert("x")</script>'
  rlang::local_bindings(
    generate_qr_png_base64 = function(qr_string, size = 200L) "",
    .env = globalenv()
  )
  html <- render_single_badge(student, badge_template())
  expect_false(grepl("<script>", html, fixed = TRUE))
  expect_match(html, "&lt;script&gt;", fixed = TRUE)
})

test_that("legacy templates with an empty serialized logo still render", {
  student <- make_student_rows()[1, , drop = FALSE]
  template <- badge_template()
  template$logo_base64 <- list()
  rlang::local_bindings(
    generate_qr_png_base64 = function(qr_string, size = 200L) "",
    .env = globalenv()
  )
  expect_no_warning(html <- render_single_badge(student, template))
  expect_match(html, "Ada Lovelace", fixed = TRUE)
  expect_false(grepl("Badge render error", html, fixed = TRUE))
})

test_that("tampered template style values cannot inject HTML attributes", {
  student <- make_student_rows()[1, , drop = FALSE]
  template <- badge_template()
  template$background_color <- '#fff" onmouseover="alert(1)'
  template$logo_base64 <- 'x" onerror="alert(1)'
  template$fields[[1]]$font <- 'Arial" onclick="alert(1)'
  template$fields[[1]]$color <- '#000" onfocus="alert(1)'
  template$fields[[1]]$id <- 'x" onclick="alert(1)'
  rlang::local_bindings(
    generate_qr_png_base64 = function(qr_string, size = 200L) "",
    .env = globalenv()
  )

  html <- render_single_badge(student, template, edit_mode = TRUE)
  expect_false(grepl(" onmouseover=| onerror=| onclick=| onfocus=", html))
  expect_match(html, "background-color:#FFFFFF", fixed = TRUE)
})
