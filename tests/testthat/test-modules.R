test_that("all module UIs render with namespaced controls", {
  uis <- list(
    mod_events_ui("events"), mod_students_ui("students"),
    mod_scanner_ui("scanner"), mod_teams_ui("teams"),
    mod_id_designer_ui("badges"), mod_reports_ui("reports")
  )
  html <- vapply(uis, function(ui) as.character(htmltools::tagList(ui)), character(1))
  expect_true(all(nzchar(html)))
  expect_match(html[3], "scanner-scanner1_input", fixed = TRUE)
  expect_match(html[5], "badges-print_stock", fixed = TRUE)
  expect_match(html[6], "reports-export_backup", fixed = TRUE)
})

test_that("all module servers initialize safely without an active event", {
  rlang::local_bindings(
    get_events = function(...) data.frame(),
    get_active_event = function(...) NULL,
    get_badge_template = function(...) NULL,
    .env = globalenv()
  )

  active_event <- shiny::reactiveVal(NULL)
  data_version <- shiny::reactiveVal(0L)

  expect_no_error(shiny::testServer(
    mod_events_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$events_table }
  ))
  expect_no_error(shiny::testServer(
    mod_students_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$students_table }
  ))
  expect_no_error(shiny::testServer(
    mod_scanner_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$recent_scans_table }
  ))
  expect_no_error(shiny::testServer(
    mod_teams_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$teams_content }
  ))
  expect_no_error(shiny::testServer(
    mod_id_designer_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$badge_preview }
  ))
  expect_no_error(shiny::testServer(
    mod_reports_server,
    args = list(active_event = active_event, data_version = data_version),
    { output$roster_table }
  ))
})
