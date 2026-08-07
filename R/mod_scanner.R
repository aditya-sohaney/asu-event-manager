# =============================================================================
# File: R/mod_scanner.R
# Purpose: Live check-in module with dual USB barcode scanner support.
#          Designed for full-screen laptop use at a registration table with
#          two HID keyboard-wedge scanners (P/N EY-H2 or equivalent).
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

# -- JavaScript: auto-submit scanner inputs on Enter, prevent dedup ----------
# Injected once via tags$script in the UI. The keypress handler fires
# Shiny.setInputValue with {priority:'event'} so that scanning the same
# barcode twice in a row is not suppressed by Shiny's deduplication.
SCANNER_JS <- "
$(document).on('keypress', '.scanner-input input', function(e) {
  if (e.which === 13) {
    e.preventDefault();
    var id = $(this).attr('id');
    var val = $(this).val();
    if (val.length > 0) {
      Shiny.setInputValue(id, val, {priority: 'event'});
      $(this).val('');
    }
  }
});
"

#' Scanner check-in module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the scanner check-in interface optimized
#'   for full-screen laptop use at a registration table.
mod_scanner_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Inject scanner JS
    shiny::tags$script(shiny::HTML(SCANNER_JS)),

    # -- No-event guard --------------------------------------------------------
    shiny::uiOutput(ns("no_event_guard")),

    # -- Stats bar -------------------------------------------------------------
    shiny::fluidRow(
      class = "mb-4",
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 4px solid ", ASU_MAROON, ";"),
        shiny::tags$div(class = "text-muted mb-1", style = "font-size:0.85rem;",
                        "Total Registered"),
        shiny::h2(shiny::textOutput(ns("stat_total"), inline = TRUE),
                  class = "mb-0", style = "font-size: 2.5rem; font-weight: 700;")
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 4px solid ", STATUS_SUCCESS, ";"),
        shiny::tags$div(class = "text-muted mb-1", style = "font-size:0.85rem;",
                        "Checked In"),
        shiny::h2(shiny::textOutput(ns("stat_checked_in"), inline = TRUE),
                  class = "mb-0",
                  style = paste0("font-size:2.5rem; font-weight:700; color:",
                                 STATUS_SUCCESS, ";"))
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 4px solid ", STATUS_WARNING, ";"),
        shiny::tags$div(class = "text-muted mb-1", style = "font-size:0.85rem;",
                        "Remaining"),
        shiny::h2(shiny::textOutput(ns("stat_remaining"), inline = TRUE),
                  class = "mb-0",
                  style = paste0("font-size:2.5rem; font-weight:700; color:",
                                 STATUS_WARNING, ";"))
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 4px solid ", STATUS_INFO, ";"),
        shiny::tags$div(class = "text-muted mb-1", style = "font-size:0.85rem;",
                        "Check-in Rate"),
        shiny::h2(shiny::textOutput(ns("stat_pct"), inline = TRUE),
                  class = "mb-0",
                  style = paste0("font-size:2.5rem; font-weight:700; color:",
                                 STATUS_INFO, ";"))
      ))
    ),

    # -- Scanner panels (side by side) -----------------------------------------
    shiny::div(
      class = "alert alert-info scanner-guidance mb-3",
      shiny::icon("circle-info", class = "me-2"),
      shiny::tags$strong("Scanner setup: "),
      "click the input assigned to this station before scanning. For two operators, open a separate browser window or device for each scanner so each one keeps its own keyboard focus."
    ),
    shiny::fluidRow(
      shiny::column(
        width = 6,
        shiny::div(
          class = "card p-4 scanner-panel",
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::h4(
              class = "mb-0",
              shiny::icon("barcode"), " Scanner 1"
            ),
            shiny::span(class = "badge bg-success", "Ready")
          ),
          shiny::div(
            class = "scanner-input mt-3",
            shiny::textInput(
              ns("scanner1_input"),
              label = shiny::tags$span(
                class = "visually-hidden", "Scanner 1 barcode or QR input"
              ),
              placeholder = "Click here, then scan...",
              width = "100%"
            )
          ),
          shiny::uiOutput(ns("scanner1_result"))
        )
      ),
      shiny::column(
        width = 6,
        shiny::div(
          class = "card p-4 scanner-panel",
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::h4(
              class = "mb-0",
              shiny::icon("barcode"), " Scanner 2"
            ),
            shiny::span(class = "badge bg-success", "Ready")
          ),
          shiny::div(
            class = "scanner-input mt-3",
            shiny::textInput(
              ns("scanner2_input"),
              label = shiny::tags$span(
                class = "visually-hidden", "Scanner 2 barcode or QR input"
              ),
              placeholder = "Click here, then scan...",
              width = "100%"
            )
          ),
          shiny::uiOutput(ns("scanner2_result"))
        )
      )
    ),

    # -- Manual check-in button ------------------------------------------------
    shiny::fluidRow(
      class = "mt-3",
      shiny::column(
        width = 12, class = "text-center",
        shiny::actionButton(
          ns("btn_manual_checkin"),
          label = shiny::tagList(shiny::icon("keyboard"), "Manual Check-in"),
          class = "btn btn-outline-secondary btn-lg"
        )
      )
    ),

    # -- Recent scans log ------------------------------------------------------
    shiny::fluidRow(
      class = "mt-4",
      shiny::column(
        width = 12,
        bslib::card(
          bslib::card_header("Recent Scans (last 20)"),
          bslib::card_body(
            DT::DTOutput(ns("recent_scans_table"))
          )
        )
      )
    )
  )
}

#' Scanner check-in module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal(NULL)` holding the currently active
#'   event row (one-row data.frame) or NULL.
#' @param data_version Shared reactive counter used to invalidate other modules
#'   after a successful database mutation.
#' @return NULL (invisible). Side effects only.
mod_scanner_server <- function(id, active_event, data_version = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # No-event guard
    # =========================================================================
    output$no_event_guard <- shiny::renderUI({
      if (is.null(active_event())) {
        shiny::div(
          class = "alert d-flex align-items-center mb-3",
          style = paste0(
            "background-color: ", ASU_LIGHT, "; ",
            "border-left: 4px solid ", STATUS_DANGER, ";"
          ),
          shiny::icon("exclamation-triangle", class = "me-2 text-danger"),
          shiny::tags$strong("No active event. "),
          "Go to the Events tab and open an event before scanning."
        )
      }
    })

    # =========================================================================
    # Auto-refreshing stats (every 5 seconds via invalidateLater)
    # =========================================================================
    stats <- shiny::reactive({
      shiny::invalidateLater(5000)
      scan_log_trigger()
      if (!is.null(data_version)) data_version()
      evt <- active_event()
      if (is.null(evt)) {
        return(list(total = 0L, checked_in = 0L, not_checked_in = 0L, pct = 0))
      }
      get_checkin_stats(event_id = evt$id)
    })

    output$stat_total      <- shiny::renderText(stats()$total)
    output$stat_checked_in <- shiny::renderText(stats()$checked_in)
    output$stat_remaining  <- shiny::renderText(stats()$not_checked_in)
    output$stat_pct <- shiny::renderText(paste0(stats()$pct, "%"))

    # =========================================================================
    # Scan processing — shared logic for both scanners
    # =========================================================================

    # Trigger to refresh the scan log table after each scan
    scan_log_trigger <- shiny::reactiveVal(0L)

    # Scanner result card reactiveVals (one per scanner panel)
    scanner1_card <- shiny::reactiveVal(NULL)
    scanner2_card <- shiny::reactiveVal(NULL)

    #' Build an HTML result card for a scan outcome
    #'
    #' @param result List returned by `checkin_student()`.
    #' @param scanner_num Integer. 1 or 2.
    #' @return A shiny.tag div.
    build_result_card <- function(result, scanner_num) {
      status <- result$status
      if (status == "success") {
        s <- result$student
        team_text <- if (!is.na(s$team[1]) && nchar(trimws(s$team[1])) > 0) {
          trimws(s$team[1])
        } else {
          ""
        }
        shiny::div(
          class = "scan-result scan-result-success",
          shiny::div(
            class = "d-flex align-items-center",
            shiny::icon("check-circle",
                        style = "font-size: 2.5rem; margin-right: 1rem;"),
            shiny::div(
              shiny::div(
                class = "scan-result-name",
                paste0(s$first_name[1], " ", s$last_name[1])
              ),
              if (nchar(team_text) > 0) {
                shiny::div(
                  style = "font-size: 1.1rem; font-weight: 600;",
                  team_text
                )
              },
              shiny::div(
                style = "font-size: 0.85rem; opacity: 0.8;",
                paste0("Checked in via Scanner ", scanner_num)
              )
            )
          )
        )
      } else if (status == "duplicate") {
        s <- result$student
        shiny::div(
          class = "scan-result scan-result-duplicate",
          shiny::div(
            class = "d-flex align-items-center",
            shiny::icon("exclamation-triangle",
                        style = "font-size: 2.5rem; margin-right: 1rem;"),
            shiny::div(
              shiny::div(
                style = "font-size: 1.3rem; font-weight: 700;",
                "Already Checked In"
              ),
              shiny::div(
                style = "font-size: 1.1rem;",
                paste0(s$first_name[1], " ", s$last_name[1])
              ),
              shiny::div(
                style = "font-size: 0.85rem; opacity: 0.8;",
                paste0("Originally checked in at ", s$checked_in_at[1])
              )
            )
          )
        )
      } else if (status == "not_found") {
        shiny::div(
          class = "scan-result scan-result-not-found",
          shiny::div(
            class = "d-flex align-items-center",
            shiny::icon("times-circle",
                        style = "font-size: 2.5rem; margin-right: 1rem;"),
            shiny::div(
              shiny::div(
                style = "font-size: 1.3rem; font-weight: 700;",
                "Student Not Found"
              ),
              shiny::div(
                style = "font-size: 0.95rem; font-family: monospace;",
                result$message
              )
            )
          )
        )
      } else {
        shiny::div(
          class = "scan-result scan-result-not-found",
          shiny::div(
            class = "d-flex align-items-center",
            shiny::icon("triangle-exclamation",
                        style = "font-size: 2.5rem; margin-right: 1rem;"),
            shiny::div(
              shiny::div(
                style = "font-size: 1.3rem; font-weight: 700;",
                "Check-in Error"
              ),
              shiny::div(
                style = "font-size: 0.95rem;",
                result$message
              )
            )
          )
        )
      }
    }

    #' Process a scan from either scanner
    #'
    #' @param scan_value Character. Raw scanner input.
    #' @param scanner_num Integer. 1 or 2.
    #' @param result_card The reactiveVal to write the result card into.
    #' @return NULL. Side effects: updates DB, writes result card, refreshes log.
    process_scan <- function(scan_value, scanner_num, result_card) {
      evt <- active_event()
      if (is.null(evt)) {
        shiny::showNotification(
          "No active event selected. Cannot process scan.",
          type = "error"
        )
        return()
      }

      result <- checkin_student(scan_value = scan_value, event_id = evt$id, scanner_number = scanner_num)
      result_card(build_result_card(result, scanner_num))
      scan_log_trigger(isolate(scan_log_trigger()) + 1L)
      if (!is.null(data_version)) {
        data_version(isolate(data_version()) + 1L)
      }

      # Auto-dismiss the result card after 4 seconds
      later::later(function() {
        result_card(NULL)
      }, delay = 4)
    }

    # =========================================================================
    # Scanner 1 observer
    # =========================================================================
    shiny::observeEvent(input$scanner1_input, {
      shiny::req(nchar(input$scanner1_input) > 0)
      process_scan(input$scanner1_input, 1L, scanner1_card)
      # Clear the input and refocus (belt-and-suspenders with the JS handler)
      shinyjs::reset("scanner1_input")
      shinyjs::runjs(paste0("$('#", ns("scanner1_input"), "').val('').focus();"))
    })

    # =========================================================================
    # Scanner 2 observer
    # =========================================================================
    shiny::observeEvent(input$scanner2_input, {
      shiny::req(nchar(input$scanner2_input) > 0)
      process_scan(input$scanner2_input, 2L, scanner2_card)
      shinyjs::reset("scanner2_input")
      shinyjs::runjs(paste0("$('#", ns("scanner2_input"), "').val('').focus();"))
    })

    # =========================================================================
    # Render scanner result cards
    # =========================================================================
    output$scanner1_result <- shiny::renderUI(scanner1_card())
    output$scanner2_result <- shiny::renderUI(scanner2_card())

    # =========================================================================
    # Recent scans log table
    # =========================================================================
    output$recent_scans_table <- DT::renderDT({
      scan_log_trigger()
      evt <- active_event()

      if (is.null(evt)) {
        empty <- data.frame(
          Time = character(0), Scanner = character(0),
          `Scan Value` = character(0), Student = character(0),
          Status = character(0),
          check.names = FALSE
        )
        return(DT::datatable(
          empty, escape = FALSE, rownames = FALSE,
          options = list(language = list(emptyTable = "No active event."))
        ))
      }

      log_df <- get_checkin_log(event_id = evt$id, limit = 20L)

      if (nrow(log_df) == 0L) {
        empty <- data.frame(
          Time = character(0), Scanner = character(0),
          `Scan Value` = character(0), Student = character(0),
          Status = character(0),
          check.names = FALSE
        )
        return(DT::datatable(
          empty, escape = FALSE, rownames = FALSE,
          options = list(language = list(emptyTable = "No scans yet. Start scanning!"))
        ))
      }

      # Determine status for each log row from the persisted result type.
      student_name <- ifelse(
        is.na(log_df$first_name) | log_df$first_name == "",
        "\u2014",
        paste0(log_df$first_name, " ", log_df$last_name)
      )
      status_badge <- vapply(log_df$match_type, function(match_type) {
        switch(
          as.character(match_type),
          "asu_id" = '<span class="badge bg-success">Checked In</span>',
          "qr_code" = '<span class="badge bg-success">Checked In</span>',
          "duplicate" = '<span class="badge bg-warning text-dark">Duplicate</span>',
          "not_found" = '<span class="badge bg-danger">Not Found</span>',
          '<span class="badge bg-secondary">Error</span>'
        )
      }, character(1))

      display <- data.frame(
        Time         = log_df$scanned_at,
        Scanner      = paste0("#", log_df$scanner_number),
        `Scan Value` = log_df$scan_value,
        Student      = student_name,
        Status       = status_badge,
        check.names  = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        escape    = c(1, 2, 3, 4),
        rownames  = FALSE,
        selection = "none",
        class     = "table table-sm table-striped",
        options   = list(
          pageLength = 20,
          dom        = "t",
          ordering   = FALSE
        )
      )
    })

    # =========================================================================
    # Manual check-in modal
    # =========================================================================
    shiny::observeEvent(input$btn_manual_checkin, {
      evt <- active_event()
      if (is.null(evt)) {
        shiny::showNotification("No active event selected.", type = "warning")
        return()
      }

      students <- get_students_for_event(event_id = evt$id)
      not_checked <- students[students$checked_in == 0L, , drop = FALSE]

      if (nrow(not_checked) == 0L) {
        shiny::showNotification(
          if (nrow(students) == 0L)
            "No students registered for this event."
          else
            "All students are already checked in!",
          type = "message"
        )
        return()
      }

      # Build choices: "Last, First (ASU ID)" = student_id
      choices <- stats::setNames(
        as.character(not_checked$id),
        paste0(
          not_checked$last_name, ", ", not_checked$first_name,
          ifelse(
            is.na(not_checked$asu_id) | not_checked$asu_id == "",
            "",
            paste0(" (", not_checked$asu_id, ")")
          ),
          ifelse(
            is.na(not_checked$team) | not_checked$team == "",
            "",
            paste0(" \u2014 ", not_checked$team)
          )
        )
      )

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(
          shiny::icon("keyboard"), "Manual Check-in"
        ),
        size = "m",
        easyClose = TRUE,

        shiny::tags$p("Select a student to check in manually:"),

        shiny::selectizeInput(
          ns("manual_student_id"),
          label = "Search by name",
          choices  = choices,
          selected = NULL,
          options  = list(placeholder = "Type to search..."),
          width    = "100%"
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_manual_confirm"), "Check In",
            class = "btn btn-success",
            icon = shiny::icon("check")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_manual_confirm, {
      evt <- active_event()
      sid <- input$manual_student_id
      if (is.null(evt) || is.null(sid) || sid == "") {
        shiny::showNotification("Please select a student.", type = "warning")
        return()
      }

      student <- get_student(student_id = as.integer(sid))
      if (is.null(student)) {
        shiny::showNotification("Student not found.", type = "error")
        return()
      }

      # Use the student's asu_id or qr_code as scan_value for the log
      scan_val <- if (!is.na(student$asu_id) && nchar(student$asu_id) > 0) {
        student$asu_id
      } else {
        student$custom_qr_code
      }

      result <- checkin_student(scan_value = scan_val, event_id = evt$id, scanner_number = 0L)

      shiny::removeModal()
      scan_log_trigger(isolate(scan_log_trigger()) + 1L)
      if (!is.null(data_version)) {
        data_version(isolate(data_version()) + 1L)
      }

      if (result$status == "success") {
        shiny::showNotification(
          paste0("Checked in: ", student$first_name, " ", student$last_name),
          type = "message", duration = 3
        )
      } else if (result$status == "duplicate") {
        shiny::showNotification(
          paste0(student$first_name, " ", student$last_name,
                 " was already checked in."),
          type = "warning", duration = 3
        )
      } else {
        shiny::showNotification(result$message, type = "error")
      }
    })

  })
}
