# =============================================================================
# File: R/mod_students.R
# Purpose: Student management module — register, edit, delete, import CSV,
#          export (Excel / CSV), view QR codes for the active event.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Students module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the student management interface.
mod_students_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # -- "No active event" guard -----------------------------------------------
    shiny::uiOutput(ns("no_event_guard")),

    # -- Header: title + count badge + action buttons --------------------------
    bslib::card(
      class = "mb-3",
      bslib::card_body(
        class = "d-flex justify-content-between align-items-center py-2",
        shiny::div(
          shiny::h4("Student Roster", class = "mb-0 d-inline"),
          shiny::span(
            class = "badge ms-2",
            style = paste0("background-color: ", ASU_MAROON, ";"),
            shiny::textOutput(ns("student_count"), inline = TRUE)
          )
        ),
        shiny::div(
          shiny::actionButton(
            ns("btn_add_student"),
            label = shiny::tagList(shiny::icon("user-plus"), "Add Student"),
            class = "btn btn-primary me-2"
          ),
          shiny::actionButton(
            ns("btn_import_csv"),
            label = shiny::tagList(shiny::icon("file-csv"), "Import CSV"),
            class = "btn btn-outline-primary me-2"
          ),
          shiny::div(
            class = "btn-group me-2",
            shiny::downloadButton(
              ns("btn_export_xlsx"),
              label = shiny::tagList(shiny::icon("file-excel"), "Excel"),
              class = "btn btn-outline-success"
            ),
            shiny::downloadButton(
              ns("btn_export_csv"),
              label = shiny::tagList(shiny::icon("file-csv"), "CSV"),
              class = "btn btn-outline-secondary"
            )
          )
        )
      )
    ),

    # -- Students datatable ----------------------------------------------------
    bslib::card(
      bslib::card_body(
        DT::DTOutput(ns("students_table"))
      )
    )
  )
}

#' Validate student form values before a write
#'
#' @param first Character. First name.
#' @param last Character. Last name.
#' @param asu Character. Optional ASU ID.
#' @param email Character. Optional email.
#' @param team Character. Optional team.
#' @param event_id Integer or NULL for duplicate checking.
#' @param exclude_student_id Integer or NULL for edit validation.
#' @return NULL when valid, otherwise a user-facing error message.
validate_student_values <- function(first, last, asu, email, team,
                                    event_id = NULL,
                                    exclude_student_id = NULL) {
  values <- lapply(list(first, last, asu, email, team), function(value) {
    if (is.null(value) || is.na(value)) "" else trimws(as.character(value))
  })
  first <- values[[1]]
  last <- values[[2]]
  asu <- values[[3]]
  email <- values[[4]]
  team <- values[[5]]

  if (!nzchar(first) || !nzchar(last)) {
    return("First name and last name are required.")
  }
  if (nchar(first) > 100L || nchar(last) > 100L) {
    return("Names must be 100 characters or fewer.")
  }
  if (nchar(asu) > 100L) return("ASU ID must be 100 characters or fewer.")
  if (nchar(email) > 254L || !valid_email_address(email)) {
    return("Enter a valid email address.")
  }
  if (nchar(team) > 100L) return("Team must be 100 characters or fewer.")

  if (!is.null(event_id) && nzchar(asu) && asu_id_exists(
    event_id = event_id, asu_id = asu,
    exclude_student_id = exclude_student_id
  )) {
    return("That ASU ID is already registered for this event.")
  }
  NULL
}

#' Students module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal(NULL)` holding the currently active
#'   event row (one-row data.frame) or NULL.
#' @param data_version Shared reactive counter used to invalidate module caches.
#' @return NULL (invisible). Side effects only.
mod_students_server <- function(id, active_event, data_version = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # Refresh trigger & student data reactive
    # =========================================================================
    refresh_trigger <- shiny::reactiveVal(0L)

    refresh <- function() {
      refresh_trigger(isolate(refresh_trigger()) + 1L)
      if (!is.null(data_version)) {
        data_version(isolate(data_version()) + 1L)
      }
    }

    students_data <- shiny::reactive({
      refresh_trigger()
      if (!is.null(data_version)) data_version()
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      get_students_for_event(event_id = evt$id)
    })

    #' Validate student form values before a write
    #'
    #' @param first Character. First name.
    #' @param last Character. Last name.
    #' @param asu Character. Optional ASU ID.
    #' @param email Character. Optional email.
    #' @param team Character. Optional team.
    #' @param exclude_student_id Integer or NULL for edit validation.
    #' @return NULL when valid, otherwise a user-facing error message.
    validate_student_form <- function(first, last, asu, email, team,
                                      exclude_student_id = NULL) {
      evt <- active_event()
      validate_student_values(
        first, last, asu, email, team,
        event_id = if (is.null(evt)) NULL else evt$id,
        exclude_student_id = exclude_student_id
      )
    }

    # =========================================================================
    # No-event guard
    # =========================================================================
    output$no_event_guard <- shiny::renderUI({
      if (is.null(active_event())) {
        shiny::div(
          class = "alert d-flex align-items-center mb-3",
          style = paste0(
            "background-color: ", ASU_LIGHT, "; ",
            "border-left: 4px solid ", ASU_GRAY, ";"
          ),
          shiny::icon("info-circle", class = "me-2 text-muted"),
          "Select an active event on the Events tab before managing students."
        )
      }
    })

    # =========================================================================
    # Student count badge
    # =========================================================================
    output$student_count <- shiny::renderText({
      df <- students_data()
      n <- nrow(df)
      paste0(n, " student", if (n != 1L) "s" else "")
    })

    # =========================================================================
    # DT action-button helper (same pattern as mod_events)
    # =========================================================================
    make_btn <- function(input_id, row_id, label, icon_name,
                         btn_class = "btn-sm btn-outline-secondary") {
      paste0(
        '<button class="btn ', btn_class, ' me-1" ',
        'onclick="Shiny.setInputValue(\'', input_id, '\', ',
        row_id, ', {priority: \'event\'})">',
        '<i class="fa fa-', icon_name, '"></i> ', label,
        '</button>'
      )
    }

    # =========================================================================
    # Students datatable
    # =========================================================================
    output$students_table <- DT::renderDT({
      df <- students_data()

      if (nrow(df) == 0L) {
        empty <- data.frame(
          `First Name` = character(0), `Last Name` = character(0),
          `ASU ID` = character(0), Team = character(0),
          Email = character(0), QR = character(0),
          `Checked In` = character(0), `Check-in Time` = character(0),
          Actions = character(0),
          check.names = FALSE
        )
        return(DT::datatable(
          empty, escape = FALSE, rownames = FALSE,
          options = list(language = list(
            emptyTable = if (is.null(active_event()))
              "No active event selected."
            else
              "No students registered. Click \"Add Student\" or \"Import CSV\"."
          ))
        ))
      }

      # Build display columns
      display <- data.frame(
        `First Name` = df$first_name,
        `Last Name`  = df$last_name,
        `ASU ID`     = ifelse(
          is.na(df$asu_id) | df$asu_id == "", "\u2014", df$asu_id
        ),
        Team = ifelse(
          is.na(df$team) | df$team == "", "\u2014", df$team
        ),
        Email = ifelse(
          is.na(df$email) | df$email == "", "\u2014", df$email
        ),
        QR = vapply(df$id, function(sid) {
          make_btn(ns("btn_show_qr"), sid, "", "qrcode",
                   "btn-sm btn-outline-dark")
        }, character(1)),
        `Checked In` = ifelse(
          df$checked_in == 1L,
          '<span class="badge bg-success">Yes</span>',
          '<span class="badge bg-secondary">No</span>'
        ),
        `Check-in Time` = ifelse(
          is.na(df$checked_in_at) | df$checked_in_at == "",
          "\u2014",
          df$checked_in_at
        ),
        Actions = vapply(df$id, function(sid) {
          paste0(
            make_btn(ns("btn_edit_student"), sid, "Edit", "pencil",
                     "btn-sm btn-outline-secondary"),
            make_btn(ns("btn_delete_student"), sid, "Delete", "trash",
                     "btn-sm btn-outline-danger")
          )
        }, character(1)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        escape    = c(1, 2, 3, 4, 5, 8),
        rownames  = FALSE,
        selection = "none",
        filter    = "top",
        class     = "table table-striped table-hover",
        options   = list(
          pageLength = 25,
          dom        = "lftipr",
          ordering   = TRUE,
          columnDefs = list(
            list(orderable = FALSE, targets = c(5, 8)),
            list(className = "dt-center", targets = c(5, 6))
          )
        )
      )
    })

    # =========================================================================
    # Show QR code popup
    # =========================================================================
    shiny::observeEvent(input$btn_show_qr, {
      student <- get_student(student_id = input$btn_show_qr)
      if (is.null(student)) {
        shiny::showNotification("Student not found.", type = "error")
        return()
      }

      evt <- active_event()
      qr <- generate_student_qr(
        event_id   = evt$id,
        student_id = student$id,
        qr_string  = student$custom_qr_code
      )

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(
          shiny::icon("qrcode"),
          paste0(student$first_name, " ", student$last_name, " — QR Code")
        ),
        size = "m",
        easyClose = TRUE,

        shiny::div(
          class = "text-center",
          if (nchar(qr$qr_base64) > 0) {
            shiny::tags$img(
              src = qr$qr_base64,
              alt = "QR Code",
              style = "width: 250px; height: 250px; image-rendering: pixelated;"
            )
          } else {
            shiny::tags$p(class = "text-danger", "Failed to generate QR image.")
          },
          shiny::tags$p(
            class = "mt-3 text-muted",
            style = "font-family: monospace; font-size: 0.9rem;",
            qr$qr_string
          )
        ),

        footer = shiny::modalButton("Close")
      ))
    })

    # =========================================================================
    # Add student — modal + handler
    # =========================================================================
    shiny::observeEvent(input$btn_add_student, {
      if (is.null(active_event())) {
        shiny::showNotification(
          "Select an active event first.", type = "warning"
        )
        return()
      }

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("user-plus"), "Add Student"),
        size = "m",
        easyClose = TRUE,

        shiny::textInput(ns("add_first_name"), "First Name *"),
        shiny::textInput(ns("add_last_name"),  "Last Name *"),
        shiny::textInput(
          ns("add_asu_id"), "ASU ID",
          placeholder = "Barcode value on student's university ID"
        ),
        shiny::textInput(ns("add_email"), "Email"),
        shiny::textInput(ns("add_team"),  "Team"),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_add_confirm"), "Add Student",
            class = "btn btn-primary", icon = shiny::icon("check")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_add_confirm, {
      evt <- active_event()
      if (is.null(evt)) return()

      first <- trimws(input$add_first_name)
      last  <- trimws(input$add_last_name)

      if (nchar(first) == 0L || nchar(last) == 0L) {
        shiny::showNotification(
          "First name and last name are required.", type = "error"
        )
        return()
      }

      asu   <- trimws(input$add_asu_id)
      email <- trimws(input$add_email)
      team  <- trimws(input$add_team)

      validation_error <- validate_student_form(first, last, asu, email, team)
      if (!is.null(validation_error)) {
        shiny::showNotification(validation_error, type = "error")
        return()
      }

      new_id <- create_student(
        event_id = evt$id, first_name = first, last_name = last,
        asu_id = if (nchar(asu)   > 0) asu   else NULL,
        email  = if (nchar(email) > 0) email else NULL,
        team   = if (nchar(team)  > 0) team  else NULL
      )

      if (is.null(new_id)) {
        shiny::showNotification("Failed to add student.", type = "error")
        return()
      }

      shiny::removeModal()
      refresh()
      shiny::showNotification(
        paste0(first, " ", last, " added."),
        type = "message", duration = 3
      )
    })

    # =========================================================================
    # Edit student — modal + handler
    # =========================================================================
    editing_student_id <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_edit_student, {
      student <- get_student(student_id = input$btn_edit_student)
      if (is.null(student)) {
        shiny::showNotification("Student not found.", type = "error")
        return()
      }
      editing_student_id(student$id)

      na_to_empty <- function(x) if (is.na(x)) "" else x

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("pencil"), "Edit Student"),
        size = "m",
        easyClose = TRUE,

        shiny::textInput(
          ns("edit_first_name"), "First Name *", value = student$first_name
        ),
        shiny::textInput(
          ns("edit_last_name"), "Last Name *", value = student$last_name
        ),
        shiny::textInput(
          ns("edit_asu_id"), "ASU ID",
          value = na_to_empty(student$asu_id)
        ),
        shiny::textInput(
          ns("edit_email"), "Email",
          value = na_to_empty(student$email)
        ),
        shiny::textInput(
          ns("edit_team"), "Team",
          value = na_to_empty(student$team)
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_edit_confirm"), "Save Changes",
            class = "btn btn-primary", icon = shiny::icon("save")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_edit_confirm, {
      sid <- editing_student_id()
      if (is.null(sid)) return()

      first <- trimws(input$edit_first_name)
      last  <- trimws(input$edit_last_name)

      if (nchar(first) == 0L || nchar(last) == 0L) {
        shiny::showNotification(
          "First name and last name are required.", type = "error"
        )
        return()
      }

      asu   <- trimws(input$edit_asu_id)
      email <- trimws(input$edit_email)
      team  <- trimws(input$edit_team)

      validation_error <- validate_student_form(
        first, last, asu, email, team, exclude_student_id = sid
      )
      if (!is.null(validation_error)) {
        shiny::showNotification(validation_error, type = "error")
        return()
      }

      ok <- update_student(
        student_id = sid, first_name = first, last_name = last,
        asu_id = if (nchar(asu)   > 0) asu   else NULL,
        email  = if (nchar(email) > 0) email else NULL,
        team   = if (nchar(team)  > 0) team  else NULL
      )

      if (!ok) {
        shiny::showNotification("Failed to update student.", type = "error")
        return()
      }

      shiny::removeModal()
      editing_student_id(NULL)
      refresh()
      shiny::showNotification(
        paste0(first, " ", last, " updated."),
        type = "message", duration = 3
      )
    })

    # =========================================================================
    # Delete student — confirmation modal + handler
    # =========================================================================
    deleting_student <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_delete_student, {
      student <- get_student(student_id = input$btn_delete_student)
      if (is.null(student)) {
        shiny::showNotification("Student not found.", type = "error")
        return()
      }
      deleting_student(student)

      checked_in_warning <- if (student$checked_in == 1L) {
        shiny::tags$p(
          class = "text-warning fw-bold",
          shiny::icon("exclamation-triangle"),
          " This student is already checked in. Their check-in log will also be deleted."
        )
      }

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(
          shiny::icon("trash", class = "text-danger"), "Delete Student"
        ),
        size = "m",
        easyClose = TRUE,

        shiny::tags$p(
          "Are you sure you want to delete ",
          shiny::tags$strong(
            paste0(student$first_name, " ", student$last_name)
          ), "?"
        ),
        checked_in_warning,

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_delete_confirm"), "Delete",
            class = "btn btn-danger", icon = shiny::icon("trash")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_delete_confirm, {
      student <- deleting_student()
      if (is.null(student)) return()

      ok <- delete_student(student_id = student$id)
      if (!ok) {
        shiny::showNotification("Failed to delete student.", type = "error")
        return()
      }

      shiny::removeModal()
      deleting_student(NULL)
      refresh()
      shiny::showNotification(
        paste0(student$first_name, " ", student$last_name, " deleted."),
        type = "warning", duration = 3
      )
    })

    # =========================================================================
    # CSV Import — modal with template download, file upload, preview, confirm
    # =========================================================================
    csv_preview_data <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_import_csv, {
      if (is.null(active_event())) {
        shiny::showNotification(
          "Select an active event first.", type = "warning"
        )
        return()
      }
      csv_preview_data(NULL)

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("file-csv"), "Import Students from CSV"),
        size = "l",
        easyClose = TRUE,

        shiny::tags$p(
          "Upload a CSV with columns: ",
          shiny::tags$code("first_name"), ", ",
          shiny::tags$code("last_name"), " (required), ",
          shiny::tags$code("asu_id"), ", ",
          shiny::tags$code("email"), ", ",
          shiny::tags$code("team"), " (optional)."
        ),

        shiny::div(
          class = "d-flex align-items-center gap-3 mb-3",
          shiny::downloadButton(
            ns("btn_download_template"),
            label = shiny::tagList(shiny::icon("download"), "Download CSV Template"),
            class = "btn btn-outline-secondary"
          )
        ),

        shiny::fileInput(
          ns("csv_file"), "Choose CSV File",
          accept = c("text/csv", "text/comma-separated-values", ".csv"),
          width = "100%"
        ),

        shiny::uiOutput(ns("csv_preview_ui")),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_import_confirm"), "Import Students",
            class = "btn btn-primary", icon = shiny::icon("upload")
          )
        )
      ))
    })

    # Download CSV template
    output$btn_download_template <- shiny::downloadHandler(
      filename = function() "student_import_template.csv",
      content = function(file) {
        template <- data.frame(
          first_name = c("Jane", "John"),
          last_name  = c("Doe", "Smith"),
          asu_id     = c("1234567890", "0987654321"),
          email      = c("jdoe@asu.edu", "jsmith@asu.edu"),
          team       = c("Team Alpha", "Team Beta"),
          stringsAsFactors = FALSE
        )
        readr::write_csv(template, file)
      }
    )

    # Parse uploaded CSV and show preview
    shiny::observeEvent(input$csv_file, {
      shiny::req(input$csv_file)

      tryCatch({
        file_path <- input$csv_file$datapath
        file_ext  <- tolower(tools::file_ext(input$csv_file$name))
        mime_type <- input$csv_file$type
        file_size <- input$csv_file$size
        allowed_mime <- c(
          "text/csv", "text/comma-separated-values", "application/csv",
          "application/vnd.ms-excel", "application/octet-stream", ""
        )

        if (!identical(file_ext, "csv") || !(mime_type %in% allowed_mime)) {
          shiny::showNotification(
            "The upload must be a valid CSV file.", type = "error"
          )
          csv_preview_data(NULL)
          return()
        }
        if (is.null(file_size) || is.na(file_size) || file_size > 5 * 1024^2) {
          shiny::showNotification(
            "CSV files must be 5 MB or smaller.", type = "error"
          )
          csv_preview_data(NULL)
          return()
        }

        df <- readr::read_csv(file_path, show_col_types = FALSE,
                              col_types = readr::cols(.default = "c"))

        if (nrow(df) == 0L) {
          shiny::showNotification("CSV file is empty.", type = "error")
          csv_preview_data(NULL)
          return()
        }

        required <- c("first_name", "last_name")
        missing_cols <- setdiff(required, names(df))
        if (length(missing_cols) > 0L) {
          shiny::showNotification(
            paste0("Missing required columns: ",
                   paste(missing_cols, collapse = ", ")),
            type = "error"
          )
          csv_preview_data(NULL)
          return()
        }

        csv_preview_data(df)
      }, error = function(e) {
        shiny::showNotification(
          paste0("Error reading CSV: ", conditionMessage(e)),
          type = "error"
        )
        csv_preview_data(NULL)
      })
    })

    # Render preview table
    output$csv_preview_ui <- shiny::renderUI({
      df <- csv_preview_data()
      if (is.null(df)) return(NULL)

      shiny::tagList(
        shiny::tags$hr(),
        shiny::tags$p(
          class = "fw-bold",
          paste0("Preview: ", nrow(df), " row(s) found. ",
                 "Showing first ", min(nrow(df), 5L), ":")
        ),
        DT::renderDT({
          DT::datatable(
            utils::head(df, 5),
            rownames = FALSE,
            options  = list(dom = "t", paging = FALSE, ordering = FALSE),
            class    = "table table-sm table-bordered"
          )
        })
      )
    })

    # Confirm import
    shiny::observeEvent(input$btn_import_confirm, {
      df  <- csv_preview_data()
      evt <- active_event()
      if (is.null(df) || is.null(evt)) {
        shiny::showNotification(
          "No CSV data to import. Upload a file first.", type = "warning"
        )
        return()
      }

      result <- import_students_csv(event_id = evt$id, df = df)

      shiny::removeModal()
      csv_preview_data(NULL)
      refresh()

      shiny::showNotification(
        paste0(
          result$imported, " student(s) imported",
          if (result$skipped > 0L)
            paste0(", ", result$skipped, " skipped (duplicates or invalid)")
          else ""
          , "."
        ),
        type = if (result$imported > 0L) "message" else "warning",
        duration = 5
      )
    })

    # =========================================================================
    # Export — Excel (.xlsx)
    # =========================================================================
    output$btn_export_xlsx <- shiny::downloadHandler(
      filename = function() {
        evt <- active_event()
        event_name <- if (!is.null(evt)) {
          gsub("[^A-Za-z0-9_-]", "_", evt$name)
        } else {
          "students"
        }
        paste0(event_name, "_roster_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        df <- students_data()
        if (nrow(df) == 0L) {
          shiny::showNotification("No students to export.", type = "warning")
          # Write an empty workbook so the download doesn't fail
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Students")
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
          return()
        }

        export_df <- data.frame(
          `First Name`    = df$first_name,
          `Last Name`     = df$last_name,
          `ASU ID`        = ifelse(is.na(df$asu_id), "", df$asu_id),
          Team            = ifelse(is.na(df$team), "", df$team),
          Email           = ifelse(is.na(df$email), "", df$email),
          `QR Code`       = ifelse(is.na(df$custom_qr_code), "",
                                   df$custom_qr_code),
          `Checked In`    = ifelse(df$checked_in == 1L, "Yes", "No"),
          `Check-in Time` = ifelse(is.na(df$checked_in_at), "",
                                   df$checked_in_at),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )

        wb <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(wb, "Students")
        openxlsx::writeDataTable(wb, "Students", export_df)

        # Style header row with ASU maroon
        header_style <- openxlsx::createStyle(
          fontColour = "#FFFFFF",
          fgFill     = ASU_MAROON,
          halign     = "center",
          textDecoration = "Bold"
        )
        openxlsx::addStyle(
          wb, "Students", header_style,
          rows = 1, cols = seq_len(ncol(export_df)),
          gridExpand = TRUE
        )
        openxlsx::setColWidths(wb, "Students",
                               cols = seq_len(ncol(export_df)),
                               widths = "auto")
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

    # =========================================================================
    # Export — CSV
    # =========================================================================
    output$btn_export_csv <- shiny::downloadHandler(
      filename = function() {
        evt <- active_event()
        event_name <- if (!is.null(evt)) {
          gsub("[^A-Za-z0-9_-]", "_", evt$name)
        } else {
          "students"
        }
        paste0(event_name, "_roster_", Sys.Date(), ".csv")
      },
      content = function(file) {
        df <- students_data()
        if (nrow(df) == 0L) {
          shiny::showNotification("No students to export.", type = "warning")
          readr::write_csv(data.frame(), file)
          return()
        }

        export_df <- data.frame(
          first_name    = df$first_name,
          last_name     = df$last_name,
          asu_id        = ifelse(is.na(df$asu_id), "", df$asu_id),
          team          = ifelse(is.na(df$team), "", df$team),
          email         = ifelse(is.na(df$email), "", df$email),
          custom_qr_code = ifelse(is.na(df$custom_qr_code), "",
                                  df$custom_qr_code),
          checked_in    = ifelse(df$checked_in == 1L, "Yes", "No"),
          checked_in_at = ifelse(is.na(df$checked_in_at), "",
                                 df$checked_in_at),
          stringsAsFactors = FALSE
        )

        readr::write_csv(export_df, file)
      }
    )

  })
}
