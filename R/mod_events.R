# =============================================================================
# File: R/mod_events.R
# Purpose: Events CRUD module — create, view, edit, delete, set active event.
#          Communicates the selected event to all other modules via the
#          `active_event` reactiveVal passed in from app.R.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Events module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the events management interface.
mod_events_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # -- Active event banner ---------------------------------------------------
    shiny::uiOutput(ns("active_event_banner")),

    # -- Header row: title + new-event button ----------------------------------
    bslib::card(
      class = "mb-3",
      bslib::card_body(
        class = "d-flex justify-content-between align-items-center py-2",
        shiny::h4("Event Management", class = "mb-0"),
        shiny::actionButton(
          ns("btn_new_event"),
          label = shiny::tagList(shiny::icon("plus"), "New Event"),
          class = "btn btn-primary"
        )
      )
    ),

    # -- Events datatable ------------------------------------------------------
    bslib::card(
      bslib::card_body(
        DT::DTOutput(ns("events_table"))
      )
    )
  )
}

#' Events module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal(NULL)` holding the currently active
#'   event row (one-row data.frame) or NULL. This module writes to it when
#'   the user clicks "Open"; other modules read it.
#' @param data_version Shared reactive counter used to invalidate module caches.
#' @return NULL (invisible). Side effects only.
mod_events_server <- function(id, active_event, data_version = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # Reactive: events list (re-query DB whenever refresh_trigger fires)
    # =========================================================================
    refresh_trigger <- shiny::reactiveVal(0L)

    events_data <- shiny::reactive({
      refresh_trigger()
      if (!is.null(data_version)) data_version()
      events_df <- get_events()
      if (nrow(events_df) == 0L) return(events_df)

      # Attach student counts per event
      stats <- lapply(events_df$id, function(eid) {
        students <- get_students_for_event(event_id = eid)
        total <- nrow(students)
        checked <- if (total > 0L) sum(students$checked_in == 1L, na.rm = TRUE) else 0L
        list(total = total, checked = checked)
      })
      events_df$student_count <- vapply(stats, `[[`, integer(1), "total")
      events_df$checked_count <- vapply(stats, `[[`, integer(1), "checked")
      events_df$checkin_pct <- ifelse(
        events_df$student_count > 0L,
        round(events_df$checked_count / events_df$student_count * 100, 1),
        0
      )

      events_df
    })

    # Helper: bump the trigger to force a table refresh
    refresh <- function() {
      refresh_trigger(isolate(refresh_trigger()) + 1L)
      if (!is.null(data_version)) {
        data_version(isolate(data_version()) + 1L)
      }
    }

    # =========================================================================
    # Active event banner
    # =========================================================================
    output$active_event_banner <- shiny::renderUI({
      evt <- active_event()
      if (is.null(evt)) {
        shiny::div(
          class = "alert mb-3 d-flex align-items-center",
          style = paste0(
            "background-color: ", ASU_LIGHT, "; ",
            "border-left: 4px solid ", ASU_GRAY, ";"
          ),
          shiny::icon("info-circle", class = "me-2 text-muted"),
          shiny::span("No active event selected. Open an event below to get started.")
        )
      } else {
        date_text <- if (!is.null(evt$event_date) && !is.na(evt$event_date) &&
                         nchar(evt$event_date) > 0) {
          paste0(" | ", evt$event_date)
        } else {
          ""
        }
        shiny::div(
          class = "alert mb-3 d-flex align-items-center",
          style = paste0(
            "background-color: ", ASU_MAROON, "; color: #FFFFFF; ",
            "border-left: 4px solid ", ASU_GOLD, ";"
          ),
          shiny::icon("calendar-check", class = "me-2"),
          shiny::tags$strong("Active Event: "),
          shiny::span(class = "ms-1", paste0(evt$name, date_text))
        )
      }
    })

    # =========================================================================
    # Events datatable
    # =========================================================================

    #' Build an HTML action button string for embedding in DT rows
    #'
    #' @param btn_id Character. The full namespaced Shiny input ID.
    #' @param event_id Integer. The event row ID to pass via JS.
    #' @param label Character. Button label text.
    #' @param icon_name Character. FontAwesome icon name (without "fa-").
    #' @param btn_class Character. Bootstrap button CSS class.
    #' @return Character. An HTML string for one button.
    make_action_btn <- function(btn_id, event_id, label, icon_name,
                                btn_class = "btn-sm btn-outline-secondary") {
      paste0(
        '<button class="btn ', btn_class, ' me-1" ',
        'onclick="Shiny.setInputValue(\'', btn_id, '\', ',
        event_id, ', {priority: \'event\'})">',
        '<i class="fa fa-', icon_name, '"></i> ', label,
        '</button>'
      )
    }

    output$events_table <- DT::renderDT({
      df <- events_data()

      if (nrow(df) == 0L) {
        empty <- data.frame(
          Name = character(0), Date = character(0),
          Location = character(0), Students = integer(0),
          `Check-in` = character(0), Status = character(0),
          Actions = character(0),
          check.names = FALSE
        )
        return(DT::datatable(
          empty,
          escape = FALSE,
          rownames = FALSE,
          options = list(
            language = list(
              emptyTable = "No events yet. Click \"New Event\" to create one."
            )
          )
        ))
      }

      # Build the display table
      display <- data.frame(
        Name     = df$name,
        Date     = ifelse(is.na(df$event_date) | df$event_date == "", "\u2014", df$event_date),
        Location = ifelse(
          is.na(df$location) | df$location == "", "\u2014", df$location
        ),
        Students = df$student_count,
        `Check-in` = paste0(
          df$checked_count, " / ", df$student_count, " (", df$checkin_pct, "%)"
        ),
        Status = vapply(df$id, function(eid) {
          current <- active_event()
          if (!is.null(current) && as.integer(current$id) == as.integer(eid)) {
            '<span class="badge bg-success"><i class="fa fa-check"></i> Active</span>'
          } else {
            '<span class="badge bg-secondary">Inactive</span>'
          }
        }, character(1)),
        Actions  = vapply(df$id, function(eid) {
          paste0(
            make_action_btn(ns("btn_open"),   eid, "Open",   "folder-open",
                            "btn-sm btn-primary"),
            make_action_btn(ns("btn_edit"),   eid, "Edit",   "pencil",
                            "btn-sm btn-outline-secondary"),
            make_action_btn(ns("btn_delete"), eid, "Delete", "trash",
                            "btn-sm btn-outline-danger")
          )
        }, character(1)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        escape    = c(1, 2, 3, 4, 5),
        rownames  = FALSE,
        selection = "none",
        class     = "table table-striped table-hover",
        options   = list(
          pageLength = 10,
          dom        = "tip",
          ordering   = TRUE,
          columnDefs = list(
            list(orderable = FALSE, targets = c(5, 6)),
            list(className = "dt-center", targets = c(1, 3, 4, 5))
          )
        )
      )
    })

    # =========================================================================
    # Open event (set as active)
    # =========================================================================
    shiny::observeEvent(input$btn_open, {
      evt <- get_event(event_id = input$btn_open)
      if (is.null(evt)) {
        shiny::showNotification(
          "Could not load event. It may have been deleted.",
          type = "error"
        )
        return()
      }
      if (!set_active_event(event_id = evt$id)) {
        shiny::showNotification(
          "Could not persist the active event. Please retry.", type = "error"
        )
        return()
      }
      evt$is_active <- 1L
      active_event(evt)
      shiny::showNotification(
        paste0("Switched to: ", evt$name),
        type = "message",
        duration = 3
      )
    })

    # =========================================================================
    # Create event — modal + handler
    # =========================================================================
    shiny::observeEvent(input$btn_new_event, {
      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("calendar-plus"), "Create New Event"),
        size  = "m",
        easyClose = TRUE,

        shiny::textInput(
          ns("new_name"), "Event Name *", placeholder = "e.g. ASA DataFest 2026"
        ),
        shiny::textAreaInput(
          ns("new_description"), "Description", rows = 3,
          placeholder = "Optional description"
        ),
        shiny::dateInput(
          ns("new_date"), "Event Date", value = Sys.Date()
        ),
        shiny::textInput(
          ns("new_location"), "Location",
          placeholder = "e.g. WXLR A206, Tempe campus"
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_create_confirm"), "Create Event",
            class = "btn btn-primary",
            icon = shiny::icon("check")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_create_confirm, {
      # Validate
      name_val <- trimws(input$new_name)
      if (nchar(name_val) == 0L) {
        shiny::showNotification("Event name is required.", type = "error")
        return()
      }
      if (nchar(name_val) > 100L) {
        shiny::showNotification(
          "Event name must be 100 characters or fewer.", type = "error"
        )
        return()
      }

      date_val <- as.character(input$new_date)
      desc_val <- trimws(input$new_description)
      loc_val  <- trimws(input$new_location)

      new_id <- create_event(
        name        = name_val,
        description = if (nchar(desc_val) > 0) desc_val else NULL,
        date        = if (nchar(date_val) > 0) date_val else NULL,
        location    = if (nchar(loc_val)  > 0) loc_val  else NULL
      )

      if (is.null(new_id)) {
        shiny::showNotification("Failed to create event.", type = "error")
        return()
      }

      shiny::removeModal()
      refresh()

      # Auto-activate if no active event
      if (is.null(active_event())) {
        evt <- get_event(event_id = new_id)
        if (!is.null(evt)) active_event(evt)
      }

      shiny::showNotification(
        paste0("Event \"", name_val, "\" created."),
        type = "message", duration = 3
      )
    })

    # =========================================================================
    # Edit event — modal + handler
    # =========================================================================

    # Store the ID of the event being edited
    editing_event_id <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_edit, {
      evt <- get_event(event_id = input$btn_edit)
      if (is.null(evt)) {
        shiny::showNotification("Event not found.", type = "error")
        return()
      }
      editing_event_id(evt$id)

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("pencil"), "Edit Event"),
        size  = "m",
        easyClose = TRUE,

        shiny::textInput(
          ns("edit_name"), "Event Name *", value = evt$name
        ),
        shiny::textAreaInput(
          ns("edit_description"), "Description", rows = 3,
          value = if (!is.na(evt$description)) evt$description else ""
        ),
        shiny::dateInput(
          ns("edit_date"), "Event Date",
          value = if (!is.na(evt$event_date) && nchar(evt$event_date) > 0) evt$event_date
                  else Sys.Date()
        ),
        shiny::textInput(
          ns("edit_location"), "Location",
          value = if (!is.na(evt$location)) evt$location else ""
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_edit_confirm"), "Save Changes",
            class = "btn btn-primary",
            icon = shiny::icon("save")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_edit_confirm, {
      eid <- editing_event_id()
      if (is.null(eid)) return()

      name_val <- trimws(input$edit_name)
      if (nchar(name_val) == 0L) {
        shiny::showNotification("Event name is required.", type = "error")
        return()
      }
      if (nchar(name_val) > 100L) {
        shiny::showNotification(
          "Event name must be 100 characters or fewer.", type = "error"
        )
        return()
      }

      date_val <- as.character(input$edit_date)
      desc_val <- trimws(input$edit_description)
      loc_val  <- trimws(input$edit_location)

      ok <- update_event(
        event_id    = eid,
        name        = name_val,
        description = if (nchar(desc_val) > 0) desc_val else NULL,
        date        = if (nchar(date_val) > 0) date_val else NULL,
        location    = if (nchar(loc_val)  > 0) loc_val  else NULL
      )

      if (!ok) {
        shiny::showNotification("Failed to update event.", type = "error")
        return()
      }

      shiny::removeModal()
      editing_event_id(NULL)
      refresh()

      # If this was the active event, refresh the active_event reactiveVal
      # so the banner and other modules see the updated name/date/etc.
      current <- active_event()
      if (!is.null(current) && current$id == eid) {
        active_event(get_event(event_id = eid))
      }

      shiny::showNotification(
        paste0("Event \"", name_val, "\" updated."),
        type = "message", duration = 3
      )
    })

    # =========================================================================
    # Delete event — confirmation modal + handler
    # =========================================================================

    deleting_event <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_delete, {
      evt <- get_event(event_id = input$btn_delete)
      if (is.null(evt)) {
        shiny::showNotification("Event not found.", type = "error")
        return()
      }
      deleting_event(evt)

      student_count <- nrow(get_students_for_event(event_id = evt$id))

      warning_text <- if (student_count > 0L) {
        shiny::tags$p(
          class = "text-danger fw-bold",
          shiny::icon("exclamation-triangle"),
          paste0(
            " This event has ", student_count,
            " registered student(s). All student records, check-in logs, ",
            "and badge templates for this event will be permanently deleted."
          )
        )
      } else {
        NULL
      }

      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(
          shiny::icon("trash", class = "text-danger"), "Delete Event"
        ),
        size  = "m",
        easyClose = TRUE,

        shiny::tags$p(
          "Are you sure you want to delete ",
          shiny::tags$strong(evt$name), "?"
        ),
        warning_text,
        shiny::tags$p(
          "Type the event name below to confirm:"
        ),
        shiny::textInput(
          ns("delete_confirm_name"),
          label = shiny::tags$span(
            class = "visually-hidden", "Confirm event name"
          ),
          placeholder = "Type event name here"
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            ns("btn_delete_confirm"), "Delete Permanently",
            class = "btn btn-danger",
            icon = shiny::icon("trash")
          )
        )
      ))
    })

    shiny::observeEvent(input$btn_delete_confirm, {
      evt <- deleting_event()
      if (is.null(evt)) return()

      typed_name <- trimws(input$delete_confirm_name)
      if (typed_name != evt$name) {
        shiny::showNotification(
          "Event name does not match. Deletion cancelled.",
          type = "error"
        )
        return()
      }

      ok <- delete_event(event_id = evt$id)
      if (!ok) {
        shiny::showNotification("Failed to delete event.", type = "error")
        return()
      }

      shiny::removeModal()
      deleting_event(NULL)
      refresh()

      # Clear active event if the deleted one was active
      current <- active_event()
      if (!is.null(current) && current$id == evt$id) {
        active_event(get_active_event())
      }

      shiny::showNotification(
        paste0("Event \"", evt$name, "\" deleted."),
        type = "warning", duration = 4
      )
    })

  })
}
