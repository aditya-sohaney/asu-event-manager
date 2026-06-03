# =============================================================================
# File: R/mod_teams.R
# Purpose: Teams module — manage team check-in status, identify stranded
#          students, and regroup or dissolve teams during events.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Teams module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the teams management interface.
mod_teams_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::uiOutput(ns("teams_content"))
  )
}

#' Teams module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal` holding the currently active event row
#'   or NULL.
#' @return NULL (invisible).
mod_teams_server <- function(id, active_event) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # Reactive: team stats with auto-refresh
    # =========================================================================
    team_data <- shiny::reactive({
      shiny::invalidateLater(15000)
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      get_team_stats(event_id = evt$id)
    })

    # Refresh trigger
    refresh_trigger <- shiny::reactiveVal(0L)

    force_refresh <- function() {
      refresh_trigger(refresh_trigger() + 1L)
    }

    # =========================================================================
    # Main content — show placeholder if no event
    # =========================================================================
    output$teams_content <- shiny::renderUI({
      evt <- active_event()
      if (is.null(evt)) {
        return(shiny::div(
          class = "text-center text-muted py-5",
          shiny::icon("people-group", class = "fa-3x mb-3"),
          shiny::p("No active event selected."),
          shiny::p("Open an event from the Events tab to manage teams.")
        ))
      }

      bslib::navset_tab(
        bslib::nav_panel(
          title = shiny::tagList(shiny::icon("table-list"), "Team Status"),
          shiny::div(
            class = "p-3",
            shiny::fluidRow(
              shiny::column(
                4,
                shiny::numericInput(
                  ns("min_team_size"), "Minimum Team Size",
                  value = 3, min = 1, max = 20, step = 1
                )
              ),
              shiny::column(
                8,
                class = "d-flex align-items-end pb-3",
                shiny::actionButton(
                  ns("btn_refresh"), "Refresh",
                  icon = shiny::icon("arrows-rotate"),
                  class = "btn btn-outline-secondary btn-sm"
                )
              )
            ),
            DT::DTOutput(ns("team_status_table"))
          )
        ),
        bslib::nav_panel(
          title = shiny::tagList(shiny::icon("user-xmark"), "Stranded Students"),
          shiny::div(
            class = "p-3",
            shiny::p(
              class = "text-muted mb-3",
              "Students checked in but whose team has fewer than the minimum",
              "team size checked in. Select students and regroup them."
            ),
            DT::DTOutput(ns("stranded_table")),
            shiny::div(
              class = "mt-3",
              shiny::actionButton(
                ns("btn_form_team"),
                label = shiny::tagList(shiny::icon("people-arrows"),
                                       "Form New Team"),
                class = "btn btn-primary"
              )
            )
          )
        ),
        bslib::nav_panel(
          title = shiny::tagList(shiny::icon("ghost"), "Ghost Teams"),
          shiny::div(
            class = "p-3",
            shiny::p(
              class = "text-muted mb-3",
              "Teams where zero members have checked in.",
              "Dissolving a team removes the team assignment from all members."
            ),
            DT::DTOutput(ns("ghost_table")),
            shiny::div(
              class = "mt-3",
              shiny::actionButton(
                ns("btn_dissolve"),
                label = shiny::tagList(shiny::icon("trash-can"),
                                       "Dissolve Selected Team"),
                class = "btn btn-danger"
              )
            )
          )
        )
      )
    })

    # =========================================================================
    # Refresh button
    # =========================================================================
    shiny::observeEvent(input$btn_refresh, {
      force_refresh()
    })

    # =========================================================================
    # TAB 1: Team Status Table
    # =========================================================================
    output$team_status_table <- DT::renderDT({
      refresh_trigger()
      evt <- active_event()
      if (is.null(evt)) return(DT::datatable(data.frame()))

      stats <- get_team_stats(event_id = evt$id)
      # Exclude "(No team)" from teams view
      stats <- stats[stats$team != "(No team)", , drop = FALSE]

      if (nrow(stats) == 0L) {
        return(DT::datatable(
          data.frame(Message = "No teams found for this event. Add a team column when importing students."),
          rownames = FALSE,
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      min_size <- if (!is.null(input$min_team_size)) input$min_team_size else 3L

      stats$Missing <- stats$registered - stats$checked_in
      stats$Status <- vapply(seq_len(nrow(stats)), function(i) {
        ci  <- stats$checked_in[i]
        reg <- stats$registered[i]
        if (ci == 0L) {
          "Ghost"
        } else if (ci < min_size) {
          "Incomplete"
        } else if (ci < reg) {
          "Partial"
        } else {
          "Full"
        }
      }, character(1))

      # Sort: Ghost, Incomplete, Partial, Full
      status_order <- c("Ghost" = 1, "Incomplete" = 2, "Partial" = 3, "Full" = 4)
      stats$sort_key <- status_order[stats$Status]
      stats <- stats[order(stats$sort_key, stats$team), , drop = FALSE]

      # Format status as colored badges
      stats$Status <- vapply(stats$Status, function(s) {
        cls <- switch(s,
          "Full"       = "bg-success",
          "Partial"    = "bg-warning text-dark",
          "Incomplete" = "bg-warning text-dark",
          "Ghost"      = "bg-danger",
          "bg-secondary"
        )
        # Use Incomplete with orange styling
        if (s == "Incomplete") cls <- "text-white"
        paste0('<span class="badge ', cls,
               if (s == "Incomplete") '" style="background-color:#e67e22;"' else '"',
               '>', s, '</span>')
      }, character(1))

      display <- stats[, c("team", "registered", "checked_in", "Missing", "Status"),
                       drop = FALSE]
      names(display) <- c("Team", "Registered", "Checked In", "Missing", "Status")

      DT::datatable(
        display,
        rownames = FALSE,
        escape = FALSE,
        selection = "none",
        options = list(
          dom = "t",
          pageLength = 50,
          ordering = FALSE,
          columnDefs = list(
            list(className = "dt-center", targets = 1:4)
          )
        )
      )
    })

    # =========================================================================
    # TAB 2: Stranded Students Table
    # =========================================================================
    stranded_data <- shiny::reactive({
      refresh_trigger()
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      min_size <- if (!is.null(input$min_team_size)) input$min_team_size else 3L
      get_stranded_students(event_id = evt$id, min_size = min_size)
    })

    output$stranded_table <- DT::renderDT({
      df <- stranded_data()
      if (nrow(df) == 0L) {
        return(DT::datatable(
          data.frame(Message = "No stranded students. All teams meet the minimum size."),
          rownames = FALSE,
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      display <- data.frame(
        Name = paste0(df$first_name, " ", df$last_name),
        Team = df$team,
        `Team Size` = paste0(df$team_checked_in, " / ", df$team_registered),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

      DT::datatable(
        display,
        rownames = FALSE,
        selection = "multiple",
        options = list(
          dom = "t",
          pageLength = 50,
          columnDefs = list(
            list(className = "dt-center", targets = 1:2)
          )
        )
      )
    })

    # Form New Team button
    shiny::observeEvent(input$btn_form_team, {
      selected_rows <- input$stranded_table_rows_selected
      if (is.null(selected_rows) || length(selected_rows) == 0L) {
        shiny::showNotification("Select students first.", type = "warning")
        return()
      }

      shiny::showModal(shiny::modalDialog(
        title = "Form New Team",
        shiny::textInput(ns("new_team_name"), "New Team Name",
                         placeholder = "e.g. Team Regroup A"),
        shiny::p(
          class = "text-muted",
          paste0(length(selected_rows), " student(s) selected.")
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("btn_confirm_regroup"), "Confirm",
                              class = "btn btn-primary")
        )
      ))
    })

    shiny::observeEvent(input$btn_confirm_regroup, {
      new_name <- trimws(input$new_team_name)
      if (nchar(new_name) == 0L) {
        shiny::showNotification("Enter a team name.", type = "warning")
        return()
      }

      selected_rows <- input$stranded_table_rows_selected
      df <- stranded_data()
      if (nrow(df) == 0L || is.null(selected_rows)) {
        shiny::removeModal()
        return()
      }

      selected <- df[selected_rows, , drop = FALSE]
      total <- nrow(selected)
      success <- 0L
      for (i in seq_len(total)) {
        ok <- update_student_team(selected$id[i], new_name)
        if (ok) success <- success + 1L
      }

      shiny::removeModal()

      failed <- total - success
      if (failed == 0L) {
        shiny::showNotification(
          paste0("Moved ", success, " student(s) to \"", new_name, "\"."),
          type = "message", duration = 4
        )
      } else {
        shiny::showNotification(
          paste0("Moved ", success, " of ", total, " student(s) to \"",
                 new_name, "\". ", failed, " failed — check connection."),
          type = "warning", duration = 6
        )
      }
      force_refresh()
    })

    # =========================================================================
    # TAB 3: Ghost Teams Table
    # =========================================================================
    ghost_data <- shiny::reactive({
      refresh_trigger()
      evt <- active_event()
      if (is.null(evt)) return(data.frame())

      stats <- get_team_stats(event_id = evt$id)
      stats <- stats[stats$team != "(No team)", , drop = FALSE]
      ghosts <- stats[stats$checked_in == 0L, , drop = FALSE]

      if (nrow(ghosts) == 0L) return(data.frame())

      # Get member names for each ghost team
      all_students <- get_students_for_event(event_id = evt$id)
      ghosts$Members <- vapply(ghosts$team, function(t) {
        members <- all_students[!is.na(all_students$team) &
                                all_students$team == t, , drop = FALSE]
        if (nrow(members) == 0L) return("")
        paste0(members$first_name, " ", members$last_name, collapse = ", ")
      }, character(1))

      ghosts
    })

    output$ghost_table <- DT::renderDT({
      df <- ghost_data()
      if (nrow(df) == 0L) {
        return(DT::datatable(
          data.frame(Message = "No ghost teams. All teams have at least one member checked in."),
          rownames = FALSE,
          options = list(dom = "t", ordering = FALSE)
        ))
      }

      display <- data.frame(
        Team = df$team,
        Registered = df$registered,
        Members = df$Members,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        rownames = FALSE,
        selection = "single",
        options = list(
          dom = "t",
          pageLength = 50,
          columnDefs = list(
            list(className = "dt-center", targets = 1)
          )
        )
      )
    })

    # Dissolve Team button
    shiny::observeEvent(input$btn_dissolve, {
      selected_row <- input$ghost_table_rows_selected
      if (is.null(selected_row) || length(selected_row) == 0L) {
        shiny::showNotification("Select a ghost team first.", type = "warning")
        return()
      }

      df <- ghost_data()
      if (nrow(df) == 0L || selected_row > nrow(df)) return()

      team_name <- df$team[selected_row]
      reg_count <- df$registered[selected_row]

      shiny::showModal(shiny::modalDialog(
        title = "Dissolve Team",
        shiny::p(paste0(
          "Remove team assignment for all ", reg_count,
          " member(s) of \"", team_name, "\"?"
        )),
        shiny::p(class = "text-muted",
                 "Students will become unassigned. This cannot be undone."),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("btn_confirm_dissolve"), "Dissolve",
                              class = "btn btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$btn_confirm_dissolve, {
      selected_row <- input$ghost_table_rows_selected
      df <- ghost_data()
      if (nrow(df) == 0L || is.null(selected_row)) {
        shiny::removeModal()
        return()
      }

      evt <- active_event()
      team_name <- df$team[selected_row]
      expected <- df$registered[selected_row]
      count <- dissolve_team(event_id = evt$id, team_name = team_name)

      shiny::removeModal()

      if (count == 0L && expected > 0L) {
        shiny::showNotification(
          paste0("Failed to dissolve team \"", team_name,
                 "\". Check your connection and try again."),
          type = "error", duration = 5
        )
      } else if (count < expected) {
        shiny::showNotification(
          paste0("Team \"", team_name, "\" partially dissolved \u2014 ",
                 count, " of ", expected,
                 " student(s) updated. Some updates may have failed."),
          type = "warning", duration = 5
        )
      } else {
        shiny::showNotification(
          paste0("Team \"", team_name, "\" dissolved \u2014 ",
                 count, " student(s) now unassigned."),
          type = "message", duration = 4
        )
      }
      force_refresh()
    })

  })
}
