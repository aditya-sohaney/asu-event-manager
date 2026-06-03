# =============================================================================
# File: R/mod_reports.R
# Purpose: Reports & analytics module — real-time attendance dashboards,
#          charts, and data exports
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Reports module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the reports and analytics interface.
mod_reports_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # =========================================================================
    # SECTION 1: KPI Cards
    # =========================================================================
    shiny::fluidRow(
      class = "mb-3",
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 3px solid ", ASU_MAROON, ";"),
        shiny::h6("Total Registered", class = "text-muted mb-1"),
        shiny::h3(shiny::textOutput(ns("card_total"), inline = TRUE),
                  class = "mb-0 fw-bold")
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 3px solid ", STATUS_SUCCESS, ";"),
        shiny::h6("Checked In", class = "text-muted mb-1"),
        shiny::h3(shiny::textOutput(ns("card_checked_in"), inline = TRUE),
                  class = "mb-0 fw-bold",
                  style = paste0("color:", STATUS_SUCCESS, ";"))
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 3px solid ", STATUS_DANGER, ";"),
        shiny::h6("Not Checked In", class = "text-muted mb-1"),
        shiny::h3(shiny::textOutput(ns("card_not_checked_in"), inline = TRUE),
                  class = "mb-0 fw-bold",
                  style = paste0("color:", STATUS_DANGER, ";"))
      )),
      shiny::column(3, shiny::div(
        class = "card text-center p-3",
        style = paste0("border-top: 3px solid ", STATUS_INFO, ";"),
        shiny::h6("Check-in Rate", class = "text-muted mb-1"),
        shiny::h3(shiny::textOutput(ns("card_pct"), inline = TRUE),
                  class = "mb-0 fw-bold",
                  style = paste0("color:", STATUS_INFO, ";"))
      ))
    ),

    # =========================================================================
    # SECTION 2: Charts (tabbed)
    # =========================================================================
    bslib::card(
      class = "mb-3",
      bslib::card_body(
        bslib::navset_tab(
          bslib::nav_panel(
            title = "Check-in Timeline",
            shiny::plotOutput(ns("chart_timeline"), height = "320px")
          ),
          bslib::nav_panel(
            title = "Team Breakdown",
            shiny::plotOutput(ns("chart_teams"), height = "320px")
          )
        )
      )
    ),

    # =========================================================================
    # SECTION 3: Student roster table
    # =========================================================================
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        shiny::h5("Student Roster", class = "mb-0"),
        shiny::div(
          class = "d-flex gap-2 align-items-center",
          shiny::div(
            class = "btn-group",
            role = "group",
            shiny::actionButton(ns("filter_all"), "All",
                                class = "btn btn-sm btn-primary"),
            shiny::actionButton(ns("filter_checked_in"), "Checked In",
                                class = "btn btn-sm btn-outline-secondary"),
            shiny::actionButton(ns("filter_not_checked_in"), "Not Checked In",
                                class = "btn btn-sm btn-outline-secondary")
          ),
          shiny::downloadButton(
            ns("export_excel"), label = shiny::tagList(shiny::icon("file-excel"), "Excel"),
            class = "btn btn-sm btn-outline-success"
          ),
          shiny::downloadButton(
            ns("export_csv"), label = shiny::tagList(shiny::icon("file-csv"), "CSV"),
            class = "btn btn-sm btn-outline-secondary"
          )
        )
      ),
      bslib::card_body(
        DT::DTOutput(ns("roster_table"))
      )
    ),

    # =========================================================================
    # SECTION 4: Scan log table
    # =========================================================================
    bslib::card(
      class = "mb-3",
      bslib::card_header(shiny::h5("Recent Scan Log (Last 50)", class = "mb-0")),
      bslib::card_body(
        style = "max-height: 400px; overflow-y: auto;",
        DT::DTOutput(ns("scan_log_table"))
      )
    )
  )
}

#' Reports module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal` holding the currently active event row
#'   or NULL.
#' @return NULL (invisible).
mod_reports_server <- function(id, active_event) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # Roster filter state
    # =========================================================================
    roster_filter <- shiny::reactiveVal("all")

    shiny::observeEvent(input$filter_all, { roster_filter("all") })
    shiny::observeEvent(input$filter_checked_in, { roster_filter("checked_in") })
    shiny::observeEvent(input$filter_not_checked_in, { roster_filter("not_checked_in") })

    # Update button styles based on filter
    shiny::observe({
      f <- roster_filter()
      for (btn in c("filter_all", "filter_checked_in", "filter_not_checked_in")) {
        is_active <- (btn == paste0("filter_", f)) ||
                     (btn == "filter_all" && f == "all")
        cls <- if (is_active) "btn btn-sm btn-primary" else "btn btn-sm btn-outline-secondary"
        shinyjs::runjs(paste0(
          "document.getElementById('", ns(btn), "').className = '", cls, "';"
        ))
      }
    })

    # =========================================================================
    # Reactive: students for active event
    # =========================================================================
    students_data <- shiny::reactive({
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      get_students_for_event(event_id = evt$id)
    })

    # =========================================================================
    # SECTION 1: KPI Cards (auto-refresh every 10s)
    # =========================================================================
    kpi_stats <- shiny::reactive({
      shiny::invalidateLater(10000)
      evt <- active_event()
      if (is.null(evt)) {
        return(list(total = 0L, checked_in = 0L, not_checked_in = 0L, pct = 0))
      }
      get_checkin_stats(event_id = evt$id)
    })

    output$card_total <- shiny::renderText({
      as.character(kpi_stats()$total)
    })
    output$card_checked_in <- shiny::renderText({
      as.character(kpi_stats()$checked_in)
    })
    output$card_not_checked_in <- shiny::renderText({
      as.character(kpi_stats()$not_checked_in)
    })
    output$card_pct <- shiny::renderText({
      paste0(kpi_stats()$pct, "%")
    })

    # =========================================================================
    # SECTION 2: Charts
    # =========================================================================

    # -- Check-in Timeline (area/line chart) --
    output$chart_timeline <- shiny::renderPlot({
      evt <- active_event()
      if (is.null(evt)) {
        plot.new()
        text(0.5, 0.5, "No active event selected.",
             cex = 1.3, col = ASU_GRAY)
        return()
      }

      tl <- get_checkin_timeline(event_id = evt$id)
      if (nrow(tl) == 0L) {
        plot.new()
        text(0.5, 0.5, "No check-ins recorded yet.\nData will appear as students check in.",
             cex = 1.2, col = ASU_GRAY)
        return()
      }

      ggplot2::ggplot(tl, ggplot2::aes(x = time_bucket, y = cumulative_count)) +
        ggplot2::geom_area(fill = ASU_MAROON, alpha = 0.3) +
        ggplot2::geom_line(color = ASU_GOLD, linewidth = 1.5) +
        ggplot2::geom_point(color = ASU_GOLD, size = 2.5) +
        ggplot2::scale_x_datetime(date_labels = "%H:%M", date_breaks = "15 min") +
        ggplot2::labs(x = "Time", y = "Cumulative Check-ins",
                      title = "Check-in Timeline (15-min intervals)") +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(face = "bold", color = ASU_DARK),
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
          panel.grid.minor = ggplot2::element_blank()
        )
    })

    # -- Team Breakdown (horizontal bar chart) --
    output$chart_teams <- shiny::renderPlot({
      evt <- active_event()
      if (is.null(evt)) {
        plot.new()
        text(0.5, 0.5, "No active event selected.",
             cex = 1.3, col = ASU_GRAY)
        return()
      }

      ts <- get_team_stats(event_id = evt$id)
      if (nrow(ts) == 0L) {
        plot.new()
        text(0.5, 0.5, "No team data available.\nAdd students with team assignments.",
             cex = 1.2, col = ASU_GRAY)
        return()
      }

      # Reshape for side-by-side bars
      plot_df <- data.frame(
        team = rep(ts$team, 2),
        count = c(ts$registered, ts$checked_in),
        category = rep(c("Registered", "Checked In"), each = nrow(ts)),
        stringsAsFactors = FALSE
      )
      plot_df$category <- factor(plot_df$category,
                                 levels = c("Registered", "Checked In"))

      ggplot2::ggplot(plot_df,
                      ggplot2::aes(x = stats::reorder(team, count),
                                   y = count, fill = category)) +
        ggplot2::geom_col(position = "dodge", width = 0.7) +
        ggplot2::coord_flip() +
        ggplot2::scale_fill_manual(values = c("Registered" = ASU_MAROON,
                                              "Checked In" = ASU_GOLD)) +
        ggplot2::labs(x = NULL, y = "Count", fill = NULL,
                      title = "Team Breakdown: Registered vs Checked In") +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(face = "bold", color = ASU_DARK),
          legend.position = "top",
          panel.grid.minor = ggplot2::element_blank()
        )
    })

    # =========================================================================
    # SECTION 3: Student roster table
    # =========================================================================
    output$roster_table <- DT::renderDT({
      df <- students_data()
      if (nrow(df) == 0L) {
        empty <- data.frame(
          Name = character(0), Team = character(0),
          `ASU ID` = character(0), `Checked In` = character(0),
          `Check-in Time` = character(0), check.names = FALSE
        )
        return(DT::datatable(empty, escape = FALSE, rownames = FALSE,
                             options = list(
                               language = list(emptyTable = "No students for the active event.")
                             )))
      }

      # Apply filter
      f <- roster_filter()
      if (f == "checked_in") {
        df <- df[as.integer(df$checked_in) == 1L, , drop = FALSE]
      } else if (f == "not_checked_in") {
        df <- df[as.integer(df$checked_in) != 1L, , drop = FALSE]
      }

      if (nrow(df) == 0L) {
        empty <- data.frame(
          Name = character(0), Team = character(0),
          `ASU ID` = character(0), `Checked In` = character(0),
          `Check-in Time` = character(0), check.names = FALSE
        )
        return(DT::datatable(empty, escape = FALSE, rownames = FALSE,
                             options = list(
                               language = list(emptyTable = "No matching students.")
                             )))
      }

      # Build display
      checked_badge <- function(val) {
        if (as.integer(val) == 1L) {
          '<span class="badge bg-success">Checked In</span>'
        } else {
          '<span class="badge bg-secondary">Not Checked In</span>'
        }
      }

      display <- data.frame(
        Name = paste0(
          htmltools::htmlEscape(df$first_name), " ",
          htmltools::htmlEscape(df$last_name)
        ),
        Team = htmltools::htmlEscape(
          ifelse(is.na(df$team) | df$team == "", "\u2014", df$team)
        ),
        `ASU ID` = htmltools::htmlEscape(
          ifelse(is.na(df$asu_id) | df$asu_id == "", "\u2014", df$asu_id)
        ),
        `Checked In` = vapply(df$checked_in, checked_badge, character(1)),
        `Check-in Time` = ifelse(
          is.na(df$checked_in_at) | df$checked_in_at == "",
          "\u2014", df$checked_in_at
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        escape    = FALSE,
        rownames  = FALSE,
        selection = "none",
        class     = "table table-striped table-hover",
        options   = list(
          pageLength = 25,
          dom        = "ftip",
          ordering   = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(3, 4))
          )
        )
      )
    })

    # =========================================================================
    # SECTION 4: Scan log table
    # =========================================================================
    output$scan_log_table <- DT::renderDT({
      evt <- active_event()
      if (is.null(evt)) {
        empty <- data.frame(
          Time = character(0), `Scanner #` = character(0),
          `Scan Value` = character(0), `Student Name` = character(0),
          Result = character(0), check.names = FALSE
        )
        return(DT::datatable(empty, escape = FALSE, rownames = FALSE,
                             options = list(
                               language = list(emptyTable = "No scan data for the active event.")
                             )))
      }

      log_df <- get_checkin_log(event_id = evt$id, limit = 50L)
      if (nrow(log_df) == 0L) {
        empty <- data.frame(
          Time = character(0), `Scanner #` = character(0),
          `Scan Value` = character(0), `Student Name` = character(0),
          Result = character(0), check.names = FALSE
        )
        return(DT::datatable(empty, escape = FALSE, rownames = FALSE,
                             options = list(
                               language = list(emptyTable = "No scans recorded yet.")
                             )))
      }

      # Determine result badge for each scan
      result_badge <- function(first_name, last_name) {
        has_name <- !is.na(first_name) && nchar(first_name) > 0
        if (has_name) {
          '<span class="badge bg-success">Success</span>'
        } else {
          '<span class="badge bg-danger">Not Found</span>'
        }
      }

      student_name <- ifelse(
        !is.na(log_df$first_name) & log_df$first_name != "",
        paste0(
          htmltools::htmlEscape(log_df$first_name), " ",
          htmltools::htmlEscape(log_df$last_name)
        ),
        "\u2014"
      )

      result_badges <- vapply(seq_len(nrow(log_df)), function(i) {
        result_badge(log_df$first_name[i], log_df$last_name[i])
      }, character(1))

      display <- data.frame(
        Time = log_df$scanned_at,
        `Scanner #` = log_df$scanner_number,
        `Scan Value` = htmltools::htmlEscape(log_df$scan_value),
        `Student Name` = student_name,
        Result = result_badges,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        escape    = FALSE,
        rownames  = FALSE,
        selection = "none",
        class     = "table table-striped table-sm",
        options   = list(
          paging   = FALSE,
          dom      = "t",
          ordering = FALSE
        )
      )
    })

    # =========================================================================
    # Export handlers
    # =========================================================================

    #' Helper: build export data frame for active event students
    export_data <- shiny::reactive({
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      df <- get_students_for_event(event_id = evt$id)
      if (nrow(df) == 0L) return(data.frame())
      data.frame(
        `First Name`    = df$first_name,
        `Last Name`     = df$last_name,
        Team            = ifelse(is.na(df$team) | df$team == "", "", df$team),
        `ASU ID`        = ifelse(is.na(df$asu_id) | df$asu_id == "", "", df$asu_id),
        Email           = ifelse(is.na(df$email) | df$email == "", "", df$email),
        `Checked In`    = ifelse(as.integer(df$checked_in) == 1L, "Yes", "No"),
        `Check-in Time` = ifelse(is.na(df$checked_in_at) | df$checked_in_at == "",
                                 "", df$checked_in_at),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })

    output$export_excel <- shiny::downloadHandler(
      filename = function() {
        evt <- active_event()
        ename <- if (!is.null(evt)) gsub("[^a-zA-Z0-9]", "_", evt$name) else "report"
        paste0(ename, "_attendance_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        df <- export_data()
        if (nrow(df) == 0L) {
          df <- data.frame(Message = "No data available", check.names = FALSE)
        }
        wb <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(wb, "Attendance")
        openxlsx::writeData(wb, "Attendance", df)

        # Style header row
        header_style <- openxlsx::createStyle(
          fontColour = "#FFFFFF", fgFill = ASU_MAROON,
          textDecoration = "bold", halign = "center"
        )
        openxlsx::addStyle(wb, "Attendance", header_style,
                           rows = 1, cols = seq_len(ncol(df)))
        openxlsx::setColWidths(wb, "Attendance",
                               cols = seq_len(ncol(df)), widths = "auto")
        openxlsx::saveWorkbook(wb, file)
      }
    )

    output$export_csv <- shiny::downloadHandler(
      filename = function() {
        evt <- active_event()
        ename <- if (!is.null(evt)) gsub("[^a-zA-Z0-9]", "_", evt$name) else "report"
        paste0(ename, "_attendance_", Sys.Date(), ".csv")
      },
      content = function(file) {
        df <- export_data()
        readr::write_csv(df, file)
      }
    )

  })
}
