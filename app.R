# =============================================================================
# File: app.R
# Purpose: UI and server definition for the ASU Event Manager.
#          Packages, sources, auth, and init_db() are in global.R.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

# =============================================================================
# UI
# =============================================================================

ui <- bslib::page_navbar(
  title = tags$span(
    tags$span(class = "asu-wordmark me-2", "ASU"),
    "Event Manager"
  ),
  theme   = build_asu_theme(),
  header  = tagList(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
      tags$meta(name = "referrer", content = "same-origin"),
      tags$meta(name = "robots", content = "noindex,nofollow")
    ),
    shinyjs::useShinyjs(),
    tags$div(
      id = "active-event-bar",
      class = "bg-dark text-white px-3 py-2 d-flex align-items-center",
      style = paste0("background-color: ", ASU_DARK, " !important;"),
      tags$span(class = "me-2 fw-bold", "Active Event:"),
      tags$span(
        id = "active-event-name", class = "text-warning",
        textOutput("active_event_name", inline = TRUE)
      )
    )
  ),
  # Most modules are vertically scrollable dashboards; disabling fill prevents
  # long report cards from being flex-shrunk until their controls disappear.
  fillable = FALSE,

  # -- Tab panels (one per module) ---------------------------------------------
  bslib::nav_panel(
    title = tags$span(icon("calendar"), "Events"),
    mod_events_ui("mod_events")
  ),

  bslib::nav_panel(
    title = tags$span(icon("users"), "Students"),
    mod_students_ui("mod_students")
  ),

  bslib::nav_panel(
    title = tags$span(icon("barcode"), "Check-in"),
    mod_scanner_ui("mod_scanner")
  ),

  bslib::nav_panel(
    title = tags$span(icon("people-group"), "Teams"),
    mod_teams_ui("mod_teams")
  ),

  bslib::nav_panel(
    title = tags$span(icon("id-card"), "Badge Designer"),
    mod_id_designer_ui("mod_id_designer")
  ),

  bslib::nav_panel(
    title = tags$span(icon("chart-bar"), "Reports"),
    mod_reports_ui("mod_reports")
  )
)

# =============================================================================
# Server
# =============================================================================

server <- function(input, output, session) {

  # -- Shared reactive: the currently active event -----------------------------
  active_event <- reactiveVal(get_active_event())
  data_version <- reactiveVal(0L)

  # -- Wire up all modules -----------------------------------------------------
  mod_events_server("mod_events", active_event = active_event,
                    data_version = data_version)
  mod_students_server("mod_students", active_event = active_event,
                      data_version = data_version)
  mod_scanner_server("mod_scanner", active_event = active_event,
                     data_version = data_version)
  mod_teams_server("mod_teams", active_event = active_event,
                   data_version = data_version)
  mod_id_designer_server("mod_id_designer", active_event = active_event,
                         data_version = data_version)
  mod_reports_server("mod_reports", active_event = active_event,
                     data_version = data_version)

  # -- Update active event bar when active_event changes -----------------------
  output$active_event_name <- renderText({
    evt <- active_event()
    if (is.null(evt)) "None selected" else evt$name
  })
}

# =============================================================================
# Run
# =============================================================================

shinyApp(ui = ui, server = server)
