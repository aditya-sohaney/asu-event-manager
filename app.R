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
    tags$img(
      src = "asu_logo.png",
      height = "30px",
      class = "me-2",
      onerror = "this.style.display='none'"
    ),
    "ASU Event Manager"
  ),
  theme   = build_asu_theme(),
  header  = tagList(
    shinyjs::useShinyjs(),
    tags$div(
      id = "active-event-bar",
      class = "bg-dark text-white px-3 py-2 d-flex align-items-center",
      style = paste0("background-color: ", ASU_DARK, " !important;"),
      tags$span(class = "me-2 fw-bold", "Active Event:"),
      tags$span(id = "active-event-name", class = "text-warning", "None selected")
    )
  ),
  fillable = TRUE,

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
  active_event <- reactiveVal(NULL)

  # -- Wire up all modules -----------------------------------------------------
  mod_events_server("mod_events", active_event = active_event)
  mod_students_server("mod_students", active_event = active_event)
  mod_scanner_server("mod_scanner", active_event = active_event)
  mod_teams_server("mod_teams", active_event = active_event)
  mod_id_designer_server("mod_id_designer", active_event = active_event)
  mod_reports_server("mod_reports", active_event = active_event)

  # -- Update active event bar when active_event changes -----------------------
  observe({
    evt <- active_event()
    name_text <- if (is.null(evt)) "None selected" else evt$name
    shinyjs::html("active-event-name", name_text)
  })
}

# =============================================================================
# Run
# =============================================================================

shinyApp(ui = ui, server = server)
