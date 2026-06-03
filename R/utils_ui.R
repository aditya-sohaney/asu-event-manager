# =============================================================================
# File: R/utils_ui.R
# Purpose: Shared UI utility functions used across multiple Shiny modules.
#          Eliminates duplicated code for action buttons, guards, badges,
#          empty datatables, and Excel exports.
# Author: ASU SoMSS
# Last Modified: June 2026
# =============================================================================

# =============================================================================
# DT Action Button Builder
# =============================================================================

#' Build an HTML action button string for embedding in DT rows
#'
#' @param input_id Character. The full namespaced Shiny input ID.
#' @param row_id Integer. The row ID to pass via Shiny.setInputValue.
#' @param label Character. Button label text.
#' @param icon_name Character. FontAwesome icon name (without "fa-").
#' @param btn_class Character. Bootstrap button CSS class.
#' @return Character. An HTML string for one button.
make_dt_action_btn <- function(input_id, row_id, label, icon_name,
                               btn_class = "btn-sm btn-outline-secondary") {
  paste0(
    '<button class="btn ', btn_class, ' me-1" ',
    'onclick="Shiny.setInputValue(\'', input_id, '\', ',
    row_id, ', {priority: \'event\'})">',
    '<i class="fa fa-', icon_name, '"></i> ', label,
    '</button>'
  )
}

# =============================================================================
# No-Event Guard
# =============================================================================

#' Render a "no active event" guard banner
#'
#' @param message Character. The message to display.
#' @param icon_name Character. FontAwesome icon name (default "info-circle").
#' @param icon_class Character. CSS class for icon (default "me-2 text-muted").
#' @param border_color Character. Left border color (default ASU_GRAY).
#' @return A shiny.tag div element.
no_event_guard_ui <- function(message,
                              icon_name = "info-circle",
                              icon_class = "me-2 text-muted",
                              border_color = ASU_GRAY) {
  shiny::div(
    class = "alert d-flex align-items-center mb-3",
    style = paste0(
      "background-color: ", ASU_LIGHT, "; ",
      "border-left: 4px solid ", border_color, ";"
    ),
    shiny::icon(icon_name, class = icon_class),
    message
  )
}

# =============================================================================
# Empty DataTable Helper
# =============================================================================

#' Create an empty DT::datatable with a custom empty message
#'
#' @param col_names Character vector. Column names for the empty data.frame.
#' @param empty_message Character. Message shown when the table is empty.
#' @return A DT::datatable object.
empty_datatable <- function(col_names, empty_message = "No data available.") {
  empty <- stats::setNames(
    as.data.frame(
      lapply(col_names, function(x) character(0)),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    col_names
  )
  DT::datatable(
    empty,
    escape = FALSE,
    rownames = FALSE,
    options = list(
      language = list(emptyTable = empty_message)
    )
  )
}

# =============================================================================
# Status Badge Builders
# =============================================================================

#' Render a checked-in status badge
#'
#' @param checked_in Integer or logical. 1/TRUE = checked in, 0/FALSE = not.
#' @param labels Character vector of length 2: c(checked_label, not_checked_label).
#' @return Character. HTML badge string.
checked_in_badge <- function(checked_in,
                             labels = c("Yes", "No")) {
  if (as.integer(checked_in) == 1L) {
    paste0('<span class="badge bg-success">', labels[1], '</span>')
  } else {
    paste0('<span class="badge bg-secondary">', labels[2], '</span>')
  }
}

# =============================================================================
# Export Filename Builder
# =============================================================================

#' Generate a sanitized filename for export based on event name
#'
#' @param active_event The active event reactive value (one-row data.frame or NULL).
#' @param suffix Character. Suffix before the date (e.g. "roster", "attendance").
#' @param ext Character. File extension (e.g. "xlsx", "csv").
#' @param fallback Character. Fallback name when no event is active.
#' @return Character. A sanitized filename string.
export_filename <- function(active_event, suffix, ext,
                            fallback = "export") {
  event_name <- if (!is.null(active_event)) {
    gsub("[^A-Za-z0-9_-]", "_", active_event$name)
  } else {
    fallback
  }
  paste0(event_name, "_", suffix, "_", Sys.Date(), ".", ext)
}

# =============================================================================
# Excel Export with ASU-Branded Header
# =============================================================================

#' Write a data.frame to an Excel file with ASU maroon header styling
#'
#' @param df A data.frame to write.
#' @param file Character. Output file path.
#' @param sheet_name Character. Worksheet name (default "Sheet1").
#' @param use_table Logical. If TRUE, use writeDataTable; otherwise writeData.
#' @return NULL (invisible). Called for side effects.
write_xlsx_asu <- function(df, file, sheet_name = "Sheet1",
                           use_table = FALSE) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet_name)

  if (use_table) {
    openxlsx::writeDataTable(wb, sheet_name, df)
  } else {
    openxlsx::writeData(wb, sheet_name, df)
  }

  header_style <- openxlsx::createStyle(
    fontColour = "#FFFFFF",
    fgFill = ASU_MAROON,
    halign = "center",
    textDecoration = "Bold"
  )
  openxlsx::addStyle(
    wb, sheet_name, header_style,
    rows = 1, cols = seq_len(ncol(df)),
    gridExpand = TRUE
  )
  openxlsx::setColWidths(
    wb, sheet_name,
    cols = seq_len(ncol(df)),
    widths = "auto"
  )
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(NULL)
}
