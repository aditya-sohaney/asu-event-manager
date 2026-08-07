# =============================================================================
# File: R/badge_render.R
# Purpose: Render individual badges and Avery 5395 print sheets as HTML.
#          Supports 3 generic draggable text fields, draggable logo + QR.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Normalize a numeric badge setting to a bounded scalar
#'
#' @param value Candidate setting value.
#' @param default Numeric fallback.
#' @param minimum Numeric lower bound.
#' @param maximum Numeric upper bound.
#' @return A finite numeric scalar within the requested bounds.
safe_badge_number <- function(value, default, minimum, maximum) {
  parsed <- suppressWarnings(as.numeric(value)[1])
  if (length(parsed) == 0L || is.na(parsed) || !is.finite(parsed)) {
    parsed <- default
  }
  min(max(parsed, minimum), maximum)
}

#' Accept a six-digit CSS hex color or use a safe fallback
#'
#' @param value Candidate color.
#' @param default Valid fallback color.
#' @return Character CSS color.
safe_badge_color <- function(value, default = "#000000") {
  candidate <- as.character(value)[1]
  if (length(candidate) == 0L || is.na(candidate) ||
      !grepl("^#[A-Fa-f0-9]{6}$", candidate)) default else candidate
}

#' Restrict a badge font to the designer's supported families
#'
#' @param value Candidate font family.
#' @return Character safe font family.
safe_badge_font <- function(value) {
  supported <- c("Inter", "Georgia", "Courier New", "Arial", "Times New Roman")
  candidate <- as.character(value)[1]
  if (length(candidate) == 0L || is.na(candidate) ||
      !candidate %in% supported) "Inter" else candidate
}

#' Resolve a field's content_source to a display string
#'
#' @param field A list with content_source, manual_text, etc.
#' @param student A one-row data.frame with student columns.
#' @param event_name Character. The current event name.
#' @return Character string to display, or NULL if empty.
resolve_field_value <- function(field, student, event_name) {
  src <- field$content_source
  val <- switch(src,
    "Manual text"       = field$manual_text,
    "First + Last Name" = paste0(student$first_name, " ", student$last_name),
    "Team"              = if (!is.null(student$team) && !is.na(student$team))
                            student$team else "",
    "ASU ID"            = if (!is.null(student$asu_id) && !is.na(student$asu_id))
                            student$asu_id else "",
    "Email"             = if (!is.null(student$email) && !is.na(student$email))
                            student$email else "",
    "Event Name"        = event_name,
    ""
  )
  if (is.null(val) || length(val) == 0 || is.na(val) || nchar(val) == 0) return(NULL)
  val
}

#' Build inline CSS for overflow handling
#'
#' @param overflow Character. "Shrink to fit" or "Wrap (max 2 lines)".
#' @param font_size Numeric. Base font size in pt.
#' @return Character. Inline CSS string.
overflow_css <- function(overflow, font_size) {
  if (identical(overflow, "Wrap (max 2 lines)")) {
    paste0(
      "white-space:normal; max-width:85%; ",
      "display:-webkit-box; -webkit-line-clamp:2; ",
      "-webkit-box-orient:vertical; overflow:hidden; ",
      "text-overflow:ellipsis; line-height:1.3;"
    )
  } else {
    "white-space:nowrap;"
  }
}

#' Render a single badge as an HTML string
#'
#' @param student A one-row data.frame with student columns.
#' @param template A list containing the new badge template format.
#' @param width_px Integer. Badge width in pixels. Default 500.
#' @param height_px Integer. Badge height in pixels. Default 315.
#' @param edit_mode Logical. If TRUE, show dashed borders on fields.
#' @return Character. An HTML string for one badge div.
render_single_badge <- function(student, template, width_px = 500L,
                                height_px = 315L, edit_mode = FALSE) {
  tryCatch({
    bg <- safe_badge_color(template$background_color, "#FFFFFF")
    event_name <- if (!is.null(template$event_name)) template$event_name else ""
    fields <- if (!is.null(template$fields)) template$fields else list()

    parts <- character(0)

    # -- Logo ------------------------------------------------------------------
    logo_data <- template$logo_base64
    if (is.character(logo_data) && length(logo_data) == 1L &&
        !is.na(logo_data) && grepl(
          "^data:image/(png|jpeg|gif);base64,[A-Za-z0-9+/=]+$", logo_data
        )) {
      logo_w <- safe_badge_number(template$logo_size_pct, 20, 5, 60)
      logo_x <- safe_badge_number(template$logo_x_pct, 3, 0, 100)
      logo_y <- safe_badge_number(template$logo_y_pct, 3, 0, 100)
      is_edit <- isTRUE(edit_mode)
      drag_attr <- if (is_edit) {
        ' id="drag_logo" class="draggable-field" data-field-id="logo"'
      } else ""
      cursor_css <- if (is_edit) "grab" else "default"
      img_pe <- if (is_edit) " pointer-events:none;" else ""
      parts <- c(parts, paste0(
        '<div', drag_attr, ' style="position:absolute; left:', logo_x,
        '%; top:', logo_y, '%; cursor:', cursor_css, ';">',
        '<img src="', logo_data,
        '" style="width:', logo_w, '%; max-width:', logo_w,
        '%; height:auto;', img_pe, '" />',
        '</div>'
      ))
    }

    # -- Text fields -----------------------------------------------------------
    for (f in fields) {
      if (!isTRUE(f$enabled)) next
      text_val <- resolve_field_value(f, student, event_name)
      if (is.null(text_val)) next

      fid <- if (!is.null(f$id)) f$id else "field"
      fid <- gsub("[^A-Za-z0-9_-]", "_", as.character(fid)[1])
      font <- safe_badge_font(f$font)
      font_size <- safe_badge_number(f$font_size, 14, 6, 48)
      bold      <- if (isTRUE(f$bold)) "bold" else "normal"
      color <- safe_badge_color(f$color, "#000000")
      x_pct <- safe_badge_number(f$x_pct, 5, 0, 100)
      y_pct <- safe_badge_number(f$y_pct, 20, 0, 100)
      overflow  <- if (!is.null(f$overflow)) f$overflow else "Shrink to fit"

      ov_css <- overflow_css(overflow, font_size)

      # For "Shrink to fit", reduce font if text is long
      display_size <- font_size
      if (identical(overflow, "Shrink to fit") && !is.na(text_val) && nchar(text_val) > 20) {
        scale <- min(1, 20 / nchar(text_val))
        display_size <- max(8, round(font_size * scale))
      }

      is_edit <- isTRUE(edit_mode)
      drag_attr <- if (is_edit) {
        paste0(' id="drag_', fid, '" class="draggable-field" data-field-id="', fid, '"')
      } else ""

      parts <- c(parts, paste0(
        '<div', drag_attr, ' style="position:absolute; left:', x_pct,
        '%; top:', y_pct, '%; ',
        'font-family:', font, ',sans-serif; ',
        'font-size:', display_size, 'pt; color:', color,
        '; font-weight:', bold, '; ', ov_css, '">',
        htmltools::htmlEscape(text_val),
        '</div>'
      ))
    }

    # -- QR code ---------------------------------------------------------------
    qr_size_pct <- safe_badge_number(template$qr_size_pct, 25, 10, 50)
    qr_x <- safe_badge_number(template$qr_x_pct, 72, 0, 100)
    qr_y <- safe_badge_number(template$qr_y_pct, 55, 0, 100)

    # The printed QR must contain the same value used by check-in lookup.
    qr_string <- if (
      "custom_qr_code" %in% names(student) &&
      !is.na(student$custom_qr_code[1]) &&
      nzchar(student$custom_qr_code[1])
    ) {
      as.character(student$custom_qr_code[1])
    } else {
      "ASUEVENT-PREVIEW"
    }

    qr_base64 <- generate_qr_png_base64(as.character(qr_string), size = 200L)
    if (!is.na(qr_base64) && nchar(qr_base64) > 0) {
      is_edit <- isTRUE(edit_mode)
      drag_attr <- if (is_edit) {
        ' id="drag_qr" class="draggable-field" data-field-id="qr"'
      } else ""
      cursor_css <- if (is_edit) "grab" else "default"
      img_pe <- if (is_edit) " pointer-events:none;" else ""
      qr_px <- round(width_px * qr_size_pct / 100)
      parts <- c(parts, paste0(
        '<div', drag_attr, ' style="position:absolute; left:', qr_x,
        '%; top:', qr_y, '%; cursor:', cursor_css, ';">',
        '<img src="', qr_base64,
        '" style="width:', qr_px, 'px; height:', qr_px, 'px;', img_pe, '" />',
        '</div>'
      ))
    }

    # -- Assemble badge --------------------------------------------------------
    is_edit <- isTRUE(edit_mode)
    canvas_cls <- if (is_edit) ' badge-canvas-inner' else ''
    canvas_id <- if (is_edit) paste0(' id="', "badge_designer-badge_canvas", '"')
                 else ""
    paste0(
      '<div class="badge-single', canvas_cls, '"', canvas_id, ' style="',
      'width:', width_px, 'px; height:', height_px, 'px; ',
      'background-color:', bg, '; ',
      'position:relative; overflow:hidden; ',
      'border:1px solid #dee2e6; border-radius:4px;">',
      paste0(parts, collapse = ""),
      '</div>'
    )
  }, error = function(e) {
    warning("[badge_render.R] render_single_badge: ", conditionMessage(e))
    '<div class="badge-single" style="width:500px;height:315px;background:#f8d7da;
     display:flex;align-items:center;justify-content:center;color:#721c24;">
     Badge render error</div>'
  })
}

#' Render a full Avery 5395 print sheet as a standalone HTML page
#'
#' @param students A data.frame with all students to print.
#' @param template A list containing badge layout settings.
#' @return Character. A complete HTML document string ready for printing.
#' @details Supports the real Avery 5395 eight-up layout and an optional
#'   credit-card ten-up layout selected through `template$print_stock`.
render_print_sheet <- function(students, template) {
  tryCatch({
    stock <- if (!is.null(template$print_stock)) template$print_stock
             else "avery_5395"
    stock_config <- switch(
      stock,
      "credit_card_10up" = list(
        width = 3.375, height = 2.125, cols = 2L, rows = 5L,
        margin_vertical = 0.1875, margin_horizontal = 0.875,
        label = "Credit-card 10-up"
      ),
      list(
        width = 3.375, height = 2.333333, cols = 2L, rows = 4L,
        margin_vertical = 0.833334, margin_horizontal = 0.875,
        label = "Avery 5395"
      )
    )
    badge_w_in  <- stock_config$width
    badge_h_in  <- stock_config$height
    cols        <- stock_config$cols
    rows_per_pg <- stock_config$rows
    per_page    <- cols * rows_per_pg

    badge_htmls <- vapply(seq_len(nrow(students)), function(i) {
      render_single_badge(
        students[i, , drop = FALSE],
        template,
        width_px = round(badge_w_in * 96),
        height_px = round(badge_h_in * 96),
        edit_mode = FALSE
      )
    }, character(1))

    n_pages <- ceiling(length(badge_htmls) / per_page)
    pages <- character(0)

    for (pg in seq_len(n_pages)) {
      start_idx <- (pg - 1L) * per_page + 1L
      end_idx   <- min(pg * per_page, length(badge_htmls))
      page_badges <- badge_htmls[start_idx:end_idx]

      while (length(page_badges) < per_page) {
        page_badges <- c(page_badges, paste0(
          '<div class="badge-single" style="width:', round(badge_w_in * 96),
          'px; height:', round(badge_h_in * 96),
          'px; border:1px dashed #ccc;"></div>'
        ))
      }

      row_htmls <- character(0)
      for (r in seq_len(rows_per_pg)) {
        idx1 <- (r - 1L) * cols + 1L
        idx2 <- idx1 + 1L
        row_htmls <- c(row_htmls, paste0(
          '<tr><td class="badge-cell">', page_badges[idx1],
          '</td><td class="badge-cell">', page_badges[idx2],
          '</td></tr>'
        ))
      }

      page_break <- if (pg < n_pages) ' style="page-break-after:always;"' else ""
      pages <- c(pages, paste0(
        '<div class="print-page"', page_break, '>',
        '<table class="badge-table"><tbody>',
        paste0(row_htmls, collapse = ""),
        '</tbody></table></div>'
      ))
    }

    paste0(
      '<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<title>', htmltools::htmlEscape(stock_config$label), ' Badge Print Sheet</title>
<style>
  @page {
    size: letter;
    margin: ', stock_config$margin_vertical, 'in ',
      stock_config$margin_horizontal, 'in;
  }
  * { margin: 0; padding: 0; box-sizing: border-box; }
  body {
    font-family: Arial, Helvetica, sans-serif;
    -webkit-print-color-adjust: exact;
    print-color-adjust: exact;
  }
  .print-page {
    width: 100%;
    display: flex;
    justify-content: center;
    padding: 0;
  }
  .badge-table {
    border-collapse: collapse;
  }
  .badge-cell {
    padding: 0;
    vertical-align: top;
  }
  .badge-cell .badge-single {
    border: none !important;
    border-radius: 0 !important;
  }
  @media screen {
    body { background: #e0e0e0; padding: 20px; }
    .print-page {
      background: white;
      margin-bottom: 20px;
      padding: 0.5in 0.75in;
      box-shadow: 0 2px 8px rgba(0,0,0,0.2);
    }
    .no-print { display: block; }
  }
  @media print {
    .no-print { display: none !important; }
  }
  .print-controls {
    text-align: center;
    margin-bottom: 20px;
  }
  .print-controls button {
    padding: 10px 30px;
    font-size: 16px;
    background: #8C1D40;
    color: white;
    border: none;
    border-radius: 4px;
    cursor: pointer;
    margin: 0 5px;
  }
  .print-controls button:hover {
    background: #6d1633;
  }
</style>
</head>
<body>
<div class="no-print print-controls">
  <button onclick="window.print()">Print Badges</button>
  <button onclick="window.close()">Close</button>
</div>',
      paste0(pages, collapse = "\n"),
      '</body></html>'
    )
  }, error = function(e) {
    warning("[badge_render.R] render_print_sheet: ", conditionMessage(e))
    paste0(
      '<!DOCTYPE html><html><body>',
      '<p style="color:red;">Error rendering print sheet: ',
      htmltools::htmlEscape(conditionMessage(e)),
      '</p></body></html>'
    )
  })
}
