# =============================================================================
# File: R/mod_id_designer.R
# Purpose: ID badge designer module — design, preview, and print badges
#          for each event's students (Avery 5395 label stock).
#          3 generic draggable text fields + draggable logo + draggable QR.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Build controls for one generic field
#'
#' @param ns Namespace function.
#' @param n Integer field number (1-3).
#' @param label_default Default label text.
#' @param source_default Default content source.
#' @param size_default Default font size.
#' @param bold_default Default bold state.
#' @param color_default Default color.
#' @param enabled_default Default enabled state.
#' @param overflow_default Default overflow mode.
#' @return A tagList of controls for one field.
field_controls_ui <- function(ns, n, label_default = "",
                              source_default = "Manual text",
                              font_default = "Inter",
                              size_default = 14L,
                              bold_default = FALSE,
                              color_default = "#000000",
                              enabled_default = TRUE,
                              overflow_default = "Shrink to fit") {
  fid <- paste0("field", n)
  shiny::tagList(
    shiny::div(
      class = "d-flex justify-content-between align-items-center",
      shiny::h6(paste("Field", n), class = "fw-bold mb-0"),
      shiny::checkboxInput(ns(paste0(fid, "_enabled")), "Enabled",
                           value = enabled_default)
    ),
    shiny::conditionalPanel(
      condition = paste0("input['", ns(paste0(fid, "_enabled")), "']"),
      shiny::textInput(ns(paste0(fid, "_label")), "Label", value = label_default),
      shiny::selectInput(
        ns(paste0(fid, "_source")), "Content Source",
        choices = c("Manual text", "First + Last Name", "Team",
                    "ASU ID", "Email", "Event Name"),
        selected = source_default
      ),
      shiny::conditionalPanel(
        condition = paste0("input['", ns(paste0(fid, "_source")),
                           "'] == 'Manual text'"),
        shiny::textInput(ns(paste0(fid, "_manual")), "Text", value = "")
      ),
      shiny::fluidRow(
        shiny::column(6, shiny::selectInput(
          ns(paste0(fid, "_font")), "Font",
          choices = c("Inter", "Georgia", "Courier New", "Arial",
                      "Times New Roman"),
          selected = font_default
        )),
        shiny::column(6, shiny::selectInput(
          ns(paste0(fid, "_overflow")), "Text Overflow",
          choices = c("Shrink to fit", "Wrap (max 2 lines)"),
          selected = overflow_default
        ))
      ),
      shiny::fluidRow(
        shiny::column(4, shiny::sliderInput(
          ns(paste0(fid, "_size")), "Size",
          min = 8, max = 28, value = size_default, step = 1
        )),
        shiny::column(4, shiny::checkboxInput(
          ns(paste0(fid, "_bold")), "Bold", value = bold_default
        )),
        shiny::column(4, shiny::textInput(
          ns(paste0(fid, "_color")), "Color", value = color_default
        ))
      )
    ),
    shiny::hr()
  )
}

#' Validate an uploaded logo using extension, MIME type, size, and signature
#'
#' @param file_info Shiny file upload metadata.
#' @param max_bytes Numeric. Maximum accepted file size.
#' @return A list with `valid`, `mime`, and user-facing `message` fields.
validate_logo_upload <- function(file_info, max_bytes = 500 * 1024) {
  if (is.null(file_info) || !file.exists(file_info$datapath)) {
    return(list(valid = FALSE, mime = NULL, message = "Logo upload is missing."))
  }
  if (is.na(file_info$size) || file_info$size <= 0 || file_info$size > max_bytes) {
    return(list(
      valid = FALSE, mime = NULL,
      message = "Logo files must be between 1 byte and 500 KB."
    ))
  }

  ext <- tolower(tools::file_ext(file_info$name))
  declared <- ifelse(is.null(file_info$type), "", tolower(file_info$type))
  signature <- readBin(file_info$datapath, "raw", n = 8L)
  detected <- NULL
  if (length(signature) >= 8L && identical(
    as.integer(signature[1:8]), c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L)
  )) {
    detected <- "image/png"
  } else if (length(signature) >= 3L && identical(
    as.integer(signature[1:3]), c(255L, 216L, 255L)
  )) {
    detected <- "image/jpeg"
  } else if (length(signature) >= 6L && rawToChar(signature[1:6]) %in%
             c("GIF87a", "GIF89a")) {
    detected <- "image/gif"
  }

  expected <- c(png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg",
                gif = "image/gif")
  valid_ext <- ext %in% names(expected)
  valid_declared <- !nzchar(declared) || declared == "application/octet-stream" ||
    declared == detected
  valid <- valid_ext && !is.null(detected) && expected[[ext]] == detected &&
    valid_declared
  list(
    valid = isTRUE(valid), mime = detected,
    message = if (isTRUE(valid)) "" else
      "Logo content must match a PNG, JPEG, or GIF file extension."
  )
}

#' ID badge designer module UI
#'
#' @param id Character. The module namespace ID.
#' @return A `tagList` containing the badge designer interface.
mod_id_designer_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # -- Badge preview canvas (left) -----------------------------------------
      shiny::column(
        width = 7,
        bslib::card(
          class = "mb-3",
          bslib::card_header(
            class = "d-flex justify-content-between align-items-center",
            shiny::h5("Badge Preview", class = "mb-0"),
            shiny::selectInput(
              ns("preview_student"),
              label = shiny::tags$span(
                class = "visually-hidden", "Student shown in badge preview"
              ),
              choices = c("(Select a student)" = ""),
              selected = "",
              width = "250px"
            )
          ),
          bslib::card_body(
            class = "d-flex align-items-center justify-content-center",
            style = "min-height: 375px; background: #f8f9fa;",
            shiny::uiOutput(ns("badge_preview"))
          )
        )
      ),

      # -- Designer controls (right) -------------------------------------------
      shiny::column(
        width = 5,
        bslib::card(
          class = "mb-3",
          bslib::card_header(shiny::h5("Badge Settings", class = "mb-0")),
          bslib::card_body(
            style = "max-height: 700px; overflow-y: auto;",

            # Background color
            shiny::textInput(ns("bg_color"), "Background Color",
                             value = "#FFFFFF"),

            # Logo upload + size
            shiny::fileInput(
              ns("logo_upload"), "Upload Logo",
              accept = c("image/png", "image/jpeg", "image/gif")
            ),
            shiny::sliderInput(ns("logo_size_pct"), "Logo Size (% of badge width)",
                               min = 10, max = 50, value = 20, step = 1),

            shiny::hr(),
            shiny::h6("Text Fields (drag on preview to reposition)",
                       class = "fw-bold text-muted"),

            # Field 1 — Full Name
            field_controls_ui(ns, 1, label_default = "Full Name",
                              source_default = "First + Last Name",
                              size_default = 16L, bold_default = TRUE),

            # Field 2 — Team
            field_controls_ui(ns, 2, label_default = "Team",
                              source_default = "Team",
                              size_default = 12L, bold_default = FALSE,
                              color_default = "#333333"),

            # Field 3 — Event Name
            field_controls_ui(ns, 3, label_default = "Event",
                              source_default = "Event Name",
                              size_default = 11L, bold_default = FALSE,
                              color_default = "#747474",
                              enabled_default = TRUE),

            shiny::hr(),
            shiny::h6("QR Code", class = "fw-bold"),
            shiny::sliderInput(ns("qr_size_pct"), "QR Size (% of badge width)",
                               min = 15, max = 35, value = 25, step = 1),
            shiny::selectInput(
              ns("print_stock"), "Print Layout",
              choices = c(
                "Avery 5395 — 8 badges/sheet" = "avery_5395",
                "Credit-card 10-up — 10 badges/sheet" = "credit_card_10up"
              ),
              selected = "avery_5395"
            ),

            shiny::hr(),

            # Action buttons
            shiny::div(
              class = "d-grid gap-2",
              shiny::actionButton(
                ns("btn_save_template"),
                label = shiny::tagList(shiny::icon("save"), "Save Template"),
                class = "btn btn-primary"
              ),
              shiny::actionButton(
                ns("btn_reset_template"),
                label = shiny::tagList(shiny::icon("undo"), "Reset to Defaults"),
                class = "btn btn-outline-secondary"
              ),
              shiny::actionButton(
                ns("btn_print_all"),
                label = shiny::tagList(shiny::icon("print"), "Print All Badges"),
                class = "btn btn-outline-primary",
                onclick = "window.asuBadgePrintWindow = window.open('', '_blank');"
              ),
              shiny::downloadButton(
                ns("btn_download_html"),
                label = shiny::tagList(shiny::icon("download"),
                                       "Download Print File"),
                class = "btn btn-outline-secondary w-100"
              )
            )
          )
        )
      )
    ),

    # -- Mousemove-based drag and safe print-preview JavaScript ----------------
    shiny::tags$script(shiny::HTML(paste0('
      Shiny.addCustomMessageHandler("open-badge-print", function(message) {
        var blob = new Blob([message.html], {type: "text/html;charset=utf-8"});
        var url = URL.createObjectURL(blob);
        var preview = window.asuBadgePrintWindow;
        if (preview && !preview.closed) {
          preview.location = url;
        } else {
          preview = window.open(url, "_blank");
        }
        window.asuBadgePrintWindow = null;
        window.setTimeout(function() { URL.revokeObjectURL(url); }, 60000);
      });

      $(document).ready(function() {
        var ns = "', id, '-";
        var dragging = null;
        var canvas = null;
        var startX, startY, startLeft, startTop;

        $(document).on("mousedown", ".draggable-field", function(e) {
          e.preventDefault();
          dragging = $(this);
          canvas = dragging.closest(".badge-canvas-inner");
          if (!canvas.length) return;
          var offset = dragging.position();
          startX = e.clientX;
          startY = e.clientY;
          startLeft = offset.left;
          startTop = offset.top;
          dragging.css("cursor", "grabbing");
        });

        $(document).on("mousemove", function(e) {
          if (!dragging) return;
          e.preventDefault();
          var dx = e.clientX - startX;
          var dy = e.clientY - startY;
          var canvasW = canvas.width();
          var canvasH = canvas.height();
          var newLeft = Math.max(0, Math.min(startLeft + dx,
                                 canvasW - dragging.outerWidth()));
          var newTop  = Math.max(0, Math.min(startTop + dy,
                                 canvasH - dragging.outerHeight()));
          var xPct = (newLeft / canvasW * 100).toFixed(1);
          var yPct = (newTop  / canvasH * 100).toFixed(1);
          dragging.css({ left: xPct + "%", top: yPct + "%" });
        });

        $(document).on("mouseup", function(e) {
          if (!dragging) return;
          var canvasW = canvas.width();
          var canvasH = canvas.height();
          var pos = dragging.position();
          var xPct = (pos.left / canvasW * 100).toFixed(1);
          var yPct = (pos.top  / canvasH * 100).toFixed(1);
          var fieldId = dragging.attr("id").replace("drag_", "");

          // Send per-field position back to Shiny
          Shiny.setInputValue(ns + "drag_" + fieldId,
            {x: parseFloat(xPct), y: parseFloat(yPct)},
            {priority: "event"});

          dragging.css("cursor", "grab");
          dragging = null;
        });
      });
    ')))
  )
}

#' ID badge designer module server
#'
#' @param id Character. The module namespace ID.
#' @param active_event A `reactiveVal` holding the currently active event row
#'   or NULL.
#' @param data_version Shared reactive counter used to invalidate module caches.
#' @return NULL (invisible).
mod_id_designer_server <- function(id, active_event, data_version = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Default field configs
    default_fields <- list(
      list(id = "field1", label = "Full Name", enabled = TRUE,
           content_source = "First + Last Name", manual_text = "",
           font = "Inter", font_size = 16, bold = TRUE, color = "#000000",
           x_pct = 5, y_pct = 20, overflow = "Shrink to fit"),
      list(id = "field2", label = "Team", enabled = TRUE,
           content_source = "Team", manual_text = "",
           font = "Inter", font_size = 12, bold = FALSE, color = "#333333",
           x_pct = 5, y_pct = 38, overflow = "Shrink to fit"),
      list(id = "field3", label = "Event", enabled = TRUE,
           content_source = "Event Name", manual_text = "",
           font = "Inter", font_size = 11, bold = FALSE, color = "#747474",
           x_pct = 5, y_pct = 52, overflow = "Shrink to fit")
    )

    # =========================================================================
    # Reactive: positions (updated by drag events)
    # =========================================================================
    field_positions <- shiny::reactiveValues(
      field1_x = 5,  field1_y = 20,
      field2_x = 5,  field2_y = 38,
      field3_x = 5,  field3_y = 52,
      logo_x   = 3,  logo_y   = 3,
      qr_x     = 72, qr_y     = 55
    )

    # Handle per-field drag updates from mousemove JS
    shiny::observeEvent(input$drag_field1, {
      req(input$drag_field1)
      field_positions$field1_x <- input$drag_field1$x
      field_positions$field1_y <- input$drag_field1$y
    })
    shiny::observeEvent(input$drag_field2, {
      req(input$drag_field2)
      field_positions$field2_x <- input$drag_field2$x
      field_positions$field2_y <- input$drag_field2$y
    })
    shiny::observeEvent(input$drag_field3, {
      req(input$drag_field3)
      field_positions$field3_x <- input$drag_field3$x
      field_positions$field3_y <- input$drag_field3$y
    })
    shiny::observeEvent(input$drag_qr, {
      req(input$drag_qr)
      field_positions$qr_x <- input$drag_qr$x
      field_positions$qr_y <- input$drag_qr$y
    })
    shiny::observeEvent(input$drag_logo, {
      req(input$drag_logo)
      field_positions$logo_x <- input$drag_logo$x
      field_positions$logo_y <- input$drag_logo$y
    })

    # =========================================================================
    # Reactive: students for current event
    # =========================================================================
    students_data <- shiny::reactive({
      if (!is.null(data_version)) data_version()
      evt <- active_event()
      if (is.null(evt)) return(data.frame())
      get_students_for_event(event_id = evt$id)
    })

    # =========================================================================
    # Update student preview dropdown when event/students change
    # =========================================================================
    shiny::observe({
      df <- students_data()
      if (nrow(df) == 0L) {
        choices <- c("(No students)" = "")
      } else {
        labels <- paste0(df$last_name, ", ", df$first_name)
        choices <- stats::setNames(as.character(df$id), labels)
        choices <- c("(Select a student)" = "", choices)
      }
      shiny::updateSelectInput(session, "preview_student", choices = choices)
    })

    # =========================================================================
    # Stored logo as base64
    # =========================================================================
    logo_base64 <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$logo_upload, {
      req(input$logo_upload)
      tryCatch({
        validation <- validate_logo_upload(input$logo_upload)
        if (!validation$valid) {
          shiny::showNotification(validation$message, type = "error")
          return()
        }
        raw_bytes <- readBin(input$logo_upload$datapath, "raw",
                             file.info(input$logo_upload$datapath)$size)
        b64 <- base64enc::base64encode(raw_bytes)
        logo_base64(paste0("data:", validation$mime, ";base64,", b64))
      }, error = function(e) {
        shiny::showNotification("Failed to load logo image.", type = "error")
      })
    })

    # =========================================================================
    # Read field inputs into a list for one field
    # =========================================================================
    read_field_inputs <- function(n) {
      fid <- paste0("field", n)
      list(
        id             = fid,
        label          = input[[paste0(fid, "_label")]],
        enabled        = isTRUE(input[[paste0(fid, "_enabled")]]),
        content_source = input[[paste0(fid, "_source")]],
        manual_text    = input[[paste0(fid, "_manual")]],
        font           = input[[paste0(fid, "_font")]],
        font_size      = input[[paste0(fid, "_size")]],
        bold           = isTRUE(input[[paste0(fid, "_bold")]]),
        color          = input[[paste0(fid, "_color")]],
        x_pct          = field_positions[[paste0(fid, "_x")]],
        y_pct          = field_positions[[paste0(fid, "_y")]],
        overflow       = input[[paste0(fid, "_overflow")]]
      )
    }

    # =========================================================================
    # Build template list from current inputs
    # =========================================================================
    current_template <- shiny::reactive({
      evt <- active_event()
      event_name <- if (!is.null(evt)) evt$name else ""

      list(
        background_color = input$bg_color,
        logo_base64      = logo_base64(),
        logo_size_pct    = input$logo_size_pct,
        logo_x_pct       = field_positions$logo_x,
        logo_y_pct       = field_positions$logo_y,
        event_name       = event_name,
        fields           = lapply(1:3, read_field_inputs),
        qr_size_pct      = input$qr_size_pct,
        qr_x_pct         = field_positions$qr_x,
        qr_y_pct         = field_positions$qr_y,
        print_stock      = input$print_stock
      )
    })

    # =========================================================================
    # Load saved template when event changes
    # =========================================================================
    shiny::observeEvent(active_event(), {
      evt <- active_event()
      if (is.null(evt)) return()

      saved <- get_badge_template(event_id = evt$id)
      if (is.null(saved)) return()

      # Restore global settings
      if (!is.null(saved$background_color))
        shiny::updateTextInput(session, "bg_color", value = saved$background_color)
      if (is.character(saved$logo_base64) && length(saved$logo_base64) == 1L &&
          !is.na(saved$logo_base64) && nzchar(saved$logo_base64)) {
        logo_base64(saved$logo_base64)
      } else {
        logo_base64(NULL)
      }
      if (!is.null(saved$logo_size_pct))
        shiny::updateSliderInput(session, "logo_size_pct",
                                 value = saved$logo_size_pct)

      # Restore logo position
      if (!is.null(saved$logo_x_pct)) field_positions$logo_x <- saved$logo_x_pct
      if (!is.null(saved$logo_y_pct)) field_positions$logo_y <- saved$logo_y_pct

      # Restore field settings
      if (!is.null(saved$fields) && is.list(saved$fields)) {
        for (i in seq_along(saved$fields)) {
          if (i > 3) break
          f <- saved$fields[[i]]
          fid <- paste0("field", i)
          if (!is.null(f$label))
            shiny::updateTextInput(session, paste0(fid, "_label"), value = f$label)
          if (!is.null(f$enabled))
            shiny::updateCheckboxInput(session, paste0(fid, "_enabled"),
                                       value = isTRUE(f$enabled))
          if (!is.null(f$content_source))
            shiny::updateSelectInput(session, paste0(fid, "_source"),
                                     selected = f$content_source)
          if (!is.null(f$manual_text))
            shiny::updateTextInput(session, paste0(fid, "_manual"),
                                   value = f$manual_text)
          if (!is.null(f$font))
            shiny::updateSelectInput(session, paste0(fid, "_font"),
                                     selected = f$font)
          if (!is.null(f$font_size))
            shiny::updateSliderInput(session, paste0(fid, "_size"),
                                     value = f$font_size)
          if (!is.null(f$bold))
            shiny::updateCheckboxInput(session, paste0(fid, "_bold"),
                                       value = isTRUE(f$bold))
          if (!is.null(f$color))
            shiny::updateTextInput(session, paste0(fid, "_color"), value = f$color)
          if (!is.null(f$x_pct))
            field_positions[[paste0(fid, "_x")]] <- f$x_pct
          if (!is.null(f$y_pct))
            field_positions[[paste0(fid, "_y")]] <- f$y_pct
          if (!is.null(f$overflow))
            shiny::updateSelectInput(session, paste0(fid, "_overflow"),
                                     selected = f$overflow)
        }
      }

      # Restore QR settings
      if (!is.null(saved$qr_size_pct))
        shiny::updateSliderInput(session, "qr_size_pct", value = saved$qr_size_pct)
      if (!is.null(saved$qr_x_pct)) field_positions$qr_x <- saved$qr_x_pct
      if (!is.null(saved$qr_y_pct)) field_positions$qr_y <- saved$qr_y_pct
      if (!is.null(saved$print_stock)) {
        shiny::updateSelectInput(
          session, "print_stock", selected = saved$print_stock
        )
      }

      shiny::showNotification("Loaded saved badge template.",
                              type = "message", duration = 2)
    })

    # =========================================================================
    # Badge preview
    # =========================================================================
    output$badge_preview <- shiny::renderUI({
      evt <- active_event()
      if (is.null(evt)) {
        return(shiny::div(
          class = "text-center text-muted py-4",
          shiny::icon("id-card", class = "fa-3x mb-3"),
          shiny::p("No active event selected."),
          shiny::p("Open an event from the Events tab to design badges.")
        ))
      }

      template <- current_template()

      # Get preview student
      sid <- input$preview_student
      if (is.null(sid) || sid == "") {
        student <- data.frame(
          first_name = "Jane", last_name = "Doe",
          team = "Team Alpha", asu_id = "1234567890",
          email = "jdoe@asu.edu", custom_qr_code = "ASUEVENT-PREVIEW",
          stringsAsFactors = FALSE
        )
      } else {
        student <- get_student(student_id = as.integer(sid))
        if (is.null(student)) {
          student <- data.frame(
            first_name = "Jane", last_name = "Doe",
            team = "Team Alpha", asu_id = "1234567890",
            email = "jdoe@asu.edu", custom_qr_code = "ASUEVENT-PREVIEW",
            stringsAsFactors = FALSE
          )
        }
      }

      badge_html <- render_single_badge(student, template, 500L, 315L,
                                        edit_mode = TRUE)
      shiny::HTML(badge_html)
    })

    # =========================================================================
    # Save template
    # =========================================================================
    shiny::observeEvent(input$btn_save_template, {
      evt <- active_event()
      if (is.null(evt)) {
        shiny::showNotification("No active event selected.", type = "error")
        return()
      }

      template <- current_template()
      ok <- save_badge_template(event_id = evt$id, template_list = template)
      if (ok) {
        shiny::showNotification(
          paste0("Badge template saved for \"", evt$name, "\"."),
          type = "message", duration = 3
        )
      } else {
        shiny::showNotification("Failed to save template.", type = "error")
      }
    })

    # =========================================================================
    # Reset to defaults
    # =========================================================================
    shiny::observeEvent(input$btn_reset_template, {
      shiny::updateTextInput(session, "bg_color", value = "#FFFFFF")
      shiny::updateSliderInput(session, "logo_size_pct", value = 20)
      logo_base64(NULL)

      field_positions$logo_x <- 3
      field_positions$logo_y <- 3
      field_positions$qr_x   <- 72
      field_positions$qr_y   <- 55

      for (i in 1:3) {
        d <- default_fields[[i]]
        fid <- paste0("field", i)
        shiny::updateTextInput(session, paste0(fid, "_label"), value = d$label)
        shiny::updateCheckboxInput(session, paste0(fid, "_enabled"),
                                   value = d$enabled)
        shiny::updateSelectInput(session, paste0(fid, "_source"),
                                 selected = d$content_source)
        shiny::updateTextInput(session, paste0(fid, "_manual"), value = "")
        shiny::updateSelectInput(session, paste0(fid, "_font"),
                                 selected = d$font)
        shiny::updateSliderInput(session, paste0(fid, "_size"),
                                 value = d$font_size)
        shiny::updateCheckboxInput(session, paste0(fid, "_bold"),
                                   value = d$bold)
        shiny::updateTextInput(session, paste0(fid, "_color"), value = d$color)
        shiny::updateSelectInput(session, paste0(fid, "_overflow"),
                                 selected = d$overflow)
        field_positions[[paste0(fid, "_x")]] <- d$x_pct
        field_positions[[paste0(fid, "_y")]] <- d$y_pct
      }

      shiny::updateSliderInput(session, "qr_size_pct", value = 25)
      shiny::updateSelectInput(session, "print_stock", selected = "avery_5395")

      shiny::showNotification("Reset to default settings.",
                              type = "message", duration = 2)
    })

    # =========================================================================
    # Print all badges — open in new browser tab
    # =========================================================================
    shiny::observeEvent(input$btn_print_all, {
      evt <- active_event()
      if (is.null(evt)) {
        shiny::showNotification("No active event selected.", type = "error")
        return()
      }

      students <- students_data()
      if (nrow(students) == 0L) {
        shiny::showNotification("No students to print badges for.",
                                type = "warning")
        return()
      }

      template <- current_template()
      html_content <- render_print_sheet(students, template)

      # Send the generated document directly to this browser session. Keeping
      # badge HTML out of www/ prevents student data from becoming a public URL.
      session$sendCustomMessage(
        "open-badge-print",
        list(html = html_content)
      )

      shiny::showNotification(
        paste0("Printing ", nrow(students),
               " badge(s). Check your new browser tab."),
        type = "message", duration = 4
      )
    })

    # =========================================================================
    # Download print file
    # =========================================================================
    output$btn_download_html <- shiny::downloadHandler(
      filename = function() {
        evt <- active_event()
        ename <- if (!is.null(evt)) gsub("[^a-zA-Z0-9]", "_", evt$name) else "badges"
        paste0(ename, "_badges_", Sys.Date(), ".html")
      },
      content = function(file) {
        evt <- active_event()
        if (is.null(evt)) {
          writeLines("<html><body><p>No active event.</p></body></html>", file)
          return()
        }
        students <- students_data()
        if (nrow(students) == 0L) {
          writeLines("<html><body><p>No students for this event.</p></body></html>",
                     file)
          return()
        }
        template <- current_template()
        html_content <- render_print_sheet(students, template)
        writeLines(html_content, file)
      }
    )

  })
}
