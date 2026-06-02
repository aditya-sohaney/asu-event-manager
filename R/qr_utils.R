# =============================================================================
# File: R/qr_utils.R
# Purpose: QR code string generation and base64 PNG encoding for student
#          badges and check-in codes.
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

#' Generate a unique QR code string for a student
#'
#' @param event_id Integer. The event ID.
#' @param student_id Integer. The student ID.
#' @return A character string in the format "ASUEVENT-{eid}-{sid}-{rand6}".
#' @examples
#' generate_qr_string(3, 142)
#' # e.g. "ASUEVENT-3-142-K9X2MF"
generate_qr_string <- function(event_id, student_id) {
  rand_chars <- paste0(
    sample(c(LETTERS, 0:9), 6, replace = TRUE),
    collapse = ""
  )
  paste0("ASUEVENT-", event_id, "-", student_id, "-", rand_chars)
}

#' Generate a base64-encoded PNG of a QR code
#'
#' @param qr_string Character. The string to encode as a QR code.
#' @param size Integer. Width/height of the output image in pixels. Default 300.
#' @return A character string containing a base64 data URI
#'   ("data:image/png;base64,...") suitable for use in an HTML `<img>` tag.
#' @details Uses the {qrcode} package to create the QR matrix, renders it
#'   to a temporary PNG via `grDevices`, reads and base64-encodes it, then
#'   cleans up the temp file.
generate_qr_png_base64 <- function(qr_string, size = 300L) {
  tryCatch({
    qr_mat <- qrcode::qr_code(qr_string)

    tmp <- tempfile(fileext = ".png")
    on.exit(unlink(tmp), add = TRUE)

    grDevices::png(tmp, width = size, height = size, bg = "white")
    graphics::par(mar = c(0, 0, 0, 0))
    plot(qr_mat, col = c("white", "black"))
    grDevices::dev.off()

    raw_bytes <- readBin(tmp, "raw", file.info(tmp)$size)
    b64 <- base64enc::base64encode(raw_bytes)
    paste0("data:image/png;base64,", b64)
  }, error = function(e) {
    warning("[qr_utils.R] generate_qr_png_base64 failed: ", conditionMessage(e))
    ""
  })
}

#' Generate both the QR string and base64 PNG for a student
#'
#' @param event_id Integer. The event ID.
#' @param student_id Integer. The student ID.
#' @param qr_string Character or NULL. If the student already has a
#'   `custom_qr_code` stored in the DB, pass it here to reuse. If NULL, a
#'   new string is generated via `generate_qr_string()`.
#' @param field_values Named list or NULL. If provided, encodes the field
#'   values as a JSON string for the QR code instead of using
#'   `generate_qr_string()`. Keys are short field IDs (e.g. "f1", "f2").
#' @param size Integer. Image pixel dimension. Default 300.
#' @return A named list with:
#'   \describe{
#'     \item{qr_string}{Character. The QR code text value.}
#'     \item{qr_base64}{Character. The data URI of the PNG image.}
#'   }
generate_student_qr <- function(event_id, student_id, qr_string = NULL,
                                field_values = NULL, size = 300L) {
  if (!is.null(field_values) && length(field_values) > 0) {
    qr_string <- as.character(
      jsonlite::toJSON(field_values, auto_unbox = TRUE)
    )
  } else if (is.null(qr_string) || is.na(qr_string) ||
             nchar(qr_string) == 0L) {
    qr_string <- generate_qr_string(event_id, student_id)
  }
  list(
    qr_string = qr_string,
    qr_base64 = generate_qr_png_base64(qr_string, size = size)
  )
}
