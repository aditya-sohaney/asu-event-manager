# =============================================================================
# File: R/ui_theme.R
# Purpose: ASU brand theme constants and bslib theme builder
# Author: ASU SoMSS
# Last Modified: May 2026
# =============================================================================

# -- ASU Brand Colors ----------------------------------------------------------

ASU_MAROON  <- "#8C1D40"
ASU_GOLD    <- "#FFC627"
ASU_DARK    <- "#191919"
ASU_GRAY    <- "#747474"
ASU_LIGHT   <- "#F5F5F5"

# -- Status Colors -------------------------------------------------------------

STATUS_SUCCESS <- "#28A745"
STATUS_WARNING <- "#FFC107"
STATUS_DANGER  <- "#DC3545"
STATUS_INFO    <- "#17A2B8"

#' Build the ASU-branded bslib theme
#'
#' @return A `bslib::bs_theme` object configured with ASU brand colors,
#'   Bootstrap 5, and the Inter font family.
#' @details Used in app.R as the `theme` argument to `bslib::page_navbar()`.
build_asu_theme <- function() {
  bslib::bs_theme(
    version   = 5,
    primary   = ASU_MAROON,
    secondary = ASU_GOLD,
    success   = STATUS_SUCCESS,
    danger    = STATUS_DANGER,
    warning   = STATUS_WARNING,
    info      = STATUS_INFO,
    bg        = "#FFFFFF",
    fg        = ASU_DARK,
    base_font = bslib::font_google("Inter"),
    heading_font = bslib::font_google("Inter")
  ) |>
    bslib::bs_add_rules(
      paste0(
        ".navbar { background-color: ", ASU_MAROON, " !important; }",
        ".navbar .navbar-brand, .navbar .nav-link { color: #FFFFFF !important; }",
        ".navbar .nav-link:hover { color: ", ASU_GOLD, " !important; }",
        ".navbar .nav-link.active { color: ", ASU_GOLD, " !important; ",
        "border-bottom: 2px solid ", ASU_GOLD, "; }"
      )
    )
}
