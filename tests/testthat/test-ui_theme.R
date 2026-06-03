# =============================================================================
# Tests for R/ui_theme.R
# =============================================================================

# -- ASU Brand Color Constants -------------------------------------------------

test_that("ASU_MAROON is the correct hex color", {
  expect_equal(ASU_MAROON, "#8C1D40")
})

test_that("ASU_GOLD is the correct hex color", {
  expect_equal(ASU_GOLD, "#FFC627")
})

test_that("ASU_DARK is the correct hex color", {
  expect_equal(ASU_DARK, "#191919")
})

test_that("ASU_GRAY is the correct hex color", {
  expect_equal(ASU_GRAY, "#747474")
})

test_that("ASU_LIGHT is the correct hex color", {
  expect_equal(ASU_LIGHT, "#F5F5F5")
})

# -- Status Color Constants ----------------------------------------------------

test_that("STATUS_SUCCESS is green", {
  expect_equal(STATUS_SUCCESS, "#28A745")
})

test_that("STATUS_WARNING is yellow/amber", {
  expect_equal(STATUS_WARNING, "#FFC107")
})

test_that("STATUS_DANGER is red", {
  expect_equal(STATUS_DANGER, "#DC3545")
})

test_that("STATUS_INFO is teal/blue", {
  expect_equal(STATUS_INFO, "#17A2B8")
})

# -- build_asu_theme -----------------------------------------------------------

test_that("build_asu_theme returns a bs_theme object", {
  theme <- build_asu_theme()
  expect_s3_class(theme, "bs_theme")
})

test_that("build_asu_theme uses Bootstrap 5", {
  theme <- build_asu_theme()
  version <- bslib::theme_version(theme)
  expect_equal(as.character(version), "5")
})
