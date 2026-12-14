################################################################################
# Title: Shared Pipeline Utilities
# Purpose:
#   Provides consistent project-root resolution, UTF-8 text cleaning,
#   and safe non-interactive notification helpers.
################################################################################

library(here)
library(stringi)
library(stringr)

#' Resolve the LAPSE_pipeline root directory regardless of caller CWD
get_pipeline_root <- function() {
  if (file.exists("LAPSE_pipeline.Rproj")) {
    return(normalizePath(".", winslash = "/"))
  }
  if (dir.exists("LAPSE_pipeline") && file.exists(file.path("LAPSE_pipeline", "LAPSE_pipeline.Rproj"))) {
    return(normalizePath("LAPSE_pipeline", winslash = "/"))
  }
  h <- here::here()
  if (file.exists(file.path(h, "LAPSE_pipeline.Rproj"))) {
    return(normalizePath(h, winslash = "/"))
  }
  if (file.exists(file.path(h, "LAPSE_pipeline", "LAPSE_pipeline.Rproj"))) {
    return(normalizePath(file.path(h, "LAPSE_pipeline"), winslash = "/"))
  }
  stop("Could not locate LAPSE_pipeline.Rproj.")
}

#' Ensure working directory and here::here() point to LAPSE_pipeline
init_pipeline_root <- function() {
  root <- get_pipeline_root()
  if (normalizePath(getwd(), winslash = "/") != root) {
    setwd(root)
  }
  suppressMessages(here::i_am("LAPSE_pipeline.Rproj"))
  invisible(root)
}

#' Clean legislative text while preserving valid UTF-8 / ASCII punctuation
clean_legislative_text <- function(text) {
  if (length(text) == 0) return(character(0))
  out <- stri_enc_toutf8(text)
  # Fix common double-encoded UTF-8 non-breaking spaces / mojibake
  out <- gsub("\u00c3\u0082\u00a0|\u00c2\u00a0|\u00a0", " ", out, perl = TRUE)
  # Normalize smart quotes and dashes to clean ASCII equivalents
  out <- stri_replace_all_fixed(
    out,
    c("\u2018", "\u2019", "\u201c", "\u201d", "\u2013", "\u2014", "\u2026"),
    c("'", "'", "\"", "\"", "-", "-", "..."),
    vectorize_all = FALSE
  )
  out <- gsub("[[:cntrl:]]+", " ", out)
  str_squish(out)
}

#' Play completion sound only in interactive R sessions
notify_done <- function() {
  if (interactive() && requireNamespace("beepr", quietly = TRUE)) {
    try(beepr::beep(sound = 1), silent = TRUE)
  }
}
