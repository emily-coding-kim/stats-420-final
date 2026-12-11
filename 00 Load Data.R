# =============================================================================
# 00 Load Data.R
# Shared setup sourced by every script: paths, plus helpers that load the raw
# data (once per session) and the most recent cleaned data.
# Each person only edits the settings below.
#
# Run with the project folder as working directory (setwd() or an RStudio
# project), or set any of the path variables yourself before sourcing this
# file to override the defaults.
# =============================================================================

library(data.table)

# ---- Settings: edit for your machine ----------------------------------------
if (!exists("DATA_PATH")) DATA_PATH <- "export.csv"                     # raw event log
if (!exists("DICT_PATH")) DICT_PATH <- "event-definitions.csv"          # data dictionary
if (!exists("OUT_DIR"))   OUT_DIR   <- "Clean Fingerhut Data 20261210"  # cleaned data + results
if (!exists("PAPER_DIR")) PAPER_DIR <- "paper"                          # figures and tables

dir.create(OUT_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(PAPER_DIR, showWarnings = FALSE, recursive = TRUE)

# ---- Raw data ---------------------------------------------------------------
# Reads DATA_PATH into the global `raw_data` the first time it is called, and
# returns the copy already in memory after that (the file is several GB).
# To force a re-read, run rm(raw_data) first.
load_raw_data <- function() {
  if (!exists("raw_data", envir = .GlobalEnv, inherits = FALSE)) {
    dt <- fread(DATA_PATH)
    if (!inherits(dt$event_timestamp, "POSIXct")) {
      dt[, event_timestamp := as.POSIXct(event_timestamp, tz = "UTC")]
    }
    assign("raw_data", dt, envir = .GlobalEnv)
  }
  get("raw_data", envir = .GlobalEnv)
}

# ---- Cleaned data -----------------------------------------------------------
# Returns the most recent cleaned data: the object `obj` if this R session
# created it (e.g. df_clean from the cleaning script), otherwise the file saved
# in OUT_DIR by the last run.
#   copy = TRUE  : returns a copy, so the script may edit it by reference (:=)
#                  without changing the shared object
#   copy = FALSE : saves memory; use only when the script never edits it in
#                  place (reading, or merge() into a new object, is fine)
get_clean <- function(obj, file, copy = TRUE) {
  x <- if (exists(obj, envir = .GlobalEnv, inherits = FALSE)) {
    get(obj, envir = .GlobalEnv)
  } else {
    path <- file.path(OUT_DIR, file)
    if (!file.exists(path)) stop(path, " not found. Run the scripts in README.md order first.")
    readRDS(path)
  }
  if (copy && is.data.table(x)) copy(x) else x
}
