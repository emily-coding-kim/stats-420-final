# Shared setup sourced by every script: paths and data loaders.
# Run with the project folder as working directory; set any path variable before sourcing to override it.

library(data.table)

# Settings: edit for your machine
if (!exists("DATA_PATH")) DATA_PATH <- "export.csv"                     # raw event log
if (!exists("DICT_PATH")) DICT_PATH <- "event-definitions.csv"          # data dictionary
if (!exists("OUT_DIR"))   OUT_DIR   <- "Clean Fingerhut Data 20261210"  # cleaned data and results
if (!exists("PAPER_DIR")) PAPER_DIR <- "paper"                          # figures and tables

dir.create(OUT_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(PAPER_DIR, showWarnings = FALSE, recursive = TRUE)

# Raw data: read once per session into raw_data (file is several GB); rm(raw_data) to force a re-read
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

# Cleaned data: use obj if it exists in this session, otherwise read file from OUT_DIR.
# copy = TRUE if the script edits it by reference (:=); copy = FALSE saves memory when it doesn't.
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
