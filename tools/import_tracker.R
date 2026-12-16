# ---------------------------------------------------------------------------
# Convert a migration tracker workbook into the dashboard's scope baseline.
#
# Edit the CONFIGURATION block below, then run the whole file: source it in
# RStudio, or Rscript tools/import_tracker.R. There are no command-line
# options.
#
# The baseline is the agreed list of applications the review is accountable
# for. The dashboard tracks every row in it, including GUIDs the platform no
# longer has - those are reported as Deleted rather than quietly leaving the
# totals.
#
# The workbook is expected to have one sheet per phase, each with a header row
# somewhere near the top (tracker sheets usually carry a title and a count
# above it) and a column holding the content GUID. Headings are matched
# loosely, so "Source GUID", "source_guid" and "GUID" are all understood.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

# The tracker workbook to read.
TRACKER_FILE <- "~/Downloads/Migration_Tracker.xlsx"

# The full baseline, written locally. It holds real application names, owners
# and e-mail addresses, so it is ignored by git and left out of deployment
# bundles.
OUTPUT_CSV <- file.path("data", "scope_baseline.csv")

# An identifier-only companion is always written beside it: GUIDs and phases,
# nothing that names a person or an application, so it is safe to commit and
# to ship. Without it a deployed app has no scope at all and silently falls
# back to reporting the catalog, which is the count that hides deleted
# applications.
OUTPUT_JSON <- file.path("data", "scope_app_ids.json")

# TRUE also writes application names into that committed JSON, which makes a
# deleted application readable instead of a bare GUID. Check what it writes
# first: application names are not reliably neutral, and this script warns
# about any containing an at-sign.
INCLUDE_NAMES_IN_JSON <- FALSE

# TRUE publishes the whole baseline - names, owners, addresses and outreach -
# to the pin named below. That is how a deployed app shows real names without
# any of them being committed: the data lives on the Connect server, read with
# the credential the dashboard already holds.
WRITE_TO_PIN <- FALSE

# Taken from the environment. CONNECT_BASELINE_PIN names the pin, and on a
# Connect board it has to be "<your username>/<something>".
SERVER <- Sys.getenv("CONNECT_SERVER", unset = "")
API_KEY <- Sys.getenv("CONNECT_API_KEY", unset = "")
BASELINE_PIN <- Sys.getenv("CONNECT_BASELINE_PIN", unset = "")

# ---------------------------------------------------------------------------


main <- function() {

  here <- tryCatch(dirname(sub("--file=", "",
                               grep("--file=", commandArgs(FALSE), value = TRUE)[1])),
                   error = function(e) NA_character_)
  if (is.na(here) || !nzchar(here)) here <- "tools"
  lib <- file.path(dirname(here), "R")
  if (!dir.exists(lib)) lib <- "R"
  if (!dir.exists(lib)) {
    stop("Run this from the project, so that R/ can be found.", call. = FALSE)
  }
  for (f in sort(list.files(lib, pattern = "[.][Rr]$", full.names = TRUE))) source(f)

  infile <- path.expand(TRACKER_FILE)
  if (!file.exists(infile)) {
    stop("No such file: ", infile, "\nSet TRACKER_FILE at the top of this file.",
         call. = FALSE)
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("The readxl package is needed to read a workbook: install.packages('readxl')",
         call. = FALSE)
  }

  # A phase name per sheet: the sheet name with any "Phase N - " prefix
  # removed, so "Phase 2 - Zero Usage" becomes "Zero usage".
  phase_of <- function(sheet) {
    s <- trimws(sub("^[[:space:]]*phase[[:space:]]*[0-9]+[[:space:]]*[-:][[:space:]]*", "",
                    sheet, ignore.case = TRUE))
    if (!nzchar(s)) return(sheet)
    paste0(toupper(substr(s, 1, 1)), tolower(substr(s, 2, nchar(s))))
  }

  # Tracker sheets put a title and a count above the real header, so find the
  # row that actually names the columns rather than assuming row one.
  read_sheet <- function(path, sheet, max_skip = 8L) {
    for (skip in seq.int(0L, max_skip)) {
      d <- suppressMessages(tryCatch(
        as.data.frame(readxl::read_excel(path, sheet = sheet, skip = skip,
                                         .name_repair = "minimal")),
        error = function(e) NULL))
      if (is.null(d) || !ncol(d)) next
      names(d)[is.na(names(d))] <- ""
      have <- normalise_header(names(d))
      if (any(have %in% normalise_header(BASELINE_ALIASES$source_guid)) &&
          any(have %in% normalise_header(BASELINE_ALIASES$app_name))) {
        d <- d[, nzchar(trimws(names(d))), drop = FALSE]
        # Dates arrive as POSIXct; the baseline stores everything as text.
        d[] <- lapply(d, function(v) {
          if (inherits(v, c("POSIXct", "POSIXt", "Date"))) format(v, "%Y-%m-%d")
          else as.character(v)
        })
        return(d)
      }
    }
    NULL
  }

  sheets <- readxl::excel_sheets(infile)
  pieces <- list()
  for (s in sheets) {
    d <- read_sheet(infile, s)
    if (is.null(d)) {
      message(sprintf("  %-32s skipped (no GUID and name columns found)", s))
      next
    }
    d$phase <- phase_of(s)
    d$phase_order <- length(pieces) + 1L
    rows <- coerce_baseline(d)
    message(sprintf("  %-32s %4d applications", s, nrow(rows)))
    if (nrow(rows)) pieces[[s]] <- rows
  }
  if (!length(pieces)) {
    stop("No sheet held both a GUID column and an application name.", call. = FALSE)
  }

  baseline <- do.call(rbind, pieces)
  rownames(baseline) <- NULL
  dupes <- sum(duplicated(baseline$source_guid))
  baseline <- baseline[!duplicated(baseline$source_guid), , drop = FALSE]

  dir.create(dirname(OUTPUT_CSV), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(baseline, OUTPUT_CSV, row.names = FALSE, na = "", fileEncoding = "UTF-8")

  message("")
  message(sprintf("Baseline written to %s", normalizePath(OUTPUT_CSV, winslash = "/")))
  message(sprintf("  applications : %d", nrow(baseline)))
  if (dupes) message(sprintf("  duplicates dropped: %d", dupes))
  message(sprintf("  phases       : %s",
                  paste(sprintf("%s (%d)", names(table(baseline$phase)),
                                as.integer(table(baseline$phase))), collapse = ", ")))
  bad <- sum(!grepl("^[0-9a-fA-F-]{36}$", baseline$source_guid))
  if (bad) {
    message(sprintf("  WARNING: %d GUIDs are not the expected 36-character form", bad))
  }

  # --- the identifier-only companion ----------------------------------------

  ids <- lapply(seq_len(nrow(baseline)), function(i) {
    row <- list(source_guid = baseline$source_guid[i], phase = baseline$phase[i],
                phase_order = baseline$phase_order[i])
    if (isTRUE(INCLUDE_NAMES_IN_JSON)) row$app_name <- baseline$app_name[i]
    row
  })
  dir.create(dirname(OUTPUT_JSON), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(
    list(description = paste("Migration scope: every application the review is accountable for.",
                             if (isTRUE(INCLUDE_NAMES_IN_JSON))
                               "Identifiers and application names - no owners or addresses."
                             else "Identifiers only - no names, owners or addresses."),
         generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
         count = nrow(baseline), applications = ids),
    OUTPUT_JSON, auto_unbox = TRUE, pretty = TRUE)

  message("")
  message(sprintf("Identifier list written to %s (%d applications)",
                  normalizePath(OUTPUT_JSON, winslash = "/"), nrow(baseline)))
  if (isTRUE(INCLUDE_NAMES_IN_JSON)) {
    message("  Includes application names. No owners or addresses.")
    # Application names are not reliably neutral: teams name content after
    # systems, vendors, protocols and sometimes people.
    risky <- unique(baseline$app_name[grepl("@", baseline$app_name)])
    message("")
    message("  Check before committing: application names are written into this file.")
    if (length(risky)) {
      message(sprintf("  %d of them contain an at-sign, for example: %s",
                      length(risky), paste(utils::head(risky, 3), collapse = ", ")))
    }
    message("  Set INCLUDE_NAMES_IN_JSON <- FALSE for GUIDs and phases only.")
  } else {
    message("  GUIDs and phases only. Set INCLUDE_NAMES_IN_JSON <- TRUE to add names.")
  }

  message("")
  message(sprintf("%s holds real application names, owners and e-mail addresses.",
                  basename(OUTPUT_CSV)))
  message("It is ignored by git by default; keep it that way unless your team decides otherwise.")

  # --- publishing to the pin ------------------------------------------------

  if (!isTRUE(WRITE_TO_PIN)) return(invisible(baseline))

  if (!nzchar(BASELINE_PIN)) {
    stop("WRITE_TO_PIN needs CONNECT_BASELINE_PIN to name the pin to write to.",
         call. = FALSE)
  }
  Sys.setenv(CONNECT_SERVER = SERVER, CONNECT_API_KEY = API_KEY,
             CONNECT_BASELINE_PIN = BASELINE_PIN)
  cfg <- app_config()
  if (!isTRUE(cfg$pins_available)) {
    stop("WRITE_TO_PIN needs the pins package: install.packages('pins')", call. = FALSE)
  }
  message("")
  message(sprintf("Writing %d applications to %s ...", nrow(baseline),
                  pin_board_describe(cfg)))
  baseline_store(cfg)$write(baseline)
  back <- baseline_store(cfg)$read()
  message(sprintf("  pin '%s' now holds %d applications (%d with an application name).",
                  pin_name(cfg, BASELINE_PIN), nrow(back), sum(has_text(back$app_name))))
  message("  Set CONNECT_BASELINE_PIN on the deployed content to read it.")
  invisible(baseline)
}

main()
