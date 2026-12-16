# ---------------------------------------------------------------------------
# Convert a migration tracker workbook into the dashboard's scope baseline.
#
#   Rscript tools/import_tracker.R <tracker.xlsx> [out.csv]
#
# The baseline is the agreed list of applications the review is accountable
# for. The dashboard tracks every row in it, including GUIDs the platform no
# longer has - those are reported as Deleted rather than quietly dropped from
# the totals.
#
# The workbook is expected to have one sheet per phase, each with a header row
# somewhere in the first few rows (tracker sheets usually carry a title and a
# count above it) and a column holding the content GUID. Headings are matched
# loosely, so "Source GUID", "source_guid" and "GUID" are all understood.
# ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
with_names <- "--with-names" %in% args
args <- args[args != "--with-names"]
to_pin <- "--pin" %in% args
args <- args[args != "--pin"]
if (!length(args)) {
  stop(paste("Usage: Rscript tools/import_tracker.R <tracker.xlsx> [out.csv]",
             "[--with-names] [--pin]"),
       call. = FALSE)
}
infile <- args[1]
outfile <- if (length(args) > 1) args[2] else file.path("data", "scope_baseline.csv")

if (!file.exists(infile)) stop("No such file: ", infile, call. = FALSE)
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("The readxl package is needed to read a workbook: install.packages('readxl')",
       call. = FALSE)
}

root <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1]))
if (is.na(root) || !nzchar(root)) root <- "tools"
for (f in sort(list.files(file.path(dirname(root), "R"), pattern = "[.][Rr]$",
                          full.names = TRUE))) {
  source(f)
}

# A phase name for each sheet: the sheet name with any "Phase N - " prefix
# removed, so "Phase 2 - Zero Usage" becomes "Zero usage".
phase_of <- function(sheet) {
  s <- trimws(sub("^\\s*phase\\s*[0-9]+\\s*[-:]\\s*", "", sheet, ignore.case = TRUE))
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
      # Dates arrive as POSIXct; everything is stored as text in the baseline.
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

if (!length(pieces)) stop("No sheet held both a GUID column and an application name.",
                          call. = FALSE)

baseline <- do.call(rbind, pieces)
rownames(baseline) <- NULL
dupes <- sum(duplicated(baseline$source_guid))
baseline <- baseline[!duplicated(baseline$source_guid), , drop = FALSE]

dir.create(dirname(outfile), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(baseline, outfile, row.names = FALSE, na = "", fileEncoding = "UTF-8")

message("")
message(sprintf("Baseline written to %s", normalizePath(outfile, winslash = "/")))
message(sprintf("  applications : %d", nrow(baseline)))
if (dupes) message(sprintf("  duplicates dropped: %d", dupes))
message(sprintf("  phases       : %s",
                paste(sprintf("%s (%d)", names(table(baseline$phase)),
                              as.integer(table(baseline$phase))), collapse = ", ")))
bad <- sum(!grepl("^[0-9a-fA-F-]{36}$", baseline$source_guid))
if (bad) {
  message(sprintf("  WARNING: %d GUIDs are not the expected 36-character form", bad))
}
# Also write an identifier-only companion. It carries no names, owners or
# addresses - just opaque GUIDs and the phase each one belongs to - so it can
# be committed and shipped in a deployment bundle. Without it a deployed app
# has no scope at all and silently falls back to reporting the catalog, which
# is exactly the count that hides deleted applications.
idfile <- file.path(dirname(outfile), "scope_app_ids.json")
# --with-names also writes the application name, which makes a deleted
# application readable in the dashboard instead of a bare GUID, at the cost
# of putting internal application names in a committed file. Owners,
# addresses and outreach are never written here either way.
ids <- lapply(seq_len(nrow(baseline)), function(i) {
  row <- list(source_guid = baseline$source_guid[i],
              phase = baseline$phase[i],
              phase_order = baseline$phase_order[i])
  if (with_names) row$app_name <- baseline$app_name[i]
  row
})
jsonlite::write_json(
  list(description = paste("Migration scope: every application the review is accountable for.",
                           if (with_names)
                             "Identifiers and application names - no owners or addresses."
                           else "Identifiers only - no names, owners or addresses."),
       generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
       count = nrow(baseline),
       applications = ids),
  idfile, auto_unbox = TRUE, pretty = TRUE)

message("")
message(sprintf("Identifier list written to %s (%d applications)",
                normalizePath(idfile, winslash = "/"), nrow(baseline)))
message(if (with_names) "  Includes application names. No owners or addresses."
        else "  GUIDs and phases only. Re-run with --with-names to include application names.")
message("")
if (with_names) {
  # Application names are not reliably neutral. Teams name content after
  # systems, vendors, protocols and sometimes people, and a name carrying an
  # address or an organisation is not something to commit by accident.
  risky <- unique(baseline$app_name[grepl("@", baseline$app_name)])
  message("")
  message("  Check before committing: application names are written into this file.")
  if (length(risky)) {
    message(sprintf("  %d of them contain an at-sign, for example: %s",
                    length(risky), paste(utils::head(risky, 3), collapse = ", ")))
  }
  message("  Re-run without --with-names for GUIDs and phases only.")
}
message(sprintf("%s holds real application names, owners and e-mail addresses.", basename(outfile)))
message("It is ignored by git by default; keep it that way unless your team decides otherwise.")

# --pin publishes the whole baseline - names, owners, addresses and outreach
# - to the pin the dashboard reads. That is how a deployed app shows real
# application names without any of them being committed: the data lives on
# the Connect server, under the same credential the dashboard already uses.
if (to_pin) {
  cfg <- app_config()
  if (!has_text(cfg$baseline_pin)) {
    stop("--pin needs CONNECT_BASELINE_PIN to name the pin to write to.", call. = FALSE)
  }
  if (!isTRUE(cfg$pins_available)) {
    stop("--pin needs the pins package: install.packages('pins')", call. = FALSE)
  }
  message("")
  message(sprintf("Writing %d applications to %s ...", nrow(baseline),
                  pin_board_describe(cfg)))
  baseline_store(cfg)$write(baseline)
  back <- baseline_store(cfg)$read()
  message(sprintf("  pin '%s' now holds %d applications (%d with an owner name).",
                  pin_name(cfg, cfg$baseline_pin), nrow(back),
                  sum(has_text(back$app_name))))
  message("  Set CONNECT_BASELINE_PIN on the deployed content to read it.")
}
