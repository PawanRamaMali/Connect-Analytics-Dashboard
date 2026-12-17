# ---------------------------------------------------------------------------
# Read the whole estate from the API and write it to the dashboard's pins.
#
# Edit the CONFIGURATION block below, then run the whole file: source it in
# RStudio, or Rscript tools/build_pins.R. There are no command-line options.
#
# This is the same read the dashboard does, run from somewhere that has the
# time and the scope baseline for it. It writes three pins:
#
#   <pin>                the whole inventory - every application, its owner,
#                        its status and its recorded usage, reconciled against
#                        the agreed scope. A list of tables, because that is
#                        what the dashboard reads back, so on its own it
#                        previews as one record rather than as an estate
#   <pin>-history        one row per run: how the estate was split by status
#                        at that moment, which is what the progress chart
#                        plots. One run, one row
#   <pin>-applications   the same applications as one flat table, one row
#                        each, in the columns of the tracker workbook. This is
#                        the one to open if you want to read the list
#
# Why run it here rather than letting the deployed app do it: a full read of a
# large estate takes minutes, the scope baseline usually only exists on the
# machine that has the tracker, and the history is only as useful as it is
# regular. Run this on a schedule and the dashboard opens instantly on a
# snapshot every viewer shares, with a trend line behind it.
#
# It reads with GET and writes only to pins. It never deploys, never changes
# permissions, never deletes, and never locks anything.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

# The pin to write the snapshot to. On Connect a pin is named
# "<your username>/<something>", and a name without the username in front of
# it will not resolve. Replace the whole line with a literal if you prefer:
#   SNAPSHOT_PIN <- "jane.doe/connect-analytics-snapshot"
SNAPSHOT_PIN <- Sys.getenv("CONNECT_SNAPSHOT_PIN", unset = "")

# How far back to read usage, in days (1-730). The longer the window, the
# longer the read.
LOOKBACK_DAYS <- Sys.getenv("CONNECT_USAGE_LOOKBACK_DAYS", unset = "90")

# FALSE skips the usage endpoints entirely, which makes the read much faster
# on a large estate. The activity columns then read "Usage unavailable"
# rather than a misleading zero.
FETCH_USAGE <- TRUE

# How many history points to keep. The oldest are dropped past this.
HISTORY_POINTS <- Sys.getenv("CONNECT_SNAPSHOT_HISTORY", unset = "120")

# TRUE reads everything and reports what it found without writing anything,
# which is the safe way to see how long the read takes and what it returns.
DRY_RUN <- FALSE

# Where pins live. Empty means the Connect server below, using the same key.
# A directory here uses a local folder board instead, which is useful for a
# rehearsal but is not what a deployment reads.
BOARD_PATH <- Sys.getenv("CONNECT_PIN_BOARD_PATH", unset = "")

# Taken from the environment, so no credential is written into this file.
SERVER <- Sys.getenv("CONNECT_SERVER", unset = "")
API_KEY <- Sys.getenv("CONNECT_API_KEY", unset = "")

# ---------------------------------------------------------------------------


# Where this file is, however it was started. Rscript says so outright;
# source() does not, so the running source() call is found on the stack and
# asked for the connection it is reading. RStudio's Source button goes through
# source(), the editor knows the path as well, and neither is guaranteed, so
# all four are tried before giving up and trusting the working directory.
this_file <- function() {
  # The source() frame comes first on purpose. Under Rscript, --file= names
  # the file R was started with, which is this one only when it was not
  # sourced from somewhere else.
  for (i in rev(seq_len(sys.nframe()))) {
    if (!identical(tryCatch(sys.function(i), error = function(e) NULL), base::source)) next
    fr <- sys.frame(i)
    f <- get0("ofile", envir = fr, inherits = FALSE)
    if (is.null(f)) f <- get0("file", envir = fr, inherits = FALSE)
    if (inherits(f, "connection")) {
      f <- tryCatch(summary(f)$description, error = function(e) NULL)
    }
    if (is.character(f) && nzchar(f[1])) return(normalizePath(f[1], mustWork = FALSE))
  }

  src <- tryCatch(utils::getSrcFilename(main, full.names = TRUE), error = function(e) "")
  if (length(src) && nzchar(src[1])) return(normalizePath(src[1], mustWork = FALSE))

  cmd <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(cmd)) return(normalizePath(sub("^--file=", "", cmd[1]), mustWork = FALSE))

  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (is.character(p) && length(p) && nzchar(p[1])) {
      return(normalizePath(p[1], mustWork = FALSE))
    }
  }
  NA_character_
}

main <- function() {

  # --- the shared code ------------------------------------------------------

  here <- tryCatch(dirname(this_file()), error = function(e) NA_character_)
  if (is.na(here) || !nzchar(here)) here <- "tools"
  lib <- file.path(dirname(here), "R")
  if (!dir.exists(lib)) lib <- "R"
  if (!dir.exists(lib)) {
    stop("Run this from the project, so that R/ can be found.", call. = FALSE)
  }
  for (f in sort(list.files(lib, pattern = "[.][Rr]$", full.names = TRUE))) source(f)

  say <- function(...) message(sprintf(...))
  line <- function() message(strrep("-", 72))
  field <- function(label, value) message(sprintf("  %-24s %s", label, value))

  key <- API_KEY
  if (!nzchar(key) && interactive() &&
      requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    key <- rstudioapi::askForPassword("Connect administrator API key")
  }
  if (!nzchar(SERVER) || !nzchar(key %||% "")) {
    stop("Set CONNECT_SERVER and CONNECT_API_KEY before running this.", call. = FALSE)
  }
  if (!nzchar(SNAPSHOT_PIN)) {
    stop(paste("No pin to write to. Set CONNECT_SNAPSHOT_PIN, or fill in",
               "SNAPSHOT_PIN at the top of this file."), call. = FALSE)
  }

  lookback <- suppressWarnings(as.integer(LOOKBACK_DAYS))
  if (is.na(lookback) || lookback < 1L || lookback > 730L) {
    stop("LOOKBACK_DAYS must be a whole number of days between 1 and 730.", call. = FALSE)
  }
  points <- suppressWarnings(as.integer(HISTORY_POINTS))
  if (is.na(points) || points < 2L) points <- 120L

  # The config object the dashboard itself uses, so this writes exactly what
  # the dashboard will later read. CONNECT_BASELINE_PATH and
  # CONNECT_BASELINE_PIN are left alone on purpose: the scope has to be
  # resolved here, where the tracker is.
  Sys.setenv(CONNECT_SERVER = SERVER, CONNECT_API_KEY = key,
             CONNECT_SNAPSHOT_PIN = SNAPSHOT_PIN,
             CONNECT_PIN_BOARD_PATH = BOARD_PATH,
             CONNECT_USAGE_LOOKBACK_DAYS = as.character(lookback),
             CONNECT_FETCH_USAGE = if (isTRUE(FETCH_USAGE)) "true" else "false",
             CONNECT_SNAPSHOT_HISTORY = as.character(points),
             CONNECT_SNAPSHOT_WRITE = "true")
  cfg <- app_config()

  if (!isTRUE(cfg$pins_available)) {
    stop("This needs the pins package: install.packages('pins')", call. = FALSE)
  }
  if (length(cfg$problems)) {
    message("")
    for (p in cfg$problems) message(sprintf("  note: %s", p))
  }

  # --- what is about to happen ----------------------------------------------

  me <- tryCatch(api_whoami(api_client(cfg$server, cfg$api_key, cfg$timeout_seconds)),
                 error = function(e) NULL)
  if (is.null(me)) {
    stop("Could not reach the server with that key. Check CONNECT_SERVER and CONNECT_API_KEY.",
         call. = FALSE)
  }

  message("")
  say("Build the dashboard's pins from %s", cfg$server)
  line()
  field("signed in as", sprintf("%s (%s)", me$username, me$user_role))
  field("API key", key_fingerprint(cfg$api_key))
  field("pin board", pin_board_describe(cfg))
  field("snapshot pin", pin_name(cfg, cfg$snapshot_pin))
  field("history pin", pin_name(cfg, pin_history_name(cfg$snapshot_pin)))
  field("applications pin", pin_name(cfg, pin_applications_name(cfg$snapshot_pin)))
  field("usage window", sprintf("%d days%s", lookback,
                                if (isTRUE(FETCH_USAGE)) "" else " (skipped)"))
  field("scope baseline", baseline_store(cfg)$describe)
  field("mode", if (isTRUE(DRY_RUN)) "DRY RUN - nothing will be written" else "write the pins")
  line()

  if (!identical(me$user_role, "administrator")) {
    message("")
    message("Warning: this key is not an administrator key, so the catalog is only the")
    message("content it owns. Every total in the snapshot would be a partial one.")
  }
  # On a Connect board a name without the username in front will not resolve,
  # and the failure arrives at the end of a long read rather than now.
  if (!has_text(cfg$pin_board_path) && !grepl("/", cfg$snapshot_pin, fixed = TRUE)) {
    stop(sprintf("A pin on Connect needs the username in front of it. Use %s/%s",
                 me$username, cfg$snapshot_pin), call. = FALSE)
  }
  board <- pin_board(cfg)
  if (is.null(board)) {
    stop(sprintf("The pin board could not be reached: %s",
                 pin_board_error() %||% "unknown error"), call. = FALSE)
  }

  # --- the read -------------------------------------------------------------

  message("")
  message("Reading the platform. On a large estate this takes minutes.")
  started <- Sys.time()
  last <- ""
  inv <- fetch_inventory(cfg, progress = function(msg, value) {
    if (identical(msg, last)) return(invisible(NULL))
    last <<- msg
    message(sprintf("  %3d%%  %s", round(100 * value), msg))
  })
  took <- as.numeric(difftime(Sys.time(), started, units = "secs"))

  catalog <- inv$catalog
  counts <- count_levels(catalog$migration_status, STATUS_LEVELS)

  message("")
  say("Read %s in %.0f seconds", pluralise(nrow(catalog), "application"), took)
  line()
  field("on the platform", fmt_int(inv$meta$on_platform %||% nrow(catalog)))
  field("in the baseline only", fmt_int(inv$meta$missing_from_platform %||% 0L))
  field("outside the baseline", fmt_int(inv$meta$outside_baseline %||% 0L))
  field("locked (Retired)", if (isTRUE(inv$meta$locked_reported)) {
    fmt_int(inv$meta$locked_n %||% 0L)
  } else "not reported by this server")
  field("usage", if (isTRUE(inv$meta$usage_ok)) {
    sprintf("%s days of detail%s", fmt_int(nrow(inv$usage_daily)),
            if (isTRUE(inv$meta$usage_truncated)) ", CUT SHORT - raise CONNECT_MAX_USAGE_PAGES" else "")
  } else "unavailable")
  for (s in STATUS_LEVELS) field(tolower(s), fmt_int(unname(counts[[s]])))
  line()

  # A read that was cut short, or a baseline that did not load, makes a
  # snapshot that is wrong for everybody who opens it afterwards. Say so
  # before writing rather than after.
  warnings_found <- completeness_warnings(inv, cfg)
  if ((inv$meta$baseline_n %||% 0L) == 0L) {
    warnings_found <- c(warnings_found, paste(
      "No scope baseline was read here, so the snapshot holds only what the catalog",
      "returned: deleted applications are not in it and nothing has a phase."))
  }
  if (length(warnings_found)) {
    message("")
    message("Before this is written, read these:")
    for (w in warnings_found) message(sprintf("  * %s", w))
  }
  failed <- inv$log[inv$log$status %in% c("ERROR", "FAILED"), , drop = FALSE]
  if (nrow(failed)) {
    message("")
    message("Calls that did not succeed:")
    for (i in seq_len(nrow(failed))) {
      say("  %-28s %s", failed$section[i], failed$detail[i])
    }
  }

  if (isTRUE(DRY_RUN)) {
    message("")
    message("DRY RUN: nothing was written. Set DRY_RUN <- FALSE to write the pins.")
    return(invisible(inv))
  }

  # --- the write ------------------------------------------------------------

  message("")
  say("Writing %s ...", pin_name(cfg, cfg$snapshot_pin))
  res <- snapshot_save(cfg, inv)
  if (!isTRUE(res$ok)) {
    stop(sprintf("The snapshot could not be written: %s", res$error %||% "unknown error"),
         call. = FALSE)
  }

  # Written is not the same as readable. Read both pins back through the same
  # code the dashboard uses, so a pin that cannot be loaded is found here.
  back <- pin_try_read(board, pin_name(cfg, cfg$snapshot_pin), cfg$api_key)
  if (!isTRUE(back$ok) || is.null(back$value$catalog)) {
    stop(sprintf("The pin was written but could not be read back: %s",
                 back$error %||% "it does not hold an inventory"), call. = FALSE)
  }
  history <- history_read(cfg)
  flat <- applications_read(cfg)
  versions <- snapshot_versions(cfg)
  reloaded <- tryCatch(snapshot_load(cfg), error = function(e) NULL)

  message("")
  say("Written and read back")
  line()
  field("applications in the pin", fmt_int(nrow(back$value$catalog)))
  field("usage rows in the pin", fmt_int(nrow(back$value$usage_daily %||% data.frame())))
  field("stored versions", if (nrow(versions)) fmt_int(nrow(versions)) else "1")
  field("history points", sprintf("%s (one per run)", fmt_int(nrow(history))))
  field("rows in the flat table", sprintf("%s x %s columns", fmt_int(nrow(flat)),
                                          fmt_int(ncol(flat))))
  field("the dashboard loads it", if (!is.null(reloaded)) "yes" else
    sprintf("not this time: %s", snapshot_last_reason()))
  line()

  if (nrow(flat) != nrow(catalog)) {
    message("")
    say(paste("Warning: the flat table holds %s rows for %s applications, so it is not",
              "a complete copy of the snapshot."), fmt_int(nrow(flat)), fmt_int(nrow(catalog)))
  }

  if (nrow(back$value$catalog) != nrow(catalog)) {
    stop(sprintf("The pin holds %d applications but %d were read. Do not rely on it.",
                 nrow(back$value$catalog), nrow(catalog)), call. = FALSE)
  }

  # --- what to do with it ---------------------------------------------------

  message("")
  message("On the deployed dashboard, set:")
  message("")
  message(sprintf("  CONNECT_SNAPSHOT_PIN=%s", cfg$snapshot_pin))
  message(sprintf("  CONNECT_SNAPSHOT_MAX_AGE_MINUTES=%s",
                  max(cfg$snapshot_max_age, 1440L)))
  message("  CONNECT_SNAPSHOT_WRITE=false")
  message("")
  message("The age limit has to be longer than the gap between runs of this file, or")
  message("the dashboard decides the snapshot is stale and reads the platform itself.")
  message("Turning writing off on the deployment keeps this file the only thing that")
  message("writes the pins, so a viewer opening the app cannot start a full read.")
  message("")
  message("The snapshot already carries the scope reconciliation, so a deployment")
  message("reading it needs no baseline of its own. It does still need one for the")
  message("times it reads live: publish that with tools/import_tracker.R, or keep the")
  message("age limit comfortably longer than your schedule here.")

  message("")
  message("Three pins are on the board now, and they are not interchangeable. The")
  message("snapshot is a list of tables, so opened on its own it shows a single")
  message("record; the history pin gains one row per run, so after the first run it")
  message("holds exactly one. The one that reads like the tracker workbook, one row")
  message("per application, is:")
  message("")
  message(sprintf("  %s", pin_name(cfg, pin_applications_name(cfg$snapshot_pin))))

  if (has_text(cfg$baseline_pin) && !pin_try_exists(board, pin_name(cfg, cfg$baseline_pin))) {
    message("")
    message(sprintf("CONNECT_BASELINE_PIN names '%s', which does not exist yet.",
                    cfg$baseline_pin))
    message("Set WRITE_TO_PIN <- TRUE in tools/import_tracker.R and run it to create it.")
  }
  invisible(inv)
}

main()
