# ---------------------------------------------------------------------------
# Check that pin storage is set up, before trying to use it.
#
# Run the whole file: source it in RStudio, or Rscript tools/check_pin.R.
# There is nothing to configure unless you want to point somewhere other than
# the environment variables already in use.
#
# A pin is just a file kept on the Connect server. You do not create it in
# advance: writing to it creates it. What usually goes wrong is the name. On
# Connect a pin is named "<your username>/<something>", and a name without the
# username in front will not resolve.
#
# This prints who the server thinks you are, what your pin name should be,
# whether the pin exists yet, and what each of the dashboard's pins actually
# holds - which is the quickest way to see why one of them looks like a single
# row when the estate has hundreds.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

SERVER <- Sys.getenv("CONNECT_SERVER", unset = "")
API_KEY <- Sys.getenv("CONNECT_API_KEY", unset = "")
BASELINE_PIN <- Sys.getenv("CONNECT_BASELINE_PIN", unset = "")
SNAPSHOT_PIN <- Sys.getenv("CONNECT_SNAPSHOT_PIN", unset = "")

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

  Sys.setenv(CONNECT_SERVER = SERVER, CONNECT_API_KEY = API_KEY,
             CONNECT_BASELINE_PIN = BASELINE_PIN,
             CONNECT_SNAPSHOT_PIN = SNAPSHOT_PIN)
  cfg <- app_config()

  say <- function(label, value) message(sprintf("  %-22s %s", label, value))
  line <- function() message(strrep("-", 64))

  message("")
  message("Pin storage check")
  line()
  say("CONNECT_SERVER", cfg$server %||% "NOT SET")
  say("CONNECT_API_KEY", key_fingerprint(cfg$api_key))
  say("pins package", if (isTRUE(cfg$pins_available)) "installed" else "NOT INSTALLED")

  if (!isTRUE(cfg$pins_available)) {
    message("")
    message("Install it first:  install.packages('pins')")
    return(invisible(FALSE))
  }
  if (!config_is_usable(cfg)) {
    message("")
    message("Set CONNECT_SERVER and CONNECT_API_KEY first. Without them there is no")
    message("server to keep pins on.")
    return(invisible(FALSE))
  }

  me <- tryCatch(api_whoami(api_client(cfg$server, cfg$api_key, cfg$timeout_seconds)),
                 error = function(e) NULL)
  if (is.null(me)) {
    message("")
    message("Could not reach the server with that key. Check CONNECT_SERVER and")
    message("CONNECT_API_KEY before going further.")
    return(invisible(FALSE))
  }
  say("signed in as", sprintf("%s (%s)", me$username, me$user_role))

  line()
  board <- pin_board(cfg)
  say("pin board", pin_board_describe(cfg))
  if (is.null(board)) {
    message("")
    message(sprintf("The board could not be reached: %s",
                    pin_board_error() %||% "unknown"))
    return(invisible(FALSE))
  }
  say("board reachable", "yes")

  # What usually confuses somebody looking at this board is which pin holds
  # what. The snapshot is a list of tables, so on its own it previews as one
  # record; the history pin gains a row per run, so after one run it holds
  # exactly one; and only the flat table reads like the tracker. Rather than
  # explain that, say what is in each of them.
  if (has_text(cfg$snapshot_pin)) {
    holds <- function(x) {
      if (is.data.frame(x)) {
        return(sprintf("a table, %s rows x %s columns", fmt_int(nrow(x)), fmt_int(ncol(x))))
      }
      if (is.list(x)) {
        parts <- vapply(names(x), function(nm) {
          v <- x[[nm]]
          if (is.data.frame(v)) sprintf("%s (%s rows)", nm, fmt_int(nrow(v))) else nm
        }, character(1), USE.NAMES = FALSE)
        return(sprintf("a list of %d: %s", length(x), paste(parts, collapse = ", ")))
      }
      sprintf("a %s of length %s", class(x)[1], fmt_int(length(x)))
    }

    line()
    message("What is in each of the snapshot pins")
    for (nm in c(cfg$snapshot_pin, pin_history_name(cfg$snapshot_pin),
                 pin_applications_name(cfg$snapshot_pin))) {
      resolved <- pin_name(cfg, nm)
      what <- if (!pin_try_exists(board, resolved)) {
        "not written yet"
      } else {
        r <- pin_try_read(board, resolved, cfg$api_key)
        if (isTRUE(r$ok)) holds(r$value) else sprintf("could not be read: %s", r$error)
      }
      message(sprintf("  %-38s %s", resolved, what))
    }
    message("")
    message("The one to open if you want the list of applications, one row each, is")
    message(sprintf("%s.", pin_name(cfg, pin_applications_name(cfg$snapshot_pin))))
  }

  suggested <- sprintf("%s/migration-scope", me$username)
  message("")
  if (!has_text(cfg$baseline_pin)) {
    say("CONNECT_BASELINE_PIN", "NOT SET")
    message("")
    message("Nothing is configured yet. Set this, then publish:")
    message("")
    message(sprintf("  export CONNECT_BASELINE_PIN=%s", suggested))
    message("  ...then set WRITE_TO_PIN <- TRUE in tools/import_tracker.R and run it.")
    message("")
    message("The pin does not need to exist first. Writing to it creates it.")
    return(invisible(FALSE))
  }

  say("CONNECT_BASELINE_PIN", cfg$baseline_pin)
  resolved <- pin_name(cfg, cfg$baseline_pin)
  if (!identical(resolved, cfg$baseline_pin)) say("name used", resolved)

  # On a Connect board the name has to carry the owner in front of it.
  if (!has_text(cfg$pin_board_path) && !grepl("/", cfg$baseline_pin, fixed = TRUE)) {
    message("")
    message("That name has no username in front of it, which Connect will reject.")
    message(sprintf("Use:  export CONNECT_BASELINE_PIN=%s/%s", me$username,
                    cfg$baseline_pin))
    return(invisible(FALSE))
  }

  line()
  exists <- pin_try_exists(board, resolved)
  say("pin exists", if (exists) "yes" else "not yet")
  if (!exists) {
    message("")
    message("Nothing has been written to it. Publish the scope by setting")
    message("WRITE_TO_PIN <- TRUE in tools/import_tracker.R and running it.")
    message("")
    message("That creates the pin and fills it. Then set CONNECT_BASELINE_PIN to the")
    message("same value on the deployed content and redeploy.")
    return(invisible(FALSE))
  }

  d <- tryCatch(baseline_store(cfg)$read(), error = function(e) empty_baseline())
  say("applications in it", fmt_int(nrow(d)))
  say("with a name", fmt_int(sum(has_text(d$app_name))))
  say("with an owner", fmt_int(sum(has_text(d$owner))))
  message("")
  if (nrow(d) == 0) {
    message("The pin is there but empty. Run tools/import_tracker.R with")
    message("WRITE_TO_PIN <- TRUE.")
  } else if (sum(has_text(d$app_name)) == 0) {
    message("The pin holds identifiers but no names, so a deleted application will")
    message("show as a bare GUID. Re-run tools/import_tracker.R with WRITE_TO_PIN <- TRUE.")
  } else {
    message("Ready. Set CONNECT_BASELINE_PIN to this value on the deployed content")
    message("and redeploy, and the dashboard will read the scope from here.")
  }
  invisible(TRUE)
}

main()
