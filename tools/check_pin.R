# ---------------------------------------------------------------------------
# Check that pin storage is set up, before trying to use it.
#
#   Rscript tools/check_pin.R
#
# A pin is just a file kept on the Connect server. You do not create it in
# advance: writing to it creates it. What usually goes wrong is the name. On
# Connect a pin is named "<your username>/<something>", and a name without the
# username in front will not resolve.
#
# This prints who the server thinks you are, what your pin name should be, and
# whether the pin exists yet.
# ---------------------------------------------------------------------------

root <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1]))
if (is.na(root) || !nzchar(root)) root <- "tools"
for (f in sort(list.files(file.path(dirname(root), "R"), pattern = "[.][Rr]$",
                          full.names = TRUE))) {
  source(f)
}

say <- function(label, value) message(sprintf("  %-22s %s", label, value))
line <- function() message(strrep("-", 64))

cfg <- app_config()
message("")
message("Pin storage check")
line()

# --- 1. the basics ---------------------------------------------------------

say("CONNECT_SERVER", cfg$server %||% "NOT SET")
say("CONNECT_API_KEY", key_fingerprint(cfg$api_key))
say("pins package", if (isTRUE(cfg$pins_available)) "installed" else "NOT INSTALLED")

if (!isTRUE(cfg$pins_available)) {
  message("")
  message("Install it first:  Rscript -e \"install.packages('pins')\"")
  quit(status = 1)
}
if (!config_is_usable(cfg)) {
  message("")
  message("Set CONNECT_SERVER and CONNECT_API_KEY first. Without them there is no")
  message("server to keep pins on.")
  quit(status = 1)
}

# --- 2. who the server thinks you are --------------------------------------

me <- tryCatch(api_whoami(api_client(cfg$server, cfg$api_key, cfg$timeout_seconds)),
               error = function(e) NULL)
if (is.null(me)) {
  message("")
  message("Could not reach the server with that key. Check CONNECT_SERVER and")
  message("CONNECT_API_KEY before going further.")
  quit(status = 1)
}
say("signed in as", sprintf("%s (%s)", me$username, me$user_role))

# --- 3. the board and the name ---------------------------------------------

line()
board <- pin_board(cfg)
say("pin board", pin_board_describe(cfg))
if (is.null(board)) {
  message("")
  message(sprintf("The board could not be reached: %s", pin_board_error() %||% "unknown"))
  quit(status = 1)
}
say("board reachable", "yes")

suggested <- sprintf("%s/migration-scope", me$username)
configured <- cfg$baseline_pin

message("")
if (!has_text(configured)) {
  say("CONNECT_BASELINE_PIN", "NOT SET")
  message("")
  message("Nothing is configured yet. Set this, then publish:")
  message("")
  message(sprintf("  export CONNECT_BASELINE_PIN=%s", suggested))
  message("  Rscript tools/import_tracker.R <your tracker.xlsx> --pin")
  message("")
  message("The pin does not need to exist first. Writing to it creates it.")
  quit(status = 0)
}

say("CONNECT_BASELINE_PIN", configured)
resolved <- pin_name(cfg, configured)
if (!identical(resolved, configured)) say("name used", resolved)

# On a Connect board the name must carry the owner in front of it.
if (!has_text(cfg$pin_board_path) && !grepl("/", configured, fixed = TRUE)) {
  message("")
  message("That name has no username in front of it, which Connect will reject.")
  message(sprintf("Use:  export CONNECT_BASELINE_PIN=%s/%s", me$username, configured))
  quit(status = 1)
}

# --- 4. does it exist, and what is in it ------------------------------------

line()
exists <- pin_try_exists(board, resolved)
say("pin exists", if (exists) "yes" else "not yet")

if (!exists) {
  message("")
  message("Nothing has been written to it. Publish the scope with:")
  message("")
  message("  Rscript tools/import_tracker.R <your tracker.xlsx> --pin")
  message("")
  message("That creates the pin and fills it. Then set CONNECT_BASELINE_PIN to the")
  message("same value on the deployed content and redeploy.")
  quit(status = 0)
}

d <- tryCatch(baseline_store(cfg)$read(), error = function(e) empty_baseline())
say("applications in it", fmt_int(nrow(d)))
say("with a name", fmt_int(sum(has_text(d$app_name))))
say("with an owner", fmt_int(sum(has_text(d$owner))))
message("")
if (nrow(d) == 0) {
  message("The pin is there but empty. Re-run the importer with --pin.")
} else if (sum(has_text(d$app_name)) == 0) {
  message("The pin holds identifiers but no names. Re-run the importer with --pin")
  message("so that deleted applications show a name rather than a bare GUID.")
} else {
  message("Ready. Set CONNECT_BASELINE_PIN to this value on the deployed content")
  message("and redeploy, and the dashboard will read the scope from here.")
}
