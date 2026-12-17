# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - pin storage
#
# Pins give the dashboard three things a local file cannot:
#
#   * a snapshot every viewer shares, so opening the app does not mean waiting
#     for a full read of the estate;
#   * a version history, which is what makes migration progress plottable over
#     time rather than only as of today;
#   * a decision register that survives the container being replaced.
#
# Pins are optional. With no pin name configured the dashboard reads the
# platform live every time and keeps the register in a CSV, exactly as before.
# Nothing here is allowed to throw: a board that cannot be reached degrades to
# "no snapshot", never to a broken dashboard.
# ---------------------------------------------------------------------------

.pin_cache <- new.env(parent = emptyenv())

# Board creation is slow enough, and repeated often enough, to be worth
# holding for the life of the process.
pin_board <- function(cfg, refresh = FALSE) {
  if (!isTRUE(cfg$pins_available)) return(NULL)
  if (!refresh && !is.null(.pin_cache$board)) return(.pin_cache$board)
  if (!refresh && isTRUE(.pin_cache$failed)) return(NULL)

  board <- tryCatch({
    if (has_text(cfg$pin_board_path)) {
      dir.create(cfg$pin_board_path, recursive = TRUE, showWarnings = FALSE)
      pins::board_folder(cfg$pin_board_path, versioned = TRUE)
    } else if (config_is_usable(cfg)) {
      pins::board_connect(auth = "manual", server = cfg$server, key = cfg$api_key,
                          cache = file.path(tempdir(), "cad-pin-cache"))
    } else {
      NULL
    }
  }, error = function(e) {
    .pin_cache$error <- api_redact(conditionMessage(e), cfg$api_key)
    NULL
  })

  if (is.null(board)) {
    .pin_cache$failed <- TRUE
  } else {
    .pin_cache$board <- board
    .pin_cache$failed <- FALSE
  }
  board
}

pin_board_error <- function() .pin_cache$error %||% NA_character_

pin_board_describe <- function(cfg) {
  if (!isTRUE(cfg$pins_available)) return("the 'pins' package is not installed")
  if (has_text(cfg$pin_board_path)) return(sprintf("a folder board at %s", cfg$pin_board_path))
  if (config_is_usable(cfg)) return(sprintf("a pin board on %s", cfg$server))
  "no board (the server is not configured)"
}

# --- guarded read and write -------------------------------------------------

pin_try_read <- function(board, name, key = NULL, version = NULL) {
  if (is.null(board) || !has_text(name)) {
    return(list(ok = FALSE, value = NULL, error = "no board or pin name configured"))
  }
  tryCatch({
    value <- if (is.null(version)) pins::pin_read(board, name) else
      pins::pin_read(board, name, version = version)
    list(ok = TRUE, value = value, error = NA_character_)
  }, error = function(e) {
    list(ok = FALSE, value = NULL, error = api_redact(conditionMessage(e), key))
  })
}

pin_try_write <- function(board, x, name, title = NULL, description = NULL,
                          metadata = NULL, key = NULL, versioned = TRUE) {
  if (is.null(board) || !has_text(name)) {
    return(list(ok = FALSE, error = "no board or pin name configured"))
  }
  tryCatch({
    pins::pin_write(board, x, name = name, type = "rds", title = title,
                    description = description, metadata = metadata,
                    versioned = versioned, force_identical_write = FALSE)
    list(ok = TRUE, error = NA_character_)
  }, error = function(e) {
    list(ok = FALSE, error = api_redact(conditionMessage(e), key))
  })
}

pin_try_exists <- function(board, name) {
  if (is.null(board) || !has_text(name)) return(FALSE)
  isTRUE(tryCatch(pins::pin_exists(board, name), error = function(e) FALSE))
}

pin_try_versions <- function(board, name) {
  if (!pin_try_exists(board, name)) return(data.frame())
  tryCatch(as.data.frame(pins::pin_versions(board, name)),
           error = function(e) data.frame())
}

# A Connect board names pins "owner/name"; a folder board refuses the slash.
# One setting should work on either, so the name is normalised for the board
# in use rather than made the operator's problem.
pin_name <- function(cfg, name) {
  if (!has_text(name)) return(NA_character_)
  if (has_text(cfg$pin_board_path)) gsub("/", "-", name, fixed = TRUE) else name
}

# The history pin sits beside the snapshot pin, so one setting configures both.
pin_history_name <- function(snapshot_pin) {
  if (!has_text(snapshot_pin)) return(NA_character_)
  paste0(snapshot_pin, "-history")
}

# And so does the flat table, which is there for anybody reading the pin
# itself rather than reading it through the dashboard.
pin_applications_name <- function(snapshot_pin) {
  if (!has_text(snapshot_pin)) return(NA_character_)
  paste0(snapshot_pin, "-applications")
}
