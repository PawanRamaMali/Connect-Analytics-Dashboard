# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - snapshots
#
# A full read of a large estate takes long enough that doing it on every page
# load is unkind. Instead the dashboard writes what it read to a versioned
# pin, and the next viewer gets that in a fraction of a second.
#
# Three pins are kept:
#
#   <pin>                the whole inventory, versioned - each version is a
#                        photograph of the estate on the day it was taken
#   <pin>-history        one small row per snapshot, which is what makes
#                        migration progress plottable over time without
#                        reading every version
#   <pin>-applications   the same applications as one flat table, in the
#                        tracker's own columns, for reading the pin directly
#
# Decisions are deliberately NOT taken from the snapshot: the register is
# re-read and statuses re-resolved on load, so a decision recorded a minute ago
# is never hidden behind an hour-old snapshot.
# ---------------------------------------------------------------------------

HISTORY_COLUMNS <- c("recorded_utc", "applications", "settled", "decided", "active",
                     "recorded_events", make.names(STATUS_LEVELS))

snapshot_available <- function(cfg) isTRUE(cfg$snapshots_on)

snapshot_age_minutes <- function(inv) {
  if (is.null(inv) || is.null(inv$meta$fetched_at)) return(NA_real_)
  as.numeric(difftime(Sys.time(), inv$meta$fetched_at, units = "mins"))
}

# --- reading ----------------------------------------------------------------

.snapshot_state <- new.env(parent = emptyenv())

# Why the last load did not use a snapshot. Kept beside the function rather
# than returned as an attribute, because attributes cannot ride on NULL and a
# sentinel object would be one more thing for callers to get wrong.
snapshot_last_reason <- function() .snapshot_state$reason %||% NA_character_

# Returns an inventory, or NULL. On NULL, snapshot_last_reason() says why.
snapshot_load <- function(cfg, max_age_minutes = cfg$snapshot_max_age) {
  reason <- function(msg) {
    .snapshot_state$reason <- msg
    NULL
  }
  .snapshot_state$reason <- NA_character_
  if (!snapshot_available(cfg)) return(reason("snapshots are not configured"))
  board <- pin_board(cfg)
  if (is.null(board)) {
    return(reason(sprintf("the pin board could not be reached: %s",
                          pin_board_error() %||% "unknown error")))
  }
  if (!pin_try_exists(board, pin_name(cfg, cfg$snapshot_pin))) {
    return(reason("no snapshot has been written yet"))
  }
  res <- pin_try_read(board, pin_name(cfg, cfg$snapshot_pin), cfg$api_key)
  if (!res$ok) return(reason(sprintf("the snapshot could not be read: %s", res$error)))

  inv <- res$value
  if (!is.list(inv) || is.null(inv$catalog) || !is.data.frame(inv$catalog)) {
    return(reason("the snapshot pin does not hold an inventory"))
  }
  # A limit of zero or less means "always read live", which is the honest way
  # to turn snapshot reuse off without also turning snapshot writing off.
  age <- snapshot_age_minutes(inv)
  if (is.na(max_age_minutes) || max_age_minutes <= 0) {
    return(reason("the accepted snapshot age is zero, so the platform is read live"))
  }
  if (is.na(age) || age > max_age_minutes) {
    return(reason(sprintf("the snapshot is %s old, past the %s minute limit",
                          fmt_ago(inv$meta$fetched_at), fmt_int(max_age_minutes))))
  }

  # Decisions are always current, even when the rest of the snapshot is not.
  store <- register_store(cfg)
  register <- tryCatch(store$read(), error = function(e) empty_register())
  inv$register <- register
  inv$catalog <- resolve_status(inv$catalog, register, cfg)
  inv$usage_daily <- inv$usage_daily %||% empty_usage_daily()
  inv$meta$source <- "snapshot"
  inv$meta$snapshot_age_minutes <- age
  inv$meta$register_source <- store$describe
  structure(inv, class = "cad_inventory")
}

# --- writing ----------------------------------------------------------------

snapshot_save <- function(cfg, inv) {
  if (!snapshot_available(cfg) || !isTRUE(cfg$snapshot_write)) {
    return(list(ok = FALSE, error = "snapshot writing is off"))
  }
  board <- pin_board(cfg)
  if (is.null(board)) {
    return(list(ok = FALSE, error = pin_board_error() %||% "the pin board could not be reached"))
  }
  payload <- list(catalog = inv$catalog, usage_daily = inv$usage_daily,
                  tag_values = inv$tag_values, log = inv$log, meta = inv$meta)
  res <- pin_try_write(
    board, payload, pin_name(cfg, cfg$snapshot_pin),
    title = "Connect Analytics Dashboard - estate snapshot",
    description = sprintf("%s applications read from %s on %s.",
                          fmt_int(nrow(inv$catalog)), inv$meta$server,
                          iso_utc(inv$meta$fetched_at)),
    metadata = list(applications = nrow(inv$catalog),
                    settled = sum(as_lgl(inv$catalog$settled)),
                    fetched_utc = iso_utc(inv$meta$fetched_at)),
    key = cfg$api_key)
  if (res$ok) {
    history_append(cfg, inventory_summary_row(inv$catalog, inv$meta$fetched_at))
    applications_save(cfg, inv)
  }
  res
}

# --- the flat table ---------------------------------------------------------

# The snapshot pin holds a list of tables, because that is what the dashboard
# needs back. Opened on its own it therefore reads as one record rather than
# as an estate, which is no use to somebody who just wants the list. The same
# rows go out again here as a single table in the tracker's own columns.
#
# Unversioned on purpose: the versions worth keeping are the snapshot's, and
# this is a reading copy of the most recent one.
applications_save <- function(cfg, inv) {
  if (!snapshot_available(cfg)) return(invisible(FALSE))
  board <- pin_board(cfg)
  name <- pin_name(cfg, pin_applications_name(cfg$snapshot_pin))
  if (is.null(board) || !has_text(name)) return(invisible(FALSE))
  d <- tracker_table(inv$catalog)
  res <- pin_try_write(
    board, d, name,
    title = "Connect Analytics Dashboard - applications in scope",
    description = sprintf("One row per application in scope, as read from %s on %s.",
                          inv$meta$server, iso_utc(inv$meta$fetched_at)),
    metadata = list(applications = nrow(d),
                    fetched_utc = iso_utc(inv$meta$fetched_at)),
    key = cfg$api_key, versioned = FALSE)
  invisible(res$ok)
}

applications_read <- function(cfg) {
  if (!snapshot_available(cfg)) return(empty_tracker_table())
  board <- pin_board(cfg)
  name <- pin_name(cfg, pin_applications_name(cfg$snapshot_pin))
  if (!pin_try_exists(board, name)) return(empty_tracker_table())
  res <- pin_try_read(board, name, cfg$api_key)
  if (!res$ok || !is.data.frame(res$value)) return(empty_tracker_table())
  res$value
}

# --- history ----------------------------------------------------------------

empty_history <- function() {
  d <- as.data.frame(stats::setNames(
    replicate(length(HISTORY_COLUMNS), numeric(0), simplify = FALSE), HISTORY_COLUMNS),
    stringsAsFactors = FALSE)
  d$recorded_utc <- character(0)
  d
}

coerce_history <- function(d) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(empty_history())
  for (nm in HISTORY_COLUMNS) if (!nm %in% names(d)) d[[nm]] <- NA
  d <- d[, HISTORY_COLUMNS, drop = FALSE]
  d$recorded_utc <- as.character(d$recorded_utc)
  for (nm in setdiff(HISTORY_COLUMNS, "recorded_utc")) {
    d[[nm]] <- suppressWarnings(as.numeric(d[[nm]]))
  }
  d <- d[has_text(d$recorded_utc), , drop = FALSE]
  d[order(d$recorded_utc), , drop = FALSE]
}

history_read <- function(cfg) {
  if (!snapshot_available(cfg)) return(empty_history())
  board <- pin_board(cfg)
  name <- pin_name(cfg, pin_history_name(cfg$snapshot_pin))
  if (!pin_try_exists(board, name)) return(empty_history())
  res <- pin_try_read(board, name, cfg$api_key)
  if (!res$ok) return(empty_history())
  coerce_history(res$value)
}

# One row per snapshot. Rows recorded within the same minute replace each
# other, so a burst of refreshes does not turn into a spiky trend line.
history_append <- function(cfg, row) {
  if (!snapshot_available(cfg)) return(invisible(FALSE))
  board <- pin_board(cfg)
  name <- pin_name(cfg, pin_history_name(cfg$snapshot_pin))
  if (is.null(board) || !has_text(name)) return(invisible(FALSE))
  d <- history_read(cfg)
  row <- coerce_history(row)
  minute <- substr(d$recorded_utc, 1, 16)
  d <- d[minute != substr(row$recorded_utc[1], 1, 16), , drop = FALSE]
  d <- rbind(d, row)
  if (nrow(d) > cfg$history_points) {
    d <- utils::tail(d, cfg$history_points)
  }
  res <- pin_try_write(
    board, d, name,
    title = "Connect Analytics Dashboard - migration progress history",
    description = "One row per snapshot: how the estate was split by migration status at that moment.",
    metadata = list(points = nrow(d)), key = cfg$api_key, versioned = FALSE)
  invisible(res$ok)
}

# --- diagnostics ------------------------------------------------------------

snapshot_versions <- function(cfg, limit = 12L) {
  if (!snapshot_available(cfg)) return(data.frame())
  v <- pin_try_versions(pin_board(cfg), pin_name(cfg, cfg$snapshot_pin))
  if (!nrow(v)) return(data.frame())
  v <- v[order(v$created, decreasing = TRUE), , drop = FALSE]
  utils::head(v, limit)
}

snapshot_status_line <- function(cfg, inv) {
  if (!isTRUE(cfg$pins_available)) return("Pins are not installed, so every load reads the platform live.")
  if (!snapshot_available(cfg)) {
    return("No snapshot pin is configured, so every load reads the platform live.")
  }
  if (is.null(inv)) return(sprintf("Snapshots are stored in %s.", pin_board_describe(cfg)))
  if (identical(inv$meta$source, "snapshot")) {
    sprintf("Loaded from the snapshot pin '%s', taken %s.", cfg$snapshot_pin,
            fmt_ago(inv$meta$fetched_at))
  } else {
    sprintf("Read live from the platform and written to the snapshot pin '%s'.", cfg$snapshot_pin)
  }
}
