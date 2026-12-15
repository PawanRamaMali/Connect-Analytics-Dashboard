# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - the decision register
#
# One row per application whose fate the team has decided. It is the highest
# precedence status source, and the only thing in this dashboard that is ever
# written. It lives either in a CSV file or, when CONNECT_REGISTER_PIN is set,
# in a pin so that every viewer and every container sees the same decisions.
# ---------------------------------------------------------------------------

REGISTER_COLUMNS <- c("content_guid", "migration_status", "decision_date",
                      "decided_by", "target_url", "notes", "updated_utc")

empty_register <- function() {
  as.data.frame(
    stats::setNames(replicate(length(REGISTER_COLUMNS), character(0), simplify = FALSE),
                    REGISTER_COLUMNS),
    stringsAsFactors = FALSE
  )
}

# Accept anything shaped roughly like a register and return exactly the
# register shape: known columns, lower-case GUIDs, one row per application.
coerce_register <- function(d) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(empty_register())
  for (nm in REGISTER_COLUMNS) if (!nm %in% names(d)) d[[nm]] <- NA_character_
  d <- d[, REGISTER_COLUMNS, drop = FALSE]
  d[] <- lapply(d, as.character)
  d$content_guid <- tolower(trimws(d$content_guid))
  d <- d[has_text(d$content_guid), , drop = FALSE]
  # The last row wins when the same application was recorded twice.
  d[!duplicated(d$content_guid, fromLast = TRUE), , drop = FALSE]
}

# --- backends ---------------------------------------------------------------

register_store <- function(cfg) {
  if (isTRUE(cfg$register_in_pin)) register_store_pin(cfg) else register_store_csv(cfg)
}

register_store_csv <- function(cfg) {
  path <- cfg$register_path
  list(
    kind = "csv",
    location = path,
    describe = sprintf("a CSV file at %s", path),
    read = function() {
      if (!has_text(path) || !file.exists(path)) return(empty_register())
      d <- tryCatch(
        utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character",
                        na.strings = c("NA", "")),
        error = function(e) NULL)
      coerce_register(d)
    },
    write = function(d) {
      d <- coerce_register(d)
      dir <- dirname(path)
      if (has_text(dir) && !dir.exists(dir)) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      }
      d <- d[order(d$content_guid), , drop = FALSE]
      # Write to a sibling temp file and rename, so an interrupted save cannot
      # leave half a register behind.
      tmp <- paste0(path, ".tmp")
      utils::write.csv(d, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      ok <- file.rename(tmp, path)
      if (!ok) {
        ok <- file.copy(tmp, path, overwrite = TRUE)
        unlink(tmp)
      }
      if (!ok) stop(sprintf("Could not write the decision register to '%s'.", path),
                    call. = FALSE)
      invisible(d)
    }
  )
}

register_store_pin <- function(cfg) {
  name <- pin_name(cfg, cfg$register_pin)
  list(
    kind = "pin",
    location = name,
    describe = sprintf("the pin '%s' on %s", name, pin_board_describe(cfg)),
    read = function() {
      board <- pin_board(cfg)
      if (!pin_try_exists(board, name)) return(empty_register())
      res <- pin_try_read(board, name, cfg$api_key)
      if (!res$ok) {
        warning(sprintf("Could not read the register pin: %s", res$error), call. = FALSE)
        return(empty_register())
      }
      coerce_register(res$value)
    },
    write = function(d) {
      d <- coerce_register(d)
      d <- d[order(d$content_guid), , drop = FALSE]
      board <- pin_board(cfg)
      res <- pin_try_write(
        board, d, name,
        title = "Connect Analytics Dashboard - migration decision register",
        description = "One row per application whose migration outcome the team has decided.",
        metadata = list(decisions = nrow(d), written_utc = iso_utc(Sys.time())),
        key = cfg$api_key,
        # Only the current register is ever wanted, and two saves inside the
        # same second produce versions that cannot be ordered reliably.
        versioned = FALSE)
      if (!res$ok) {
        stop(sprintf("Could not write the register pin '%s': %s", name, res$error),
             call. = FALSE)
      }
      invisible(d)
    }
  )
}

# --- editing ----------------------------------------------------------------

register_upsert <- function(store, guid, status, decided_by = NA_character_,
                            decision_date = NA_character_, target_url = NA_character_,
                            notes = NA_character_) {
  guid <- tolower(trimws(guid))
  stopifnot(has_text(guid))
  row <- data.frame(
    content_guid = guid,
    migration_status = normalize_status(status),
    decision_date = if (has_text(decision_date)) as.character(decision_date) else format(Sys.Date()),
    decided_by = if (has_text(decided_by)) decided_by else NA_character_,
    target_url = if (has_text(target_url)) target_url else NA_character_,
    notes = if (has_text(notes)) notes else NA_character_,
    updated_utc = iso_utc(Sys.time()),
    stringsAsFactors = FALSE
  )
  d <- store$read()
  d <- rbind(d[d$content_guid != guid, , drop = FALSE], row)
  store$write(d)
}

register_remove <- function(store, guid) {
  guid <- tolower(trimws(guid))
  d <- store$read()
  store$write(d[d$content_guid != guid, , drop = FALSE])
}
