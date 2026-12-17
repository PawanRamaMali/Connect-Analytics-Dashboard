# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - the scope baseline
#
# A migration has a *scope*: the agreed list of applications the review is
# accountable for. The platform catalog is not that list. Content gets deleted
# while the review is running, and an application that disappears from the API
# has not been dealt with - it has stopped being counted, which is worse.
#
# So the dashboard tracks the union of two things:
#
#   the baseline   the agreed scope, with its phase and outreach history
#   the catalog    what the platform has right now
#
# In both      -> a live application, enriched with its baseline record
# Baseline only-> the GUID was not found: reported as Deleted, not dropped
# Catalog only -> content that appeared after the baseline was drawn up
#
# The baseline is read from a CSV (or a pin). tools/import_tracker.R converts
# a tracker workbook into that CSV.
# ---------------------------------------------------------------------------

BASELINE_COLUMNS <- c("source_guid", "phase", "app_name", "owner", "owner_email",
                      "migration_decision", "response", "communication_date",
                      "guid_match_confidence", "content_type", "execution_status",
                      "backend_verification", "usage_recommendation", "comments",
                      "source_url", "phase_order")

PHASE_LEVELS <- c("Drafts", "Zero usage", "Active apps", "Static / API", "Not in the baseline")

empty_baseline <- function() {
  as.data.frame(stats::setNames(
    replicate(length(BASELINE_COLUMNS), character(0), simplify = FALSE), BASELINE_COLUMNS),
    stringsAsFactors = FALSE)
}

# Accept a sheet exported with any reasonable spelling of the headings, so a
# team does not have to rename columns before the dashboard will read them.
BASELINE_ALIASES <- list(
  source_guid = c("source_guid", "sourceguid", "source guid", "guid", "content_guid",
                  "app_guid", "application guid"),
  phase = c("phase", "wave", "group"),
  app_name = c("app_name", "app name", "application", "application name", "name", "title"),
  owner = c("owner", "owner_username", "owner username", "username"),
  owner_email = c("owner_email", "owner email", "email"),
  migration_decision = c("migration_decision", "migration decision", "decision", "status"),
  response = c("response", "owner response", "reply"),
  communication_date = c("communication_date", "communication date", "contacted",
                         "contact date", "contact evidence date"),
  guid_match_confidence = c("guid_match_confidence", "guid match confidence",
                            "match confidence", "guid confidence"),
  content_type = c("content_type", "content type", "app_mode", "app mode"),
  execution_status = c("execution_status", "execution status"),
  backend_verification = c("backend_verification", "backend verification"),
  usage_recommendation = c("usage_recommendation", "usage / action recommendation",
                           "usage/action recommendation", "recommendation"),
  comments = c("comments", "comment", "notes"),
  source_url = c("source_url", "source url", "url"),
  # Written by the importer from the sheet order, so phases read in the order
  # the team works them rather than alphabetically.
  phase_order = c("phase_order", "phase order")
)

normalise_header <- function(x) {
  x <- tolower(trimws(as.character(x)))
  gsub("[^a-z0-9]+", " ", x)
}

coerce_baseline <- function(d) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(empty_baseline())
  have <- normalise_header(names(d))
  out <- empty_baseline()[0, , drop = FALSE]
  out <- as.data.frame(stats::setNames(
    replicate(length(BASELINE_COLUMNS), rep(NA_character_, nrow(d)), simplify = FALSE),
    BASELINE_COLUMNS), stringsAsFactors = FALSE)
  for (target in BASELINE_COLUMNS) {
    hit <- which(have %in% normalise_header(BASELINE_ALIASES[[target]]))
    if (length(hit)) out[[target]] <- as.character(d[[hit[1]]])
  }
  out$source_guid <- tolower(trimws(out$source_guid))
  out <- out[has_text(out$source_guid), , drop = FALSE]
  # The same application listed twice would double every count that follows.
  out <- out[!duplicated(out$source_guid), , drop = FALSE]
  out$phase[!has_text(out$phase)] <- "Unassigned"
  ord <- suppressWarnings(as.integer(out$phase_order))
  ord[is.na(ord)] <- 999L
  out$phase_order <- as.character(ord)
  out$response[!has_text(out$response)] <- "Not contacted"
  rownames(out) <- NULL
  out
}

# The scope can be carried in either of two files, and which one is present
# usually depends on where the app is running:
#
#   scope_app_ids.json   GUIDs and phases only. Opaque identifiers, nothing
#                        that names a person or an application, so it is safe
#                        to commit and to ship in a deployment bundle.
#   scope_baseline.csv   the whole tracker, including owners, addresses and
#                        outreach. Richer, but it stays out of the repository.
#
# The CSV wins when both are present, because it says strictly more. The JSON
# is the fallback, so a deployed app still knows the full scope even when the
# CSV was deliberately left behind.
read_baseline_file <- function(path) {
  if (!has_text(path) || !file.exists(path)) return(NULL)
  if (grepl("[.]json$", path, ignore.case = TRUE)) {
    parsed <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE),
                       error = function(e) NULL)
    return(baseline_from_json(parsed))
  }
  tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character",
                           na.strings = c("NA", "")),
           error = function(e) NULL)
}

# Accept either a bare list of GUID strings or a list of objects, wrapped in
# an "applications" key or not. Somebody hand-writing this file should not
# have to guess the shape.
baseline_from_json <- function(parsed) {
  if (is.null(parsed)) return(NULL)
  rows <- if (is.list(parsed) && !is.null(names(parsed))) {
    parsed$applications %||% parsed$apps %||% parsed$content %||% parsed$guids
  } else parsed
  if (is.null(rows) || !length(rows)) return(NULL)
  flat <- lapply(rows, function(r) {
    if (!is.list(r)) return(list(source_guid = as.character(r)))
    lapply(r, function(v) if (length(v) == 1L) as.character(v) else
      paste(as.character(v), collapse = "; "))
  })
  keys <- unique(unlist(lapply(flat, names), use.names = FALSE))
  as.data.frame(stats::setNames(lapply(keys, function(k) {
    vapply(flat, function(r) r[[k]] %||% NA_character_, character(1), USE.NAMES = FALSE)
  }), keys), stringsAsFactors = FALSE)
}

# Where the scope actually lives, given what is on disk.
baseline_resolve_path <- function(cfg) {
  explicit <- cfg$baseline_path
  if (!has_text(explicit)) return(NA_character_)
  if (file.exists(explicit)) return(explicit)
  # The configured path is the default and is not there: fall back to the
  # id-only file beside it before giving up on the scope entirely.
  alt <- file.path(dirname(explicit), "scope_app_ids.json")
  if (file.exists(alt)) return(alt)
  explicit
}

baseline_store <- function(cfg) {
  if (isTRUE(cfg$baseline_in_pin)) {
    name <- pin_name(cfg, cfg$baseline_pin)
    list(
      kind = "pin", location = name,
      describe = sprintf("the pin '%s'", name),
      read = function() {
        board <- pin_board(cfg)
        if (!pin_try_exists(board, name)) return(empty_baseline())
        res <- pin_try_read(board, name, cfg$api_key)
        if (!res$ok) {
          warning(sprintf("Could not read the baseline pin: %s", res$error), call. = FALSE)
          return(empty_baseline())
        }
        coerce_baseline(res$value)
      },
      # Writing is for the importer, not the dashboard. Keeping the scope in a
      # pin is what lets a deployed app show real application names without
      # those names ever being committed to the repository.
      write = function(d) {
        d <- coerce_baseline(d)
        board <- pin_board(cfg)
        if (is.null(board)) {
          stop(sprintf("No pin board available: %s",
                       pin_board_error() %||% "the server is not configured"), call. = FALSE)
        }
        res <- pin_try_write(
          board, d, name,
          title = "Connect Analytics Dashboard - migration scope baseline",
          description = sprintf("%d applications the migration review is accountable for.",
                                nrow(d)),
          metadata = list(applications = nrow(d), written_utc = iso_utc(Sys.time())),
          key = cfg$api_key, versioned = FALSE)
        if (!res$ok) {
          stop(sprintf("Could not write the baseline pin '%s': %s", name, res$error),
               call. = FALSE)
        }
        invisible(d)
      })
  } else {
    path <- baseline_resolve_path(cfg)
    list(
      kind = if (grepl("[.]json$", path %||% "", ignore.case = TRUE)) "json" else "csv",
      location = path,
      describe = if (!has_text(path)) "no baseline file"
                 else if (!file.exists(path)) sprintf("%s (not found)", path)
                 else sprintf("the file %s", path),
      read = function() coerce_baseline(read_baseline_file(path)),
      write = function(d) stop("The baseline is a file; write it with tools/import_tracker.R.",
                               call. = FALSE))
  }
}

# --- reconciliation ---------------------------------------------------------

# Add the baseline's applications to the catalog, so a GUID that no longer
# resolves still occupies a row rather than quietly leaving the denominator.
reconcile_baseline <- function(catalog, baseline, log = NULL) {
  n <- nrow(catalog)
  blank <- function(k) rep(NA_character_, k)

  if (is.null(baseline) || !nrow(baseline)) {
    catalog$in_baseline <- rep(FALSE, n)
    catalog$on_platform <- rep(TRUE, n)
    catalog$phase <- rep("Not in the baseline", n)
    for (k in setdiff(BASELINE_COLUMNS, c("source_guid", "phase"))) {
      catalog[[paste0("baseline_", k)]] <- blank(n)
    }
    return(catalog)
  }

  idx <- match(catalog$guid, baseline$source_guid)
  catalog$in_baseline <- !is.na(idx)
  catalog$on_platform <- rep(TRUE, n)
  catalog$phase <- ifelse(is.na(idx), "Not in the baseline", baseline$phase[idx])
  for (k in setdiff(BASELINE_COLUMNS, c("source_guid", "phase"))) {
    catalog[[paste0("baseline_", k)]] <- baseline[[k]][idx]
  }

  missing <- baseline[!baseline$source_guid %in% catalog$guid, , drop = FALSE]
  if (!nrow(missing)) return(catalog)

  # One row per vanished application, carrying everything the baseline knew
  # about it and nothing invented. Usage columns stay NA: there is no content
  # to have been used, and zero would read as "nobody opened it".
  ghost <- catalog[0, , drop = FALSE]
  ghost[seq_len(nrow(missing)), ] <- NA
  ghost$guid <- missing$source_guid
  ghost$name <- missing$app_name
  ghost$title <- missing$app_name
  ghost$display_name <- ifelse(has_text(missing$app_name), missing$app_name,
                               missing$source_guid)
  ghost$owner_username <- baseline_owner_username(missing$owner)
  ghost$owner_email <- missing$owner_email
  ghost$owner_label <- ifelse(has_text(ghost$owner_username), ghost$owner_username,
                              "Unresolved owner")
  ghost$app_mode <- missing$content_type
  ghost$app_class <- "No longer on the platform"
  ghost$access_scope <- "Unknown"
  ghost$activity <- "No longer on the platform"
  ghost$published <- FALSE
  ghost$in_baseline <- TRUE
  ghost$on_platform <- FALSE
  ghost$phase <- missing$phase
  ghost$total_events <- NA_real_
  ghost$app_url <- missing$source_url
  for (k in setdiff(BASELINE_COLUMNS, c("source_guid", "phase"))) {
    ghost[[paste0("baseline_", k)]] <- missing[[k]]
  }

  if (!is.null(log)) {
    log_fetch(log, "Scope baseline", "REVIEW", nrow(missing),
              sprintf(paste("%d of %d baseline GUIDs were not found in the catalog.",
                            "They are reported as Deleted rather than dropped."),
                      nrow(missing), nrow(baseline)))
  }
  # bind_rows rather than rbind: it unions the columns, so a ghost carrying a
  # field the catalog happens not to have cannot break the whole read.
  out <- dplyr::bind_rows(catalog, ghost)
  rownames(out) <- NULL
  out
}

# Absence fills the gap the other sources leave. If the register, the tracker
# or a tag already said what happened to an application, that stands: somebody
# may have retired it on purpose and then removed it, and "Retire" says more
# than "Deleted" does. Only an application nobody ever decided about is
# reported as Deleted purely because it is gone.
apply_deleted_status <- function(catalog, register = NULL) {
  if (!nrow(catalog) || !"on_platform" %in% names(catalog)) return(catalog)
  gone <- !as_lgl(catalog$on_platform)
  mark <- gone & catalog$migration_status == "Not decided"
  catalog$migration_status[mark] <- "Deleted"
  catalog$status_source[mark] <- "Not found on the platform"
  catalog$settled <- status_is_settled(catalog$migration_status)
  catalog$decision_recorded <- catalog$migration_status != "Not decided"
  catalog
}

# "Peyman Eshghi (PEshghi)" is one owner, not two. Take the parenthesised
# account name when there is one, so rows for deleted content group with the
# live rows for the same person instead of beside them.
baseline_owner_username <- function(x) {
  x <- trimws(blank_na(x))
  out <- vapply(x, function(one) {
    m <- regmatches(one, regexpr("[(][^()]+[)]", one))
    if (!length(m)) return(one)
    trimws(substr(m, 2L, nchar(m) - 1L))
  }, character(1), USE.NAMES = FALSE)
  out[!has_text(out)] <- NA_character_
  out
}

# --- baseline-derived views -------------------------------------------------

# Phase order comes from the baseline when it says so, and falls back to the
# conventional names, then to whatever else turned up.
phase_factor <- function(x, order_by = NULL) {
  x <- as.character(x)
  lv <- if (!is.null(order_by)) {
    o <- suppressWarnings(as.integer(order_by))
    o[is.na(o)] <- 999L
    u <- unique(data.frame(phase = x, ord = o, stringsAsFactors = FALSE))
    u <- u[order(u$ord, u$phase), , drop = FALSE]
    unique(u$phase)
  } else character(0)
  lv <- unique(c(lv, PHASE_LEVELS, sort(unique(x))))
  factor(x, levels = lv[lv %in% x])
}

# The per-phase table: how each phase splits across the pipeline, from a
# decision to migrate through to content that is gone.
phase_summary <- function(d) {
  if (!nrow(d)) return(data.frame())
  phases <- phase_factor(d$phase, d$baseline_phase_order)
  parts <- split(seq_len(nrow(d)), phases, drop = TRUE)
  rows <- lapply(names(parts), function(ph) {
    i <- parts[[ph]]
    st <- d$migration_status[i]
    # Outreach is not tracked here: every owner is written to, so a
    # "contacted" count only ever restates the total. What the table carries
    # is the retirement pipeline, one column per step.
    empty_df(
      Phase = ph,
      Total = length(i),
      Migrate = sum(st %in% c("Migrated", "In progress", "To migrate")),
      Retire = sum(st == "Retire"),
      Retired = sum(st == "Retired"),
      Deleted = sum(st == "Deleted"),
      Pending = sum(st == "Not decided")
    )
  })
  dplyr::bind_rows(rows)
}

guids_to_verify <- function(d) {
  conf <- tolower(blank_na(d$baseline_guid_match_confidence))
  sum(has_text(conf) & !grepl("direct api guid", conf, fixed = TRUE))
}

# --- the tracker shape ------------------------------------------------------

# The workbook this review runs on is one sheet per phase, one row per
# application, with the identifiers to the right of the names. The inventory
# pin holds a list of tables, which is the right shape for the dashboard and
# the wrong shape for anybody who opens the pin itself - as a list it reads as
# a single record. So the same rows are also written out flat, in the
# workbook's own columns, with Phase standing in for the sheets.
#
# The outreach columns are not here. Every owner in scope is written to, so
# "Response" and "Communication Date" record an intention rather than a fact.
# What the platform knows instead - whether the content is still there, and
# whether it has been locked - takes their place.
TRACKER_COLUMNS <- c("S.No", "Phase", "App Name", "Owner", "Owner Email",
                     "Migration Decision", "Decided from", "On the platform",
                     "Locked", "Usage (90 days)", "Sessions (90d)",
                     "Visits (90d)", "Observed users",
                     "Usage / action recommendation", "Last deployed",
                     "API content name", "Content type", "Owner account",
                     "Backend verification", "Execution status", "Source GUID",
                     "GUID match confidence", "Source URL", "Owner GUID",
                     "Comments")

empty_tracker_table <- function() {
  as.data.frame(stats::setNames(
    replicate(length(TRACKER_COLUMNS), character(0), simplify = FALSE),
    TRACKER_COLUMNS), check.names = FALSE, stringsAsFactors = FALSE)
}

tracker_table <- function(d) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(empty_tracker_table())

  num <- function(nm) suppressWarnings(as.numeric(col_or(d, nm)))
  txt <- function(nm) blank_na(col_or(d, nm))

  # Phase first, then the pipeline, then the name: the order the sheets are
  # read in, so a row keeps roughly the place it had in the workbook.
  phase <- phase_factor(col_or(d, "phase"), col_or(d, "baseline_phase_order"))
  ord <- order(phase, match(col_or(d, "migration_status"), STATUS_LEVELS),
               tolower(txt("display_name")))
  d <- d[ord, , drop = FALSE]
  phase <- phase[ord]

  notes <- txt("decision_notes")
  notes[!has_text(notes)] <- txt("baseline_comments")[!has_text(notes)]

  out <- list(
    # Numbered within the phase, the way each sheet numbers its own rows.
    as.integer(stats::ave(seq_len(nrow(d)), phase, FUN = seq_along)),
    as.character(phase),
    txt("display_name"),
    txt("owner_label"),
    txt("owner_email"),
    txt("migration_status"),
    txt("status_source"),
    as_lgl(col_or(d, "on_platform", default = TRUE)),
    api_flag(col_or(d, "locked", default = NA)),
    txt("activity"),
    num("sessions_events"),
    num("visits_events"),
    num("identified_users"),
    txt("baseline_usage_recommendation"),
    substr(txt("last_deployed"), 1, 10),
    txt("name"),
    txt("app_mode"),
    txt("owner_username"),
    txt("baseline_backend_verification"),
    txt("baseline_execution_status"),
    txt("guid"),
    txt("baseline_guid_match_confidence"),
    txt("app_url"),
    txt("owner_guid"),
    notes
  )
  as.data.frame(stats::setNames(out, TRACKER_COLUMNS),
                check.names = FALSE, stringsAsFactors = FALSE)
}
