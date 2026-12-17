# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - inventory assembly
#
# Reads the content catalog, owners, migration tags, recorded usage and, when
# a target platform is configured, the target catalog. Everything is combined
# into one application-level table plus a fetch log recording exactly which
# calls succeeded, so a failed call is never silently read as a zero.
# ---------------------------------------------------------------------------

INTERACTIVE_MODES <- c("shiny", "rmd-shiny", "quarto-shiny", "python-shiny", "python-dash",
                       "python-streamlit", "python-bokeh", "python-panel", "python-gradio",
                       "jupyter-voila")

STATIC_API_MODES <- c("static", "rmd-static", "quarto-static", "jupyter-static", "api",
                      "python-api", "python-fastapi", "python-flask",
                      "tensorflow-saved-model", "nodejs", "pin")

CLASS_LEVELS <- c("Interactive", "Static or API", "Unpublished draft",
                  "Unclassified content type")

# --- tags -------------------------------------------------------------------

# Connect tags are a two-level tree: a category with no parent, and its values.
migration_tag_values <- function(tags_df, category) {
  none <- empty_df(id = character(0), name = character(0))
  if (is.null(tags_df) || !nrow(tags_df)) return(none)
  id <- col_or(tags_df, "id")
  nm <- col_or(tags_df, "name")
  parent <- col_or(tags_df, "parent_id")
  cat_id <- id[!has_text(parent) & tolower(trimws(nm)) == tolower(trimws(category))]
  if (!length(cat_id)) return(none)
  keep <- parent %in% cat_id
  empty_df(id = id[keep], name = nm[keep])
}

# A tag may arrive as {id, name, ...} or, on some servers, as a bare string.
# Both are handled: field() returns the field of an object, or the string
# itself when there is no object to look inside.
tag_list <- function(it) {
  tg <- pluck(it, "tags")
  if (is.null(tg) || !length(tg)) return(list())
  if (!is.null(names(tg))) list(tg) else tg
}

tag_field <- function(t, field) {
  if (is.list(t)) api_cell(pluck(t, field)) else api_cell(t)
}

content_tag_ids <- function(items) {
  lapply(items, function(it) {
    ids <- vapply(tag_list(it), tag_field, character(1), field = "id", USE.NAMES = FALSE)
    ids[has_text(ids)]
  })
}

content_tag_names <- function(items) {
  vapply(items, function(it) {
    nm <- vapply(tag_list(it), tag_field, character(1), field = "name", USE.NAMES = FALSE)
    nm <- nm[has_text(nm)]
    if (!length(nm)) NA_character_ else paste(sort(unique(nm)), collapse = ", ")
  }, character(1), USE.NAMES = FALSE)
}

# --- status resolution ------------------------------------------------------

# Combine the decision register, the platform tag and the target catalog into
# one status per application, recording which source decided it. Kept separate
# from the fetch so that saving a decision re-resolves instantly, without
# calling the platform again.
resolve_status <- function(catalog, register, cfg) {
  n <- nrow(catalog)
  if (!n) return(catalog)
  if (!"tag_status_raw" %in% names(catalog)) catalog$tag_status_raw <- rep(NA_character_, n)
  if (!"baseline_migration_decision" %in% names(catalog)) {
    catalog$baseline_migration_decision <- rep(NA_character_, n)
  }
  if (!"found_on_target" %in% names(catalog)) catalog$found_on_target <- rep(FALSE, n)
  if (!"locked" %in% names(catalog)) catalog$locked <- rep(FALSE, n)

  register <- coerce_register(register)
  idx <- match(catalog$guid, register$content_guid)
  reg_status <- register$migration_status[idx]

  status <- rep(NA_character_, n)
  source <- rep(NA_character_, n)

  from_register <- has_text(reg_status)
  status[from_register] <- normalize_status(reg_status[from_register])
  source[from_register] <- "Decision register"

  # A decision imported from the tracker counts, but anything recorded in the
  # dashboard since then outranks it.
  from_baseline <- is.na(status) & has_text(catalog$baseline_migration_decision)
  status[from_baseline] <- normalize_status(catalog$baseline_migration_decision[from_baseline])
  source[from_baseline] <- "Scope baseline"

  from_tag <- is.na(status) & has_text(catalog$tag_status_raw)
  status[from_tag] <- normalize_status(catalog$tag_status_raw[from_tag])
  source[from_tag] <- sprintf("Platform tag (%s)", cfg$tag_category)

  from_target <- is.na(status) & as_lgl(catalog$found_on_target)
  status[from_target] <- "Migrated"
  source[from_target] <- "Found on the target platform"

  status[is.na(status)] <- "Not decided"
  source[is.na(source)] <- "No record yet"

  # The lock is the retirement having been carried out, so it outranks every
  # intention recorded above. An application that was migrated and then locked
  # keeps "Migrated": the lock is the end of that story, not a different one.
  locked <- api_flag(col_or(catalog, "locked", default = NA))
  # Only for content the platform still has. Once it is gone it is Deleted,
  # whatever the last thing done to it was.
  here <- if ("on_platform" %in% names(catalog)) as_lgl(catalog$on_platform) else rep(TRUE, n)
  from_lock <- locked & here & !status %in% c("Migrated", "Deleted")
  status[from_lock] <- "Retired"
  source[from_lock] <- "Locked on the platform"

  catalog$migration_status <- status
  catalog$status_source <- source
  catalog$settled <- status_is_settled(status)
  catalog$decision_notes <- register$notes[idx]
  catalog$decided_by <- register$decided_by[idx]
  catalog$decision_date <- register$decision_date[idx]
  catalog$recorded_target_url <- register$target_url[idx]
  catalog$decision_recorded <- status != "Not decided"
  catalog
}

# A compact roll-up, small enough to append to the history pin on every
# snapshot and therefore cheap to plot as a trend.
inventory_summary_row <- function(catalog, at = Sys.time()) {
  counts <- count_levels(catalog$migration_status, STATUS_LEVELS)
  row <- empty_df(
    recorded_utc = iso_utc(at),
    applications = nrow(catalog),
    settled = sum(as_lgl(catalog$settled)),
    decided = sum(catalog$migration_status != "Not decided"),
    active = sum(catalog$activity == "Active", na.rm = TRUE),
    recorded_events = sum(as_num0(catalog$total_events))
  )
  for (s in STATUS_LEVELS) row[[make.names(s)]] <- unname(counts[[s]])
  row
}

# --- main assembly ----------------------------------------------------------

# Which step the read is on, so that a failure can say where it happened
# rather than surfacing a bare R message with no context.
.fetch_state <- new.env(parent = emptyenv())
fetch_current_step <- function() .fetch_state$step %||% NA_character_

fetch_inventory <- function(cfg, progress = NULL) {
  .fetch_state$step <- "connecting to the platform"
  step <- function(msg, value = NULL) {
    .fetch_state$step <- tolower(msg)
    if (is.function(progress)) progress(msg, value)
  }
  log <- new_fetch_log()
  now <- Sys.time()
  window <- list(start = now - cfg$lookback_days * 86400, end = now)

  step("Connecting to the platform", 0.03)
  client <- api_client(cfg$server, cfg$api_key, cfg$timeout_seconds, "source")

  me <- api_whoami(client)
  log_fetch(log, "Identity", "OK", 1L, sprintf("Signed in as %s (%s)", me$username, me$user_role))
  if (isTRUE(cfg$require_admin) && !identical(me$user_role, "administrator")) {
    stop(sprintf(paste0("The API key belongs to '%s' with role '%s'. A full inventory needs an ",
                        "administrator key, otherwise only that user's own content is visible. ",
                        "Set CONNECT_REQUIRE_ADMIN=false to continue with a partial view."),
                 me$username, me$user_role), call. = FALSE)
  }
  server_version <- api_server_version(client)
  caps <- connect_capabilities(server_version)
  log_fetch(log, "Server version", "OK", NA_integer_,
            sprintf("%s. Unified content hits: %s. include=owner,tags: %s.",
                    server_version %||% "not reported",
                    if (isTRUE(caps$content_hits)) "yes" else "no",
                    if (isTRUE(caps$content_include)) "yes" else "no"))
  deadline <- Sys.time() + cfg$fetch_deadline

  step("Reading the content catalog", 0.12)
  # include=owner,tags collapses what would otherwise be two calls per app,
  # but it only exists from 2024.06, and an older server may reject it. Fall
  # back rather than returning a short list.
  includes <- if (isTRUE(caps$content_include)) c("tags,owner", "tags", "") else ""
  catalog_read <- NULL
  for (inc in includes) {
    attempt <- try_section(log, sprintf("Catalog (include=%s)",
                                        if (nzchar(inc)) inc else "none"),
                           cfg$api_key,
                           function() api_collect_content(client, inc, cfg$page_size,
                                                          cfg$catalog_max_pages, log,
                                                          cfg$api_key))
    if (attempt$ok && length(attempt$value$items)) {
      catalog_read <- attempt$value
      break
    }
  }
  if (is.null(catalog_read) || !length(catalog_read$items)) {
    stop(paste("The content catalog came back empty. Check that the API key is an",
               "administrator key for this server."), call. = FALSE)
  }
  items <- catalog_read$items

  catalog <- api_table(items)
  if (!"guid" %in% names(catalog)) stop("The catalog response contained no GUIDs.", call. = FALSE)
  catalog$guid <- tolower(trimws(col_or(catalog, "guid")))
  keep <- has_text(catalog$guid) & !duplicated(catalog$guid)
  catalog <- catalog[keep, , drop = FALSE]
  items <- items[keep]
  rownames(catalog) <- NULL
  guids <- catalog$guid

  step("Resolving owners", 0.22)
  users_res <- try_section(log, "Users", cfg$api_key, function() {
    api_paged_numbered(client, "/v1/users", page_size = cfg$page_size)
  })
  users <- users_res$value %||% data.frame()
  owner_guid <- tolower(col_or(catalog, "owner_guid"))
  user_idx <- if (nrow(users) && "guid" %in% names(users)) {
    match(owner_guid, tolower(col_or(users, "guid")))
  } else {
    rep(NA_integer_, nrow(catalog))
  }
  lookup <- function(field) {
    if (!nrow(users)) return(rep(NA_character_, nrow(catalog)))
    col_or(users, field)[user_idx]
  }
  # include=owner gives the username inline; the directory fills in e-mail and
  # covers servers that ignore the include.
  # include=owner normally gives an object, but a server that gives a bare
  # username instead must not take the whole read down with it.
  inline_owner <- vapply(items, function(it) {
    owner <- pluck(it, "owner")
    if (is.list(owner)) api_cell(pluck(owner, "username")) else api_cell(owner)
  }, character(1), USE.NAMES = FALSE)
  dir_username <- lookup("username")
  catalog$owner_username <- ifelse(has_text(dir_username), dir_username, inline_owner)
  catalog$owner_email <- lookup("email")
  catalog$owner_locked <- lookup("locked")
  catalog$owner_name <- trimws(paste(blank_na(lookup("first_name")), blank_na(lookup("last_name"))))
  catalog$owner_name[!has_text(catalog$owner_name)] <- NA_character_
  catalog$owner_label <- ifelse(has_text(catalog$owner_username), catalog$owner_username,
                                "Unresolved owner")

  step("Reading migration tags", 0.32)
  tags_res <- try_section(log, "Tags", cfg$api_key, function() {
    api_table(api_rows(client$get_json("/v1/tags")))
  })
  tag_values <- migration_tag_values(tags_res$value, cfg$tag_category)
  log_fetch(log, sprintf("Migration tag category '%s'", cfg$tag_category),
            if (nrow(tag_values)) "OK" else "EMPTY", nrow(tag_values),
            if (nrow(tag_values)) paste(tag_values$name, collapse = ", ")
            else "No tag category with this name; status falls back to the register and the target server.")

  catalog$all_tags <- content_tag_names(items)
  ids_per_item <- content_tag_ids(items)
  names_per_item <- lapply(items, function(it) {
    nm <- vapply(tag_list(it), tag_field, character(1), field = "name", USE.NAMES = FALSE)
    nm[has_text(nm)]
  })
  # Match on the tag id, then on the tag name. A tag that arrives as a bare
  # string has no id to match on, and the name is all there is to go by.
  catalog$tag_status_raw <- vapply(seq_along(items), function(i) {
    hit <- tag_values$name[match(ids_per_item[[i]], tag_values$id)]
    hit <- hit[!is.na(hit)]
    if (!length(hit)) {
      by_name <- names_per_item[[i]][names_per_item[[i]] %in% tag_values$name]
      hit <- by_name
    }
    if (!length(hit)) NA_character_ else hit[1]
  }, character(1), USE.NAMES = FALSE)

  step("Reading recorded usage", 0.45)
  usage <- usage_collect(client, cfg, guids, log, window, caps, deadline)
  totals <- usage$totals[match(guids, usage$totals$content_guid), , drop = FALSE]
  for (nm in setdiff(names(totals), "content_guid")) catalog[[nm]] <- totals[[nm]]
  catalog$total_events <- sum_columns(catalog, paste0(USAGE_STREAMS, "_events"))
  if (!isTRUE(usage$ok)) catalog$total_events <- NA_real_

  last_cols <- paste0(USAGE_STREAMS, "_last")
  last_use <- do.call(pmax, c(lapply(last_cols, function(k) parse_time(catalog[[k]])),
                              list(na.rm = TRUE)))
  catalog$last_activity <- ifelse(is.na(last_use), NA_character_, iso_utc(last_use))
  catalog$days_since_activity <- as.numeric(floor(difftime(now, last_use, units = "days")))

  step("Classifying applications", 0.68)
  mode <- tolower(col_or(catalog, "app_mode"))
  bundle <- col_or(catalog, "bundle_id")
  published <- has_text(bundle) & bundle != "0"
  catalog$published <- published
  catalog$app_class <- ifelse(
    !published, "Unpublished draft",
    ifelse(mode %in% INTERACTIVE_MODES, "Interactive",
           ifelse(mode %in% STATIC_API_MODES, "Static or API", "Unclassified content type")))
  # Connect's own lock. Locked content cannot be opened or run, which is how a
  # retirement is actually carried out before anybody deletes anything. A
  # server that does not report the field at all is read as "not locked"
  # rather than as unknown, and the Diagnostics tab says which it was.
  catalog$locked <- api_flag(col_or(catalog, "locked", default = NA))
  catalog$locked_message <- col_or(catalog, "locked_message")
  catalog$last_deployed <- col_or(catalog, "last_deployed_time")
  catalog$days_since_deploy <- as.numeric(floor(difftime(now, parse_time(catalog$last_deployed),
                                                         units = "days")))
  catalog$activity <- usage_activity(catalog, published, usage$ok, now)
  access <- col_or(catalog, "access_type")
  catalog$access_scope <- ifelse(access == "all", "Anyone, including anonymous",
                          ifelse(access == "logged_in", "All signed-in users",
                          ifelse(access == "acl", "Named users and groups", "Unknown")))

  step("Checking the target platform", 0.80)
  target <- target_catalog(cfg, log)
  src_name <- tolower(trimws(col_or(catalog, "name")))
  src_title <- tolower(trimws(col_or(catalog, "title")))
  catalog$found_on_target <- (has_text(src_name) & src_name %in% target$names) |
                             (has_text(src_title) & src_title %in% target$titles)
  catalog$target_match_url <- unname(target$urls[src_name])

  catalog$app_url <- ifelse(has_text(col_or(catalog, "dashboard_url")),
                            col_or(catalog, "dashboard_url"),
                            paste0(cfg$server, "/connect/#/apps/", catalog$guid))
  catalog$display_name <- ifelse(has_text(col_or(catalog, "title")), col_or(catalog, "title"),
                          ifelse(has_text(col_or(catalog, "name")), col_or(catalog, "name"),
                                 catalog$guid))

  step("Reconciling against the scope baseline", 0.88)
  baseline <- tryCatch(baseline_store(cfg)$read(), error = function(e) {
    log_fetch(log, "Scope baseline", "ERROR", NA_integer_,
              substr(conditionMessage(e), 1L, 300L))
    empty_baseline()
  })
  log_fetch(log, "Scope baseline", if (nrow(baseline)) "OK" else "EMPTY", nrow(baseline),
            if (nrow(baseline)) sprintf("Read from %s.", baseline_store(cfg)$describe)
            else "No baseline configured; scope is whatever the catalog returns.")
  catalog <- reconcile_baseline(catalog, baseline, log)

  step("Resolving migration status", 0.92)
  store <- register_store(cfg)
  register <- tryCatch(store$read(), error = function(e) {
    log_fetch(log, "Decision register", "ERROR", NA_integer_,
              substr(api_redact(conditionMessage(e), cfg$api_key), 1L, 300L))
    empty_register()
  })
  catalog <- resolve_status(catalog, register, cfg)
  catalog <- apply_deleted_status(catalog, register)

  log_unrecognised(log, "Register values",
                   register$migration_status[match(catalog$guid, register$content_guid)])
  log_unrecognised(log, "Tag values", catalog$tag_status_raw)

  n_locked <- sum(api_flag(catalog$locked))
  # Whether the server reported the field at all, as opposed to reporting
  # every application as unlocked: those look identical in a count.
  locked_reported <- "locked" %in% names(api_table(items[1]))
  log_fetch(log, "Locked content", if (n_locked) "OK" else "EMPTY", n_locked,
            if (!locked_reported) {
              "This server did not report a 'locked' field. Locking arrived in Connect 2024.08.0, so nothing can be reported as Retired here."
            } else if (n_locked) {
              sprintf("%d of %d applications are locked on the platform, so they are reported as Retired.",
                      n_locked, length(items))
            } else {
              "Nothing is locked on the platform."
            })

  step("Done", 1)
  structure(list(
    catalog = catalog,
    usage_daily = usage$daily,
    register = register,
    tag_values = tag_values,
    log = fetch_log_table(log),
    meta = list(
      server = cfg$server,
      target_server = cfg$target_server,
      server_version = server_version,
      signed_in_as = me$username,
      signed_in_role = me$user_role,
      fetched_at = now,
      window_start = window$start,
      lookback_days = cfg$lookback_days,
      usage_ok = usage$ok,
      usage_truncated = usage$truncated,
      usage_streams = usage$streams,
      capabilities = caps,
      catalog_paged = isTRUE(catalog_read$paged),
      catalog_complete = isTRUE(catalog_read$complete),
      target_checked = isTRUE(cfg$has_target),
      target_complete = isTRUE(target$complete),
      target_n = target$n %||% 0L,
      target_version = target$version %||% NA_character_,
      register_source = store$describe,
      n_apps = nrow(catalog),
      baseline_n = nrow(baseline),
      baseline_source = baseline_store(cfg)$describe,
      locked_n = n_locked,
      locked_reported = locked_reported,
      on_platform = sum(as_lgl(catalog$on_platform)),
      missing_from_platform = sum(!as_lgl(catalog$on_platform)),
      outside_baseline = if (nrow(baseline)) sum(!as_lgl(catalog$in_baseline)) else 0L,
      source = "live"
    )
  ), class = "cad_inventory")
}

# The target is usually a different Connect version from the source, so it
# gets the same adaptive paging rather than a single unguarded request: a
# truncated target list would quietly report migrated content as missing.
target_catalog <- function(cfg, log) {
  none <- list(names = character(0), titles = character(0), urls = character(0),
               complete = FALSE, n = 0L, version = NA_character_)
  if (!isTRUE(cfg$has_target)) {
    log_fetch(log, "Target catalog", "SKIPPED", NA_integer_,
              "CONNECT_TARGET_SERVER / CONNECT_TARGET_API_KEY not set.")
    return(none)
  }
  res <- try_section(log, "Target catalog", cfg$target_api_key, function() {
    tc <- api_client(cfg$target_server, cfg$target_api_key, cfg$timeout_seconds, "target")
    version <- api_server_version(tc)
    log_fetch(log, "Target version", "OK", NA_integer_, version %||% "not reported")
    read <- api_collect_content(tc, "", cfg$page_size, cfg$catalog_max_pages, log,
                                cfg$target_api_key)
    list(table = api_table(read$items), complete = read$complete, version = version)
  })
  if (!res$ok || is.null(res$value) || !nrow(res$value$table)) return(none)
  d <- res$value$table
  tn <- tolower(trimws(col_or(d, "name")))
  tt <- tolower(trimws(col_or(d, "title")))
  list(names = tn[has_text(tn)], titles = tt[has_text(tt)],
       urls = stats::setNames(paste0(cfg$target_server, "/connect/#/apps/",
                                     col_or(d, "guid")), tn),
       complete = isTRUE(res$value$complete), n = nrow(d),
       version = res$value$version)
}

log_unrecognised <- function(log, section, values) {
  odd <- has_text(values) & !status_is_recognised(values)
  if (!any(odd, na.rm = TRUE)) return(invisible(NULL))
  log_fetch(log, section, "REVIEW", sum(odd, na.rm = TRUE),
            sprintf("Unrecognised values reported as 'Not decided': %s",
                    paste(unique(values[odd]), collapse = ", ")))
  invisible(NULL)
}
