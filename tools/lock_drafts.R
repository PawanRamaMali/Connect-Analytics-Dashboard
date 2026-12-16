# ---------------------------------------------------------------------------
# Lock the applications in one phase of the scope, so visits stop and the
# owner sees a message instead of the content.
#
# Edit the CONFIGURATION block below, then run the whole file: source it in
# RStudio, or Rscript tools/lock_drafts.R. There are no command-line options.
#
# Locking is the gentlest step in a migration. Unlike deleting, it is fully
# reversible from this same file - set UNLOCK <- TRUE - and nothing is thrown
# away. It is the right move for the drafts phase: content nobody has opened
# that would still quietly consume a licence seat, a schedule or a process
# slot. What it does, per Connect's own documentation:
#
#   * running processes are terminated
#   * scheduled runs are paused
#   * new deployments and new visits are blocked
#   * the item is hidden from search, unless the search uses is:locked or
#     names the GUID
#   * visitors see LOCK_MESSAGE, which may be written in Markdown
#
# Locking needs Connect 2024.08.0 or newer, where the feature was introduced,
# and an API key that can update the content: its owner, or an administrator.
# This file checks both before it changes anything.
#
# A caution from the documentation worth repeating: a lock pauses a schedule,
# it does not remove it. If content is to stay locked for good, clear its
# schedule as well, or unlocking it later will start the runs again.
#
# Nothing is changed unless APPLY is TRUE. The first run prints what it would
# do and writes that plan to a CSV.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

# Which phase of the scope list to act on, matched case-insensitively. This
# is the phase as the tracker names it, the same one the dashboard shows.
PHASE <- "Drafts"

# Paste GUIDs between the quotes to act on exactly those instead, ignoring
# PHASE. Full content URLs are fine, as are commas, blank lines and
# # comments - anything that is not a GUID is ignored.
GUIDS <- "
# paste here, for example:
# 3c9ab5c8-9438-4104-b144-db75617f2c4f
"

# Where the list of application ids comes from. Leave empty to use whatever
# the dashboard is configured to read - CONNECT_BASELINE_PATH, or
# CONNECT_BASELINE_PIN when the scope lives in a pin.
SCOPE_FILE <- file.path("data", "scope_app_ids.json")

# What a visitor sees instead of the content. Markdown is supported. Keep it
# short, say why, say it is reversible, and name somebody: a locked page with
# no route back is how a migration earns its reputation.
LOCK_MESSAGE <- paste(
  "### This application has been locked for the platform migration",
  "",
  "It was identified as a draft - no recorded use over the review window - so",
  "it has been locked rather than migrated or deleted. **Nothing has been",
  "deleted, and this can be undone the same day.**",
  "",
  "If you still need it, reply to the migration e-mail you were sent, or",
  "contact the platform team, and it will be unlocked or moved to the new",
  "server.",
  sep = "\n")

# FALSE prints the plan and changes nothing, which is what you want first.
APPLY <- FALSE

# TRUE reverses it: clears the lock and the message on the same applications.
UNLOCK <- FALSE

# Extra caution: TRUE acts only on content the server says was never deployed,
# whatever the scope list claims. A phase is somebody's judgement; an absent
# bundle is the server's own record.
ONLY_NEVER_DEPLOYED <- FALSE

# The number of applications you expect to change. It has to match exactly,
# which is the point: it makes you count them first. Leave as NA to be asked
# when running interactively.
CONFIRM_COUNT <- NA_integer_

# Where the plan, and then the outcome, is written. One file per run.
REPORT_CSV <- file.path("locks", sprintf("lock_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S")))

# Taken from the environment so the API key is never written into a file.
SERVER <- Sys.getenv("CONNECT_SERVER", unset = "")
API_KEY <- Sys.getenv("CONNECT_API_KEY", unset = "")

# ---------------------------------------------------------------------------


main <- function() {

  # --- the shared code ------------------------------------------------------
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

  key <- API_KEY
  if (!nzchar(key) && interactive() &&
      requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    key <- rstudioapi::askForPassword("Connect administrator API key")
  }
  if (!nzchar(SERVER) || !nzchar(key %||% "")) {
    stop("Set CONNECT_SERVER and CONNECT_API_KEY, or fill them in at the top of this file.",
         call. = FALSE)
  }
  if (isTRUE(UNLOCK) && !isTRUE(APPLY)) {
    message("UNLOCK is set, so this run would clear locks rather than set them.")
  }

  say <- function(...) message(sprintf(...))
  line <- function() message(strrep("-", 74))
  action <- if (isTRUE(UNLOCK)) "unlock" else "lock"

  # --- which applications ---------------------------------------------------

  # Only a leading # is a comment: a Connect content URL contains "#/apps/",
  # so stripping from the first # anywhere would throw away the GUID in
  # exactly the form somebody is most likely to paste.
  rows <- sub("^[[:space:]]*#.*", "", strsplit(GUIDS, "\n", fixed = TRUE)[[1]])
  pattern <- "[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}"
  pasted <- unique(tolower(trimws(unlist(regmatches(rows, gregexpr(pattern, rows)),
                                         use.names = FALSE))))

  scope <- NULL
  if (length(pasted)) {
    guids <- pasted
    source_label <- sprintf("%d GUID(s) pasted into this file", length(guids))
  } else {
    scope <- if (has_text(SCOPE_FILE)) {
      coerce_baseline(read_baseline_file(SCOPE_FILE))
    } else {
      baseline_store(app_config())$read()
    }
    if (is.null(scope) || !nrow(scope)) {
      stop("No scope list could be read. Point SCOPE_FILE at the application id file, ",
           "or paste GUIDs into GUIDS.", call. = FALSE)
    }
    keep <- tolower(blank_na(scope$phase)) == tolower(PHASE)
    if (!any(keep)) {
      stop(sprintf("No applications are in the '%s' phase. The list holds: %s", PHASE,
                   paste(sort(unique(blank_na(scope$phase))), collapse = ", ")),
           call. = FALSE)
    }
    scope <- scope[keep, , drop = FALSE]
    guids <- unique(tolower(trimws(scope$source_guid)))
    source_label <- sprintf("the '%s' phase of %s", PHASE,
                            if (has_text(SCOPE_FILE)) SCOPE_FILE else "the configured scope")
  }
  guids <- guids[grepl(sprintf("^%s$", pattern), guids)]
  if (!length(guids)) stop("No usable GUIDs to work from.", call. = FALSE)

  # --- the connection -------------------------------------------------------

  timeout <- suppressWarnings(as.integer(Sys.getenv("CONNECT_TIMEOUT_SECONDS", "60")))
  if (is.na(timeout)) timeout <- 60L
  client <- api_client(SERVER, key, timeout)
  me <- tryCatch(api_whoami(client), error = function(e) NULL)
  if (is.null(me)) stop("Could not reach the server with that key.", call. = FALSE)
  version <- api_server_version(client)

  message("")
  say("%s applications on %s", if (isTRUE(UNLOCK)) "Unlock" else "Lock", SERVER)
  line()
  say("  signed in as        %s (%s)", me$username, me$user_role)
  say("  platform version    %s", cad_na(version, "not reported"))
  say("  working from        %s", source_label)
  say("  applications        %d", length(guids))
  say("  mode                %s",
      if (isTRUE(APPLY)) sprintf("APPLY - content will be %sed", action) else
        "dry run - nothing will be changed")
  line()

  # Locking arrived in 2024.08.0. On anything older the PATCH is accepted and
  # quietly ignored, which would be reported here as a success.
  supported <- version_at_least(version, "2024.08.0")
  if (identical(supported, FALSE)) {
    stop(sprintf(paste("This server reports %s. Content locking was added in Connect",
                       "2024.08.0, so there is nothing to set here."), version),
         call. = FALSE)
  }
  if (is.na(supported)) {
    message("")
    message("The server did not report a version, so support for locking could not be")
    message("confirmed. Each change is verified by reading the content back.")
  }
  if (!identical(me$user_role, "administrator")) {
    message("")
    message("Warning: this key is not an administrator key. Locking needs permission to")
    message("update the content, so anything this user does not own will fail.")
  }

  # --- what is actually there -----------------------------------------------

  named <- if (is.null(scope)) stats::setNames(rep(NA_character_, length(guids)), guids) else
    stats::setNames(scope$app_name[match(guids, tolower(trimws(scope$source_guid)))], guids)

  look_at <- function(guid) {
    content <- tryCatch(client$get_json(paste0("/v1/content/", guid)),
                        error = function(e) NULL)
    if (is.null(content)) {
      return(list(guid = guid, found = FALSE, name = named[[guid]] %||% NA_character_,
                  locked = NA, bundle = NA_character_,
                  skip = "not on the server (deleted, or not visible to this key)"))
    }
    locked <- isTRUE(as_lgl(api_cell(content$locked)))
    bundle <- api_cell(content$bundle_id)
    deployed <- has_text(bundle) && !identical(bundle, "0")
    skip <- NA_character_
    if (!isTRUE(UNLOCK) && locked) skip <- "already locked"
    if (isTRUE(UNLOCK) && !locked) skip <- "not locked"
    if (is.na(skip) && isTRUE(ONLY_NEVER_DEPLOYED) && deployed) {
      skip <- "has a deployed bundle, and ONLY_NEVER_DEPLOYED is TRUE"
    }
    list(guid = guid, found = TRUE,
         name = api_cell(content$title) %||% api_cell(content$name) %||%
           named[[guid]] %||% guid,
         owner_guid = api_cell(content$owner_guid), locked = locked,
         bundle = bundle, deployed = deployed,
         app_mode = api_cell(content$app_mode),
         last_deployed = api_cell(content$last_deployed_time),
         skip = skip)
  }

  message("")
  message("Reading the current state")
  line()
  state <- lapply(seq_along(guids), function(i) {
    r <- look_at(guids[i])
    if (i %% 25 == 0 || i == length(guids)) say("  read %d of %d", i, length(guids))
    r
  })

  plan <- dplyr::bind_rows(lapply(state, function(r) empty_df(
    guid = r$guid, name = r$name %||% NA_character_, found = isTRUE(r$found),
    locked_before = if (is.null(r$locked) || is.na(r$locked)) NA else isTRUE(r$locked),
    deployed = if (is.null(r$deployed)) NA else isTRUE(r$deployed),
    app_mode = r$app_mode %||% NA_character_,
    last_deployed = r$last_deployed %||% NA_character_,
    action = if (has_text(r$skip)) "skip" else action,
    reason = r$skip %||% NA_character_)))

  eligible <- plan$action == action
  dir.create(dirname(REPORT_CSV), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(plan, REPORT_CSV, row.names = FALSE, na = "")

  message("")
  say("To %s : %d", action, sum(eligible))
  say("To skip : %d", sum(!eligible))
  if (any(!eligible)) {
    for (why in unique(plan$reason[!eligible])) {
      say("   %3d  %s", sum(!eligible & plan$reason == why), why)
    }
  }
  message("")
  say("Plan written to %s", normalizePath(REPORT_CSV, winslash = "/"))

  if (!sum(eligible)) {
    message("")
    say("Nothing to %s.", action)
    return(invisible(plan))
  }

  if (!isTRUE(UNLOCK)) {
    message("")
    message("The message visitors will see:")
    line()
    for (l in strsplit(LOCK_MESSAGE, "\n", fixed = TRUE)[[1]]) message("  ", l)
    line()
  }

  if (!isTRUE(APPLY)) {
    message("")
    message("Dry run: nothing was changed. Read the plan, then set APPLY <- TRUE at the")
    message("top of this file and run it again.")
    return(invisible(plan))
  }

  # --- confirmation ---------------------------------------------------------

  n <- sum(eligible)
  message("")
  say("About to %s %d application(s) on %s.", action, n, SERVER)
  if (!isTRUE(UNLOCK)) {
    message("Visits and scheduled runs stop until they are unlocked. Nothing is deleted,")
    message("and UNLOCK <- TRUE in this file reverses it.")
  }
  confirmed <- if (!is.na(CONFIRM_COUNT)) {
    identical(as.integer(CONFIRM_COUNT), as.integer(n))
  } else if (interactive()) {
    identical(trimws(readline(sprintf("Type the number to %s (%d) to confirm: ",
                                      action, n))), as.character(n))
  } else {
    FALSE
  }
  if (!confirmed) {
    message("")
    message("Not confirmed, so nothing was changed.")
    say("Set CONFIRM_COUNT <- %d at the top of this file to go ahead.", n)
    return(invisible(plan))
  }

  # --- the change -----------------------------------------------------------

  # The dashboard's own client is GET-only on purpose, so the one request that
  # writes is made here, in the tool that is meant to write.
  patch_lock <- function(guid) {
    body <- if (isTRUE(UNLOCK)) list(locked = FALSE) else
      list(locked = TRUE, locked_message = LOCK_MESSAGE)
    res <- tryCatch(httr::PATCH(sprintf("%s/__api__/v1/content/%s", SERVER, guid),
                                httr::add_headers(Authorization = paste("Key", key)),
                                body = body, encode = "json",
                                httr::timeout(timeout)),
                    error = function(e) structure(conditionMessage(e),
                                                  class = "cad_net_error"))
    if (inherits(res, "cad_net_error")) return(list(ok = FALSE, msg = as.character(res)))
    code <- httr::status_code(res)
    if (code >= 200L && code < 300L) return(list(ok = TRUE, msg = NA_character_))
    detail <- tryCatch(api_cell(httr::content(res, "parsed")$error), error = function(e) NULL)
    list(ok = FALSE, msg = sprintf("HTTP %d%s", code,
                                   if (has_text(detail)) paste0(": ", detail) else ""))
  }

  # Asking the server is the only way to tell a change that worked from a 2xx
  # that did nothing, which is exactly what an older server would return.
  verify <- function(guid) {
    content <- tryCatch(client$get_json(paste0("/v1/content/", guid)),
                        error = function(e) NULL)
    if (is.null(content)) return(NA)
    isTRUE(as_lgl(api_cell(content$locked)))
  }

  message("")
  say("%sing", if (isTRUE(UNLOCK)) "Unlock" else "Lock")
  line()
  targets <- which(eligible)
  outcome <- vapply(targets, function(i) {
    g <- plan$guid[i]
    r <- patch_lock(g)
    if (!isTRUE(r$ok)) {
      say("  FAILED   %-38s %s", g, r$msg)
      return(paste("failed:", r$msg))
    }
    now <- verify(g)
    want <- !isTRUE(UNLOCK)
    if (is.na(now)) {
      say("  unsure   %-38s accepted, but it could not be read back", g)
      return("accepted but not verified")
    }
    if (!identical(now, want)) {
      say("  FAILED   %-38s accepted, but it is still %s", g,
          if (now) "locked" else "unlocked")
      return("accepted but the state did not change")
    }
    say("  %-8s %-38s %s", if (want) "locked" else "unlocked", g,
        substr(plan$name[i] %||% "", 1, 30))
    if (want) "locked" else "unlocked"
  }, character(1), USE.NAMES = FALSE)

  plan$outcome <- "not attempted"
  plan$outcome[targets] <- outcome
  plan$changed_utc <- ifelse(plan$outcome %in% c("locked", "unlocked"),
                             iso_utc(Sys.time()), NA_character_)
  utils::write.csv(plan, REPORT_CSV, row.names = FALSE, na = "")

  done <- sum(outcome %in% c("locked", "unlocked"))
  message("")
  line()
  say("%s %d of %d. The record of what happened is in %s",
      if (isTRUE(UNLOCK)) "Unlocked" else "Locked", done, length(targets),
      normalizePath(REPORT_CSV, winslash = "/"))
  if (!isTRUE(UNLOCK) && done > 0) {
    message("")
    message("A lock pauses a schedule, it does not clear one. If any of these are to")
    message("stay locked for good, clear their schedules too, or unlocking them later")
    message("will start those runs again.")
    message("")
    message("Record this in the dashboard's decision register, so the review shows the")
    message("decision rather than only the lock.")
  }
  invisible(plan)
}

main()
