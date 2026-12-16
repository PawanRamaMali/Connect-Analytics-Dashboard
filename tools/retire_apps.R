# ---------------------------------------------------------------------------
# Back up applications, and then - separately, and only once the backup has
# been verified - delete them.
#
# Edit the CONFIGURATION block below, then run the whole file: source it in
# RStudio, or Rscript tools/retire_apps.R. There are no command-line options.
#
# Backing up is the default. Nothing is deleted unless DELETE_AFTER_BACKUP is
# TRUE, and a deletion is refused for any application whose bundle did not
# download and verify in the same run, so there is no path to removing
# something that was not captured first.
#
# What a backup holds, per application:
#
#   <guid>/bundle.tar.gz   the deployed bundle, exactly as the server has it
#   <guid>/metadata.json   content record, bundles, permissions, tags, owner
#                          and environment variable NAMES
#   <guid>/checksum.txt    size and SHA-256 of the bundle
#
# Environment variable values are never read. A bundle holds code, not the
# secrets configured against it, so restoring one means setting those again.
# A restore is a redeployment: the content comes back under a new GUID and a
# new URL, not the old one.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

# Paste the GUIDs between the quotes, one per line. Full content URLs are
# fine, as are commas, blank lines and # comments - anything that is not a
# GUID is ignored.
GUIDS <- "
# paste here, for example:
# 3c9ab5c8-9438-4104-b144-db75617f2c4f
# https://connect.example.com/connect/#/apps/c5cf1972-7bb3-479b-8791-76aba7633837
"

# Where the backups go. One folder per run, so nothing is overwritten.
BACKUP_DIR <- file.path("backups", format(Sys.time(), "%Y%m%d_%H%M%S"))

# FALSE backs up and stops, which is what you want the first time. Set TRUE
# only once you have looked at the backup and are ready to remove the content.
DELETE_AFTER_BACKUP <- FALSE

# The number of applications you expect to delete. It has to match exactly,
# which is the point: it makes you count them before anything goes. Leave as
# NA to be asked when running interactively.
CONFIRM_DELETE <- NA_integer_

# Content that was never deployed has no bundle to capture, so only its
# metadata can be saved. TRUE allows deleting those anyway, which is usually
# what a drafts clear-out needs.
ALLOW_NO_BUNDLE <- FALSE

# Taken from the environment so the API key is never written into a file.
# Override here only if you need to point somewhere else.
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

  say <- function(...) message(sprintf(...))
  line <- function() message(strrep("-", 70))

  # --- the list of applications --------------------------------------------

  # Only a leading # is a comment: a Connect content URL contains "#/apps/",
  # so stripping from the first # anywhere would throw away the GUID in
  # exactly the form somebody is most likely to paste.
  rows <- sub("^[[:space:]]*#.*", "", strsplit(GUIDS, "\n", fixed = TRUE)[[1]])
  pattern <- "[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}"
  guids <- unique(tolower(trimws(unlist(regmatches(rows, gregexpr(pattern, rows)),
                                        use.names = FALSE))))
  if (!length(guids)) {
    stop("No GUIDs found. Paste them into GUIDS at the top of this file.", call. = FALSE)
  }

  # --- the connection -------------------------------------------------------

  timeout <- suppressWarnings(as.integer(Sys.getenv("CONNECT_TIMEOUT_SECONDS", "60")))
  if (is.na(timeout)) timeout <- 60L
  client <- api_client(SERVER, key, timeout)
  me <- tryCatch(api_whoami(client), error = function(e) NULL)
  if (is.null(me)) stop("Could not reach the server with that key.", call. = FALSE)

  message("")
  say("Retire applications on %s", SERVER)
  line()
  say("  signed in as        %s (%s)", me$username, me$user_role)
  say("  applications listed %d", length(guids))
  say("  backup folder       %s", BACKUP_DIR)
  say("  mode                %s",
      if (isTRUE(DELETE_AFTER_BACKUP)) "BACK UP, THEN DELETE" else "back up only")
  line()
  if (!identical(me$user_role, "administrator")) {
    message("")
    message("Warning: this key is not an administrator key, so it can only act on")
    message("content it owns. Everything else will fail.")
  }
  dir.create(BACKUP_DIR, recursive = TRUE, showWarnings = FALSE)

  # --- backing up -----------------------------------------------------------

  get_or_null <- function(path) tryCatch(client$get_json(path), error = function(e) NULL)

  # The bundle is binary, so it goes straight to disk rather than through the
  # JSON client.
  download_bundle <- function(guid, bundle_id, path) {
    url <- sprintf("%s/__api__/v1/content/%s/bundles/%s/download", SERVER, guid, bundle_id)
    res <- httr::GET(url, httr::add_headers(Authorization = paste("Key", key)),
                     httr::write_disk(path, overwrite = TRUE),
                     httr::timeout(max(timeout, 300)))
    code <- httr::status_code(res)
    if (code < 200 || code >= 300) {
      unlink(path)
      stop(sprintf("HTTP %d downloading the bundle", code), call. = FALSE)
    }
    path
  }

  back_up_one <- function(guid) {
    dir <- file.path(BACKUP_DIR, guid)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    content <- tryCatch(client$get_json(paste0("/v1/content/", guid)),
                        error = function(e) NULL)
    if (is.null(content)) {
      return(list(guid = guid, ok = FALSE, name = NA_character_,
                  reason = "content not found on the server"))
    }
    title <- api_cell(content$title) %||% api_cell(content$name) %||% guid
    active <- api_cell(content$bundle_id)

    meta <- list(
      captured_utc = iso_utc(Sys.time()), server = SERVER, captured_by = me$username,
      content = content,
      bundles = api_rows(get_or_null(paste0("/v1/content/", guid, "/bundles"))),
      permissions = api_rows(get_or_null(paste0("/v1/content/", guid, "/permissions"))),
      tags = api_rows(get_or_null(paste0("/v1/content/", guid, "/tags"))),
      # Names only. The values are not in the bundle and are never requested,
      # so restoring means setting them again by hand.
      environment_variable_names = api_rows(get_or_null(paste0("/v1/content/", guid,
                                                               "/environment"))),
      owner = get_or_null(paste0("/v1/users/", api_cell(content$owner_guid))))
    jsonlite::write_json(meta, file.path(dir, "metadata.json"), auto_unbox = TRUE,
                         pretty = TRUE, null = "null")

    if (!has_text(active) || active == "0") {
      return(list(guid = guid, ok = FALSE, name = title, no_bundle = TRUE,
                  reason = "no active bundle to download (never deployed)"))
    }
    path <- file.path(dir, "bundle.tar.gz")
    res <- tryCatch({ download_bundle(guid, active, path); TRUE },
                    error = function(e) conditionMessage(e))
    if (!isTRUE(res)) return(list(guid = guid, ok = FALSE, name = title, reason = res))

    size <- file.size(path)
    if (is.na(size) || size <= 0) {
      unlink(path)
      return(list(guid = guid, ok = FALSE, name = title,
                  reason = "the downloaded bundle was empty"))
    }
    sha <- digest::digest(path, algo = "sha256", file = TRUE)
    writeLines(c(sprintf("bytes: %s", format(size, scientific = FALSE)),
                 sprintf("sha256: %s", sha), sprintf("bundle_id: %s", active)),
               file.path(dir, "checksum.txt"))
    list(guid = guid, ok = TRUE, name = title, bundle_id = active, bytes = size,
         sha256 = sha, reason = NA_character_)
  }

  message("")
  message("Backing up")
  line()
  results <- lapply(seq_along(guids), function(i) {
    r <- back_up_one(guids[i])
    if (isTRUE(r$ok)) {
      say("  [%d/%d] %-44s %s", i, length(guids), substr(r$name, 1, 44),
          format(structure(r$bytes, class = "object_size"), units = "auto"))
    } else {
      say("  [%d/%d] %-44s SKIPPED: %s", i, length(guids),
          substr(r$name %||% r$guid, 1, 44), r$reason)
    }
    r
  })

  index <- dplyr::bind_rows(lapply(results, function(r) empty_df(
    guid = r$guid, name = r$name %||% NA_character_, backed_up = isTRUE(r$ok),
    no_bundle = isTRUE(r$no_bundle), bundle_id = r$bundle_id %||% NA_character_,
    bytes = r$bytes %||% NA_real_, sha256 = r$sha256 %||% NA_character_,
    reason = r$reason %||% NA_character_, captured_utc = iso_utc(Sys.time()))))
  index_path <- file.path(BACKUP_DIR, "backup_index.csv")
  utils::write.csv(index, index_path, row.names = FALSE, na = "")

  message("")
  say("Backed up %d of %d. Index: %s", sum(index$backed_up), nrow(index),
      normalizePath(index_path, winslash = "/"))

  if (!isTRUE(DELETE_AFTER_BACKUP)) {
    message("")
    message("Nothing was deleted. Review the backup, then set DELETE_AFTER_BACKUP <- TRUE")
    message("at the top of this file and run it again.")
    return(invisible(index))
  }

  # --- deleting -------------------------------------------------------------

  eligible <- index$backed_up | (isTRUE(ALLOW_NO_BUNDLE) & index$no_bundle)
  deletable <- index$guid[eligible]
  if (!length(deletable)) {
    message("")
    message("Nothing is eligible for deletion, so nothing will be deleted.")
    if (any(index$no_bundle)) {
      message("Some were never deployed and have no bundle. Set ALLOW_NO_BUNDLE <- TRUE")
      message("to delete those on the strength of their metadata alone.")
    }
    return(invisible(index))
  }
  if (any(!eligible)) {
    message("")
    say("%d application(s) will be left alone:", sum(!eligible))
    for (i in which(!eligible)) say("  %s  (%s)", index$guid[i], index$reason[i])
  }
  if (isTRUE(ALLOW_NO_BUNDLE) && any(index$no_bundle & eligible)) {
    message("")
    say("%d of these were never deployed, so only their metadata was captured.",
        sum(index$no_bundle & eligible))
    message("  There is no code to restore for them.")
  }

  message("")
  message("About to permanently delete from the server:")
  line()
  for (g in deletable) say("  %-38s %s", g, index$name[index$guid == g])
  line()
  message("This cannot be undone through this tool. Restoring means redeploying the")
  message("bundle as new content, which gives it a new GUID and URL, and the")
  message("environment variables set against it are not in the backup.")
  message("")

  n <- length(deletable)
  confirmed <- if (!is.na(CONFIRM_DELETE)) {
    identical(as.integer(CONFIRM_DELETE), as.integer(n))
  } else if (interactive()) {
    identical(trimws(readline(sprintf(
      "Type the number of applications to delete (%d) to confirm: ", n))), as.character(n))
  } else {
    FALSE
  }
  if (!confirmed) {
    message("")
    message("Not confirmed, so nothing was deleted. The backup is still on disk.")
    say("Set CONFIRM_DELETE <- %d at the top of this file to go ahead.", n)
    return(invisible(index))
  }

  # Asking the server is the only way to tell a delete that failed from one
  # that worked but whose reply went missing.
  still_present <- function(guid) {
    res <- tryCatch(httr::GET(sprintf("%s/__api__/v1/content/%s", SERVER, guid),
                              httr::add_headers(Authorization = paste("Key", key)),
                              httr::timeout(timeout)), error = function(e) NULL)
    if (is.null(res)) return(NA)
    code <- httr::status_code(res)
    if (code %in% c(404L, 410L)) return(FALSE)
    if (code >= 200L && code < 300L) return(TRUE)
    NA
  }

  delete_one <- function(guid) {
    attempt <- function() {
      res <- tryCatch(httr::DELETE(sprintf("%s/__api__/v1/content/%s", SERVER, guid),
                                   httr::add_headers(Authorization = paste("Key", key)),
                                   httr::timeout(timeout)),
                      error = function(e) structure(conditionMessage(e),
                                                    class = "cad_net_error"))
      if (inherits(res, "cad_net_error")) return(list(ok = FALSE, msg = as.character(res)))
      code <- httr::status_code(res)
      if (code >= 200L && code < 300L) return(list(ok = TRUE, msg = NA_character_))
      list(ok = FALSE, msg = sprintf("HTTP %d", code))
    }
    r <- attempt()
    if (!r$ok) {
      Sys.sleep(1)
      r2 <- attempt()
      if (r2$ok) return(TRUE)
      gone <- still_present(guid)
      if (identical(gone, FALSE)) return(TRUE)
      if (is.na(gone)) return(sprintf("%s (and the server could not be re-checked)", r$msg))
      return(r2$msg)
    }
    # Confirm the success too: a 2xx that left the content in place would
    # otherwise be recorded as a deletion that never happened.
    if (identical(still_present(guid), TRUE)) {
      return("the server accepted the request but the content is still there")
    }
    TRUE
  }

  message("")
  message("Deleting")
  line()
  outcome <- vapply(deletable, function(g) {
    r <- tryCatch(delete_one(g), error = function(e) conditionMessage(e))
    nm <- index$name[index$guid == g]
    if (isTRUE(r)) {
      say("  deleted  %-38s %s", g, nm)
      "deleted"
    } else {
      say("  FAILED   %-38s %s", g, r)
      paste("failed:", r)
    }
  }, character(1), USE.NAMES = FALSE)

  index$deletion <- "not attempted"
  index$deletion[match(deletable, index$guid)] <- outcome
  index$deleted_utc <- ifelse(index$deletion == "deleted", iso_utc(Sys.time()), NA_character_)
  utils::write.csv(index, index_path, row.names = FALSE, na = "")

  message("")
  line()
  say("Deleted %d of %d. Backups and the record of what happened are in %s",
      sum(outcome == "deleted"), length(deletable), normalizePath(BACKUP_DIR, winslash = "/"))
  message("")
  message("Record these removals in the dashboard's decision register, so the review")
  message("shows them as retired rather than merely missing.")
  invisible(index)
}

main()
