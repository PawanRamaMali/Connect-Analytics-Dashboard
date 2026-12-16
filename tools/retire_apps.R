# ---------------------------------------------------------------------------
# Back up applications, and then - separately, and only once the backup has
# been verified - delete them.
#
#   Rscript tools/retire_apps.R                      paste GUIDs, then Ctrl-D
#   Rscript tools/retire_apps.R guids.txt            one GUID per line
#   Rscript tools/retire_apps.R --guids "abc,def"    inline
#
#   Rscript tools/retire_apps.R guids.txt --delete   back up, verify, delete
#
# Content that was never deployed has no bundle to capture; --allow-no-bundle
# lets those be deleted on the strength of their metadata alone.
#
# Backing up is the default and deleting never happens without --delete. A
# deletion is refused for any application whose bundle did not download and
# verify in this same run, so there is no path to removing something that was
# not captured first.
#
# What a backup contains, per application:
#
#   <guid>/bundle.tar.gz   the deployed bundle, exactly as the server holds it
#   <guid>/metadata.json   content record, bundle list, permissions, tags,
#                          environment variable NAMES, owner, recorded usage
#   <guid>/checksum.txt    size and SHA-256 of the bundle
#
# Environment variable values are never read. A bundle holds code, not the
# secrets configured against it, so restoring one means setting those again.
# ---------------------------------------------------------------------------

root <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1]))
if (is.na(root) || !nzchar(root)) root <- "tools"
for (f in sort(list.files(file.path(dirname(root), "R"), pattern = "[.][Rr]$",
                          full.names = TRUE))) {
  source(f)
}

args <- commandArgs(trailingOnly = TRUE)
take_flag <- function(name) {
  hit <- name %in% args
  args <<- args[args != name]
  hit
}
take_value <- function(prefix) {
  hit <- grep(paste0("^", prefix, "="), args, value = TRUE)
  args <<- args[!args %in% hit]
  if (!length(hit)) NA_character_ else sub(paste0("^", prefix, "="), "", hit[1])
}

do_delete <- take_flag("--delete")
# Content that was never deployed has no bundle to capture. Its metadata is
# still saved, but there is no code to restore, so deleting it needs saying
# out loud rather than being allowed by default.
allow_no_bundle <- take_flag("--allow-no-bundle")
assume_yes <- take_value("--confirm-delete")
out_root <- take_value("--out")
inline <- take_value("--guids")
if (is.na(out_root)) {
  out_root <- file.path("backups", format(Sys.time(), "%Y%m%d_%H%M%S"))
}
infile <- if (length(args)) args[1] else NA_character_

say <- function(...) message(sprintf(...))
line <- function() message(strrep("-", 70))

# --- the list of applications ----------------------------------------------

# Accept a bare GUID, a content URL, a comma or a newline between them, and
# ignore blank lines and comments. Somebody pasting from a spreadsheet or from
# the address bar should not have to tidy it up first.
extract_guids <- function(text) {
  if (!length(text)) return(character(0))
  text <- paste(text, collapse = "\n")
  # Only a leading # is a comment. A Connect content URL contains "#/apps/",
  # so stripping from the first # anywhere would throw away the GUID in
  # exactly the form somebody is most likely to paste.
  text <- sub("^[[:space:]]*#.*", "", strsplit(text, "\n", fixed = TRUE)[[1]])
  found <- regmatches(text, gregexpr("[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}", text))
  unique(tolower(trimws(unlist(found, use.names = FALSE))))
}

source_text <- if (has_text(inline)) {
  inline
} else if (has_text(infile)) {
  if (!file.exists(infile)) stop("No such file: ", infile, call. = FALSE)
  readLines(infile, warn = FALSE)
} else {
  message("Paste the GUIDs, one per line. Finish with Ctrl-D (Ctrl-Z then Enter on Windows).")
  readLines(file("stdin"), warn = FALSE)
}

guids <- extract_guids(source_text)
if (!length(guids)) {
  stop("No GUIDs found. Expected 36-character identifiers; URLs are fine too.",
       call. = FALSE)
}

# --- the connection ---------------------------------------------------------

cfg <- app_config()
if (!config_is_usable(cfg)) {
  stop("Set CONNECT_SERVER and CONNECT_API_KEY first.", call. = FALSE)
}
client <- api_client(cfg$server, cfg$api_key, cfg$timeout_seconds)
me <- tryCatch(api_whoami(client), error = function(e) NULL)
if (is.null(me)) stop("Could not reach the server with that key.", call. = FALSE)

message("")
say("Retire applications on %s", cfg$server)
line()
say("  signed in as        %s (%s)", me$username, me$user_role)
say("  applications listed %d", length(guids))
say("  backup folder       %s", out_root)
say("  mode                %s", if (do_delete) "BACK UP, THEN DELETE" else "back up only")
line()
if (!identical(me$user_role, "administrator")) {
  message("")
  message("Warning: this key is not an administrator key, so it can only act on")
  message("content it owns. Everything else will fail.")
}

dir.create(out_root, recursive = TRUE, showWarnings = FALSE)

# --- backing up -------------------------------------------------------------

# The bundle is a binary file, so it is fetched straight to disk rather than
# through the JSON client.
download_bundle <- function(guid, bundle_id, path) {
  url <- sprintf("%s/__api__/v1/content/%s/bundles/%s/download", cfg$server, guid, bundle_id)
  res <- httr::GET(url, httr::add_headers(Authorization = paste("Key", cfg$api_key)),
                   httr::write_disk(path, overwrite = TRUE),
                   httr::timeout(max(cfg$timeout_seconds, 300)))
  code <- httr::status_code(res)
  if (code < 200 || code >= 300) {
    unlink(path)
    stop(sprintf("HTTP %d downloading the bundle", code), call. = FALSE)
  }
  path
}

get_or_null <- function(path) tryCatch(client$get_json(path), error = function(e) NULL)

back_up_one <- function(guid) {
  dir <- file.path(out_root, guid)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  content <- tryCatch(client$get_json(paste0("/v1/content/", guid)),
                      error = function(e) NULL)
  if (is.null(content)) {
    return(list(guid = guid, ok = FALSE, reason = "content not found on the server",
                name = NA_character_))
  }
  name <- api_cell(content$name) %||% guid
  title <- api_cell(content$title) %||% name

  bundles <- api_rows(get_or_null(paste0("/v1/content/", guid, "/bundles"))) %||% list()
  active <- api_cell(content$bundle_id)
  meta <- list(
    captured_utc = iso_utc(Sys.time()),
    server = cfg$server,
    captured_by = me$username,
    content = content,
    bundles = bundles,
    permissions = api_rows(get_or_null(paste0("/v1/content/", guid, "/permissions"))),
    tags = api_rows(get_or_null(paste0("/v1/content/", guid, "/tags"))),
    # Names only. A bundle does not carry the values and this tool never asks
    # for them, so restoring means setting them again by hand.
    environment_variable_names = api_rows(get_or_null(paste0("/v1/content/", guid,
                                                             "/environment"))),
    owner = get_or_null(paste0("/v1/users/", api_cell(content$owner_guid)))
  )
  jsonlite::write_json(meta, file.path(dir, "metadata.json"), auto_unbox = TRUE,
                       pretty = TRUE, null = "null")

  if (!has_text(active) || active == "0") {
    return(list(guid = guid, ok = FALSE, name = title,
                reason = "no active bundle to download (never deployed)",
                metadata = TRUE, no_bundle = TRUE))
  }

  path <- file.path(dir, "bundle.tar.gz")
  res <- tryCatch({
    download_bundle(guid, active, path)
    TRUE
  }, error = function(e) conditionMessage(e))
  if (!isTRUE(res)) {
    return(list(guid = guid, ok = FALSE, name = title, reason = res, metadata = TRUE))
  }

  size <- file.size(path)
  if (is.na(size) || size <= 0) {
    unlink(path)
    return(list(guid = guid, ok = FALSE, name = title,
                reason = "the downloaded bundle was empty", metadata = TRUE))
  }
  sha <- digest::digest(path, algo = "sha256", file = TRUE)
  writeLines(c(sprintf("bytes: %s", format(size, scientific = FALSE)),
               sprintf("sha256: %s", sha),
               sprintf("bundle_id: %s", active)),
             file.path(dir, "checksum.txt"))

  list(guid = guid, ok = TRUE, name = title, bundle_id = active, bytes = size,
       sha256 = sha, path = path, reason = NA_character_, metadata = TRUE)
}

message("")
message("Backing up")
line()
results <- vector("list", length(guids))
for (i in seq_along(guids)) {
  g <- guids[i]
  r <- back_up_one(g)
  results[[i]] <- r
  if (isTRUE(r$ok)) {
    say("  [%d/%d] %-44s %s", i, length(guids), substr(r$name, 1, 44),
        format(structure(r$bytes, class = "object_size"), units = "auto"))
  } else {
    say("  [%d/%d] %-44s SKIPPED: %s", i, length(guids),
        substr(r$name %||% g, 1, 44), r$reason)
  }
}

index <- dplyr::bind_rows(lapply(results, function(r) empty_df(
  guid = r$guid,
  name = r$name %||% NA_character_,
  backed_up = isTRUE(r$ok),
  bundle_id = r$bundle_id %||% NA_character_,
  bytes = r$bytes %||% NA_real_,
  sha256 = r$sha256 %||% NA_character_,
  no_bundle = isTRUE(r$no_bundle),
  reason = r$reason %||% NA_character_,
  captured_utc = iso_utc(Sys.time()))))
utils::write.csv(index, file.path(out_root, "backup_index.csv"), row.names = FALSE, na = "")

ok <- index$backed_up
message("")
say("Backed up %d of %d. Index: %s", sum(ok), nrow(index),
    normalizePath(file.path(out_root, "backup_index.csv"), winslash = "/"))

if (!do_delete) {
  message("")
  message("Nothing was deleted. Review the backup, then re-run the same command with")
  message("--delete to remove the applications that backed up successfully.")
  quit(status = if (all(ok)) 0 else 1)
}

# --- deleting ---------------------------------------------------------------

# Never-deployed content is deletable only on request, and only because its
# metadata was still captured.
eligible <- ok | (allow_no_bundle & index$no_bundle)
deletable <- index$guid[eligible]
if (!length(deletable)) {
  message("")
  message("Nothing is eligible for deletion, so nothing will be deleted.")
  if (any(index$no_bundle)) {
    message("Some were never deployed and have no bundle. Pass --allow-no-bundle to")
    message("delete those on the strength of their metadata alone.")
  }
  quit(status = 1)
}
if (any(!eligible)) {
  message("")
  say("%d application(s) will be left alone:", sum(!eligible))
  for (i in which(!eligible)) say("  %s  (%s)", index$guid[i], index$reason[i])
}
if (allow_no_bundle && any(index$no_bundle)) {
  message("")
  say("%d of these were never deployed, so only their metadata was captured.",
      sum(index$no_bundle & eligible))
  message("  There is no code to restore for them.")
}

message("")
message("About to permanently delete from the server:")
line()
for (g in deletable) {
  say("  %-38s %s", g, index$name[index$guid == g])
}
line()
message("This cannot be undone through this tool. Restoring means redeploying the")
message("bundle as new content, which gives it a new GUID and URL, and the")
message("environment variables set against it are not in the backup.")
message("")

expected <- as.character(length(deletable))
answer <- if (has_text(assume_yes)) {
  trimws(assume_yes)
} else if (interactive() || isatty(stdin())) {
  cat(sprintf("Type the number of applications to delete (%s) to confirm: ", expected))
  trimws(readLines(file("stdin"), n = 1))
} else {
  ""
}
if (!identical(answer, expected)) {
  message("")
  message("Not confirmed, so nothing was deleted. The backup is still on disk.")
  message(sprintf("To confirm without a prompt, pass --confirm-delete=%s", expected))
  quit(status = 1)
}

# Is the content still there? Asking is the only way to tell a delete that
# failed from one that worked but whose reply went missing.
still_present <- function(guid) {
  res <- tryCatch(
    httr::GET(sprintf("%s/__api__/v1/content/%s", cfg$server, guid),
              httr::add_headers(Authorization = paste("Key", cfg$api_key)),
              httr::timeout(cfg$timeout_seconds)),
    error = function(e) NULL)
  if (is.null(res)) return(NA)          # cannot tell
  code <- httr::status_code(res)
  if (code == 404L || code == 410L) return(FALSE)
  if (code >= 200L && code < 300L) return(TRUE)
  NA
}

# A dropped connection is not the same as a refusal, so one retry, and then
# check the server rather than trusting either answer.
delete_one <- function(guid) {
  attempt <- function() {
    res <- tryCatch(
      httr::DELETE(sprintf("%s/__api__/v1/content/%s", cfg$server, guid),
                   httr::add_headers(Authorization = paste("Key", cfg$api_key)),
                   httr::timeout(cfg$timeout_seconds)),
      error = function(e) structure(conditionMessage(e), class = "cad_net_error"))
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
    if (identical(gone, FALSE)) return(TRUE)        # it did go after all
    if (is.na(gone)) return(sprintf("%s (and the server could not be re-checked)", r$msg))
    return(r2$msg)
  }
  # Confirm the success too: a 2xx that left the content in place would
  # otherwise be recorded as a deletion that never happened.
  gone <- still_present(guid)
  if (identical(gone, TRUE)) return("the server accepted the request but the content is still there")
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
utils::write.csv(index, file.path(out_root, "backup_index.csv"), row.names = FALSE, na = "")

message("")
line()
say("Deleted %d of %d. Backups and the record of what happened are in %s",
    sum(outcome == "deleted"), length(deletable),
    normalizePath(out_root, winslash = "/"))
message("")
message("Record these removals in the dashboard's decision register so the review")
message("shows them as retired rather than merely missing.")
