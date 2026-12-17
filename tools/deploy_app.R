# ---------------------------------------------------------------------------
# Move one application from the source platform to the target platform.
#
# Edit the CONFIGURATION block below, then run the whole file: source it in
# RStudio, or Rscript tools/deploy_app.R. There are no command-line options.
#
# Given the GUID of an application on the source platform, this takes the
# bundle the platform is currently serving - the exact archive that was
# deployed, not a rebuild from source - creates content for it on the target
# platform, uploads that bundle, and asks the target platform to deploy it.
# The build log is printed as it arrives, so a missing package is visible here
# rather than only in the target platform's own log.
#
# One application at a time, on purpose. A migration is approved application
# by application, and a loop over a list is how the wrong thing gets moved
# quietly.
#
# What it does NOT carry across, because none of it is in the bundle:
#
#   * environment variables - the API never returns their values, so the
#     names are listed at the end and the values are set by hand
#   * who may open it - the new content is private until you say otherwise
#   * schedules, tags, the vanity URL, and the history of past deployments
#
# Nothing on the source platform is changed. It is read, and only read.
# ---------------------------------------------------------------------------


# ------------------------------ CONFIGURATION ------------------------------

# The application to move, as its GUID on the source platform. The dashboard
# shows this on every row; so does the address bar when you open the content.
APP_GUID <- ""

# What to call it on the target platform. Empty keeps the source name and
# title. The name is the one in the URL: lower case, digits, dashes and
# underscores, at least three characters. The title is the one people read.
TARGET_NAME <- ""
TARGET_TITLE <- ""

# TRUE deploys into content that is already on the target platform under that
# name, making the uploaded bundle its current one. FALSE stops instead, which
# is the safe answer when you did not expect to find anything there.
REUSE_EXISTING <- FALSE

# TRUE gives the new content the same access setting as the source. FALSE
# creates it so that only its owner can open it, and prints what the source
# setting was - so an application that anyone could open stays shut until
# somebody opens it deliberately on the target platform.
COPY_ACCESS <- FALSE

# Where to keep the downloaded bundle. Empty uses a temporary file and deletes
# it afterwards. A path here keeps it, which is worth doing if you want to
# deploy the same archive again without reading the source platform twice.
BUNDLE_FILE <- ""

# TRUE downloads the bundle and stops there, without touching the target
# platform at all.
DOWNLOAD_ONLY <- FALSE

# TRUE does it. Until this is TRUE the script reads both platforms, prints
# exactly what it would create and deploy, and changes nothing.
APPLY <- FALSE

# How long to wait for the target platform to finish building, in minutes. The
# build installs the packages the bundle asks for, so a first deployment of a
# large application is slow. Running out of patience here does not cancel the
# build: it carries on, and the target platform shows the result.
WAIT_MINUTES <- 30

# Taken from the environment, so no credential is written into this file. The
# source pair is the one the dashboard already uses.
SOURCE_SERVER <- Sys.getenv("CONNECT_SERVER", unset = "")
SOURCE_API_KEY <- Sys.getenv("CONNECT_API_KEY", unset = "")
TARGET_SERVER <- Sys.getenv("CONNECT_TARGET_SERVER", unset = "")
TARGET_API_KEY <- Sys.getenv("CONNECT_TARGET_API_KEY", unset = "")

# ---------------------------------------------------------------------------


# Where this file is, however it was started. Rscript says so outright;
# source() does not, so the running source() call is found on the stack and
# asked for the connection it is reading.
this_file <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    if (!identical(tryCatch(sys.function(i), error = function(e) NULL), base::source)) next
    fr <- sys.frame(i)
    f <- get0("ofile", envir = fr, inherits = FALSE)
    if (is.null(f)) f <- get0("file", envir = fr, inherits = FALSE)
    if (inherits(f, "connection")) {
      f <- tryCatch(summary(f)$description, error = function(e) NULL)
    }
    if (is.character(f) && nzchar(f[1])) return(normalizePath(f[1], mustWork = FALSE))
  }
  src <- tryCatch(utils::getSrcFilename(main, full.names = TRUE), error = function(e) "")
  if (length(src) && nzchar(src[1])) return(normalizePath(src[1], mustWork = FALSE))
  cmd <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(cmd)) return(normalizePath(sub("^--file=", "", cmd[1]), mustWork = FALSE))
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (is.character(p) && length(p) && nzchar(p[1])) {
      return(normalizePath(p[1], mustWork = FALSE))
    }
  }
  NA_character_
}

main <- function() {

  # --- the shared code ------------------------------------------------------

  here <- tryCatch(dirname(this_file()), error = function(e) NA_character_)
  if (is.na(here) || !nzchar(here)) here <- "tools"
  lib <- file.path(dirname(here), "R")
  if (!dir.exists(lib)) lib <- "R"
  if (!dir.exists(lib)) {
    stop("Run this from the project, so that R/ can be found.", call. = FALSE)
  }
  for (f in sort(list.files(lib, pattern = "[.][Rr]$", full.names = TRUE))) source(f)

  say <- function(...) message(sprintf(...))
  line <- function() message(strrep("-", 72))
  field <- function(label, value) message(sprintf("  %-24s %s", label, value))

  # A name the target platform would reject is a configuration mistake, so it
  # is caught here as well as against the name inherited from the source.
  check_name <- function(nm) {
    if (grepl("^[a-z0-9_-]{3,64}$", nm)) return(invisible(nm))
    stop(sprintf(paste("'%s' cannot be a name on the target platform. Set TARGET_NAME to",
                       "three to sixty-four characters of lower case letters, digits,",
                       "dashes and underscores."), nm), call. = FALSE)
  }

  # --- what was asked for ---------------------------------------------------

  guid <- tolower(trimws(APP_GUID))
  if (!nzchar(guid)) {
    stop("Set APP_GUID at the top of this file to the GUID of the application to move.",
         call. = FALSE)
  }
  if (!grepl("^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$", guid)) {
    stop(sprintf("'%s' is not a GUID. It looks like 0a1b2c3d-4e5f-6789-abcd-ef0123456789.",
                 APP_GUID), call. = FALSE)
  }
  if (!nzchar(SOURCE_SERVER) || !nzchar(SOURCE_API_KEY)) {
    stop("Set CONNECT_SERVER and CONNECT_API_KEY: that is the platform to read from.",
         call. = FALSE)
  }
  if (!isTRUE(DOWNLOAD_ONLY) && (!nzchar(TARGET_SERVER) || !nzchar(TARGET_API_KEY))) {
    stop(paste("Set CONNECT_TARGET_SERVER and CONNECT_TARGET_API_KEY: that is the",
               "platform to deploy to. Or set DOWNLOAD_ONLY <- TRUE to fetch the",
               "bundle and stop."), call. = FALSE)
  }
  if (has_text(TARGET_NAME)) check_name(tolower(trimws(TARGET_NAME)))
  wait_minutes <- suppressWarnings(as.numeric(WAIT_MINUTES))
  if (is.na(wait_minutes) || wait_minutes <= 0) wait_minutes <- 30

  timeout <- suppressWarnings(as.integer(Sys.getenv("CONNECT_TIMEOUT_SECONDS", "60")))
  if (is.na(timeout)) timeout <- 60L

  # normalize_server() answers NA when there is nothing to normalise, and
  # nzchar(NA) is TRUE, which would send an empty target server on to a client
  # that refuses it with an unhelpful message.
  source_server <- blank_na(normalize_server(SOURCE_SERVER))
  target_server <- blank_na(normalize_server(TARGET_SERVER))
  if (nzchar(target_server) && identical(tolower(source_server), tolower(target_server))) {
    stop("The source and the target are the same server. There is nothing to move.",
         call. = FALSE)
  }

  # --- requests that write --------------------------------------------------

  # The dashboard's own client is GET-only on purpose, so the requests that
  # create and deploy are made here, in the tool that is meant to make them.
  call_api <- function(verb, server, key, path, body = NULL, query = list(),
                       as_json = TRUE) {
    url <- paste0(server, "/__api__", path)
    args <- list(url, httr::add_headers(Authorization = paste("Key", key)),
                 query = query, httr::timeout(timeout))
    if (!is.null(body)) {
      args$body <- body
      if (as_json) args$encode <- "json"
    }
    res <- tryCatch(do.call(getExportedValue("httr", verb), args),
                    error = function(e) structure(api_redact(conditionMessage(e), key),
                                                  class = "cad_net_error"))
    if (inherits(res, "cad_net_error")) {
      return(list(ok = FALSE, code = NA_integer_, value = NULL, error = as.character(res)))
    }
    code <- httr::status_code(res)
    parsed <- tryCatch(httr::content(res, as = "parsed", type = "application/json",
                                     encoding = "UTF-8"),
                       error = function(e) NULL)
    if (code >= 200L && code < 300L) {
      return(list(ok = TRUE, code = code, value = parsed, error = NA_character_))
    }
    detail <- tryCatch(api_cell(parsed$error), error = function(e) NULL)
    list(ok = FALSE, code = code, value = parsed,
         error = sprintf("HTTP %d%s", code,
                         if (has_text(detail)) paste0(": ", detail) else ""))
  }

  stop_on <- function(res, what) {
    if (isTRUE(res$ok)) return(invisible(res$value))
    stop(sprintf("%s failed: %s", what, res$error), call. = FALSE)
  }

  # --- both platforms -------------------------------------------------------

  src <- api_client(source_server, SOURCE_API_KEY, timeout)
  me <- tryCatch(api_whoami(src), error = function(e) NULL)
  if (is.null(me)) {
    stop("Could not reach the source platform with that key. Check CONNECT_SERVER.",
         call. = FALSE)
  }
  you <- NULL
  if (nzchar(target_server)) {
    tgt <- api_client(target_server, TARGET_API_KEY, timeout, label = "target")
    you <- tryCatch(api_whoami(tgt), error = function(e) NULL)
    if (is.null(you)) {
      stop(paste("Could not reach the target platform with that key. Check",
                 "CONNECT_TARGET_SERVER and CONNECT_TARGET_API_KEY."), call. = FALSE)
    }
  }

  content <- tryCatch(src$get_json(paste0("/v1/content/", guid)), error = function(e) NULL)
  if (is.null(content)) {
    stop(sprintf(paste("No content with GUID %s on the source platform. It may have been",
                       "deleted, or this key may not be allowed to see it."), guid),
         call. = FALSE)
  }
  bundle_id <- api_cell(content$bundle_id)
  src_name <- api_cell(content$name) %||% ""
  src_title <- api_cell(content$title) %||% src_name
  app_mode <- api_cell(content$app_mode) %||% "unknown"
  access <- api_cell(content$access_type) %||% "acl"

  # Environment variables are not in the bundle and their values are never
  # returned by the API. The names are, and that is the list somebody has to
  # work through on the other side.
  env_names <- tryCatch({
    e <- api_rows(src$get_json(paste0("/v1/content/", guid, "/environment")))
    nm <- vapply(e, function(v) if (is.list(v)) api_cell(v$name) %||% "" else
      as.character(v)[1], character(1), USE.NAMES = FALSE)
    sort(nm[has_text(nm)])
  }, error = function(e) character(0))

  new_name <- if (has_text(TARGET_NAME)) tolower(trimws(TARGET_NAME)) else src_name
  new_title <- if (has_text(TARGET_TITLE)) trimws(TARGET_TITLE) else src_title
  check_name(new_name)

  message("")
  say("Move one application to %s", if (isTRUE(DOWNLOAD_ONLY)) "a local file" else target_server)
  line()
  field("from", source_server)
  field("  signed in as", sprintf("%s (%s)", me$username, me$user_role))
  field("  application", src_title)
  field("  GUID", guid)
  field("  kind", app_mode)
  field("  current bundle", cad_na(bundle_id, "none - never deployed"))
  field("  last deployed", cad_na(api_cell(content$last_deployed_time), "never"))
  field("  owner", cad_na(api_cell(content$owner_guid), "not reported"))
  field("  who may open it", access)
  field("  environment variables", if (length(env_names)) {
    sprintf("%d, listed at the end", length(env_names))
  } else "none recorded")
  if (!isTRUE(DOWNLOAD_ONLY)) {
    field("to", target_server)
    field("  signed in as", sprintf("%s (%s)", you$username, you$user_role))
    field("  name", new_name)
    field("  title", new_title)
    field("  who may open it", if (isTRUE(COPY_ACCESS)) {
      sprintf("%s, copied from the source", access)
    } else "acl - its owner only, until you change it")
  }
  field("mode", if (isTRUE(APPLY)) "APPLY - content will be created and deployed" else
    "dry run - nothing will be created")
  line()

  if (!has_text(bundle_id) || identical(bundle_id, "0")) {
    stop(paste("This application has never been deployed, so there is no bundle to",
               "move. Publish it once on the source platform, or deploy it from its",
               "source code instead."), call. = FALSE)
  }
  if (isTRUE(COPY_ACCESS) && identical(access, "all")) {
    message("")
    message("Warning: COPY_ACCESS is TRUE and this content can be opened by anyone,")
    message("including people who are not signed in. The new content will be the same.")
  }

  # --- what is already on the target ----------------------------------------

  existing <- NULL
  if (!isTRUE(DOWNLOAD_ONLY)) {
    found <- tryCatch(api_rows(tgt$get_json("/v1/content", list(name = new_name))),
                      error = function(e) list())
    mine <- Filter(function(it) identical(api_cell(pluck(it, "name")), new_name), found)
    if (length(mine)) existing <- mine[[1]]
  }
  if (!is.null(existing)) {
    message("")
    say("The target platform already has content named '%s'", new_name)
    field("  GUID", api_cell(existing$guid))
    field("  title", cad_na(api_cell(existing$title), "none"))
    field("  last deployed", cad_na(api_cell(existing$last_deployed_time), "never"))
    if (!isTRUE(REUSE_EXISTING)) {
      stop(paste("Nothing was changed. Either set REUSE_EXISTING <- TRUE to deploy the",
                 "bundle into that content, or set TARGET_NAME to something else."),
           call. = FALSE)
    }
    message("")
    message("REUSE_EXISTING is TRUE, so the bundle will be deployed into it. Its")
    message("existing bundles are kept; this one becomes the current one.")
  }

  if (!isTRUE(APPLY)) {
    message("")
    message("Dry run: nothing was read beyond the two platforms' own descriptions of")
    message("this application, and nothing was created. Set APPLY <- TRUE to go ahead.")
    return(invisible(content))
  }

  # --- the bundle -----------------------------------------------------------

  path <- if (has_text(BUNDLE_FILE)) path.expand(BUNDLE_FILE) else
    tempfile(sprintf("bundle-%s-", substr(guid, 1, 8)), fileext = ".tar.gz")
  keep <- has_text(BUNDLE_FILE)
  if (!keep) on.exit(unlink(path), add = TRUE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  message("")
  say("Downloading bundle %s", bundle_id)
  got <- tryCatch(httr::GET(
    sprintf("%s/__api__/v1/content/%s/bundles/%s/download", source_server, guid, bundle_id),
    httr::add_headers(Authorization = paste("Key", SOURCE_API_KEY)),
    httr::write_disk(path, overwrite = TRUE), httr::timeout(max(timeout, 300L))),
    error = function(e) structure(api_redact(conditionMessage(e), SOURCE_API_KEY),
                                  class = "cad_net_error"))
  if (inherits(got, "cad_net_error")) {
    stop(sprintf("The bundle could not be downloaded: %s", as.character(got)), call. = FALSE)
  }
  if (httr::status_code(got) != 200L) {
    stop(sprintf("The bundle could not be downloaded: HTTP %d", httr::status_code(got)),
         call. = FALSE)
  }
  size <- file.info(path)$size
  if (is.na(size) || size < 100) {
    stop("The downloaded bundle is empty, so there is nothing to deploy.", call. = FALSE)
  }
  field("saved to", path)
  field("size", sprintf("%.1f MB", size / 1024^2))

  if (isTRUE(DOWNLOAD_ONLY)) {
    message("")
    message("DOWNLOAD_ONLY is TRUE, so the target platform was not touched. The bundle")
    message("is the archive the source platform is serving right now.")
    if (!keep) {
      message("")
      message("Set BUNDLE_FILE to keep it: without it the file above is temporary and")
      message("has just been deleted.")
    }
    return(invisible(path))
  }

  # --- the content ----------------------------------------------------------

  if (is.null(existing)) {
    body <- list(name = new_name, title = new_title,
                 access_type = if (isTRUE(COPY_ACCESS)) access else "acl")
    desc <- api_cell(content$description)
    if (has_text(desc)) body$description <- desc
    message("")
    say("Creating content on %s", target_server)
    created <- stop_on(call_api("POST", target_server, TARGET_API_KEY, "/v1/content", body),
                       "Creating the content")
    new_guid <- api_cell(created$guid)
    if (!has_text(new_guid)) {
      stop("The target platform accepted the request but returned no GUID.", call. = FALSE)
    }
    field("created", new_guid)
  } else {
    new_guid <- api_cell(existing$guid)
  }

  message("")
  message("Uploading the bundle")
  up <- stop_on(call_api("POST", target_server, TARGET_API_KEY,
                         sprintf("/v1/content/%s/bundles", new_guid),
                         body = httr::upload_file(path, "application/x-gzip"),
                         as_json = FALSE),
                "Uploading the bundle")
  new_bundle <- api_cell(up$id)
  if (!has_text(new_bundle)) {
    stop("The bundle was accepted but the target platform returned no bundle id.",
         call. = FALSE)
  }
  field("bundle", new_bundle)

  # --- the deployment -------------------------------------------------------

  message("")
  message("Deploying. This is where the packages get installed, so it can take a while.")
  line()
  task <- stop_on(call_api("POST", target_server, TARGET_API_KEY,
                           sprintf("/v1/content/%s/deploy", new_guid),
                           body = list(bundle_id = new_bundle)),
                  "Starting the deployment")
  task_id <- api_cell(task$task_id) %||% api_cell(task$id)
  if (!has_text(task_id)) {
    stop("The deployment started but the target platform returned no task to follow.",
         call. = FALSE)
  }

  # The task endpoint holds the request open until there is something to say,
  # so this is a wait rather than a poll: no sleeping between requests, and
  # the build log arrives line by line.
  deadline <- Sys.time() + wait_minutes * 60
  seen <- 0L
  outcome <- NULL
  repeat {
    st <- call_api("GET", target_server, TARGET_API_KEY,
                   sprintf("/v1/tasks/%s", task_id),
                   query = list(first = seen, wait = 5L), as_json = FALSE)
    if (!isTRUE(st$ok)) {
      message(sprintf("  the build log could not be read: %s", st$error))
      break
    }
    lines <- st$value$output %||% st$value$status %||% list()
    for (l in lines) {
      txt <- api_cell(l)
      if (has_text(txt)) message(sprintf("  %s", txt))
    }
    seen <- suppressWarnings(as.integer(api_cell(st$value$last) %||% NA))
    if (is.na(seen)) seen <- 0L
    if (isTRUE(as_lgl(st$value$finished))) {
      outcome <- st$value
      break
    }
    if (Sys.time() > deadline) break
  }
  line()

  if (is.null(outcome)) {
    message("")
    say(paste("Still building after %g minutes, so this stopped watching. The build",
              "carries on: open the content on the target platform to see how it",
              "ends."), wait_minutes)
    say("  %s/connect/#/apps/%s", target_server, new_guid)
    return(invisible(new_guid))
  }
  code <- suppressWarnings(as.integer(api_cell(outcome$code) %||% NA))
  failed <- (!is.na(code) && code != 0L) || has_text(api_cell(outcome$error))
  if (failed) {
    message("")
    say("The deployment failed: %s", cad_na(api_cell(outcome$error),
                                            sprintf("exit code %s", cad_na(code, "unknown"))))
    message("")
    message("The content exists on the target platform with the bundle uploaded, so it")
    message("can be deployed again once the reason above is dealt with. The usual one")
    message("is a package or an R version the target platform cannot provide.")
    say("  %s/connect/#/apps/%s", target_server, new_guid)
    return(invisible(new_guid))
  }

  # --- and what is left to do -----------------------------------------------

  final <- tryCatch(tgt$get_json(paste0("/v1/content/", new_guid)), error = function(e) NULL)
  url <- api_cell(final$content_url) %||% api_cell(final$dashboard_url) %||%
    sprintf("%s/connect/#/apps/%s", target_server, new_guid)

  message("")
  say("Deployed")
  line()
  field("GUID", new_guid)
  field("address", url)
  field("who may open it", cad_na(api_cell(final$access_type), "not reported"))
  line()

  message("")
  message("What did not come across, because it is not in the bundle:")
  message("")
  if (length(env_names)) {
    message(sprintf("  * %d environment variables. The API never returns their values, so",
                    length(env_names)))
    message("    these have to be set by hand on the target platform:")
    for (nm in env_names) message(sprintf("      %s", nm))
  } else {
    message("  * no environment variables were recorded on the source content")
  }
  message("  * who may open it: the new content is private until you share it")
  message("  * schedules, tags and the vanity URL")
  message("")
  message("Check it opens, then record the decision in the dashboard's register so the")
  message("review shows a migration rather than two copies of the same application.")
  if (keep) {
    message("")
    say("The bundle is still at %s. Delete it when you are done: it holds the whole",
        path)
    message("application, including anything that was packaged with it.")
  }
  invisible(new_guid)
}

main()
