# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - read-only API client
#
# GET requests only. The client never deploys, never changes permissions,
# never deletes and never reads environment-variable values. Paging links
# returned by the server are re-pinned to the configured host, so a redirected
# or spoofed link can never receive the API key.
# ---------------------------------------------------------------------------

api_redact <- function(msg, key) {
  if (has_text(key)) msg <- gsub(key, "[REDACTED KEY]", msg, fixed = TRUE)
  msg
}

api_client <- function(server, api_key, timeout_seconds = 60L, label = "source") {
  server <- normalize_server(server)
  stopifnot(has_text(server), grepl("^https?://[^/?#]+$", server))
  host <- tolower(httr::parse_url(server)$hostname)
  api_root <- paste0(server, "/__api__")

  resolve <- function(path, query = list()) {
    if (grepl("^https?://", path, ignore.case = TRUE)) {
      u <- httr::parse_url(path)
      if (!identical(tolower(u$hostname %||% ""), host)) {
        stop("Refused an API link pointing at a different host", call. = FALSE)
      }
      p <- u$path %||% ""
      if (!startsWith(p, "__api__/") || grepl("..", p, fixed = TRUE)) {
        stop("Refused an unexpected API path", call. = FALSE)
      }
      list(url = paste0(server, "/", p), query = c(u$query %||% list(), query))
    } else {
      if (!startsWith(path, "/v1/")) stop("Only /v1/ endpoints are permitted", call. = FALSE)
      list(url = paste0(api_root, path), query = query)
    }
  }

  get_json <- function(path, query = list()) {
    tgt <- resolve(path, query)
    if (!startsWith(tgt$url, paste0(api_root, "/"))) {
      stop("Refused an unexpected API URL", call. = FALSE)
    }
    res <- httr::RETRY(
      "GET", tgt$url,
      httr::add_headers(Authorization = paste("Key", api_key), Accept = "application/json"),
      httr::timeout(timeout_seconds),
      httr::config(followlocation = 0L),
      query = tgt$query,
      times = 3L, pause_base = 1, pause_cap = 8,
      terminate_on = c(400L, 401L, 403L, 404L, 405L, 422L),
      quiet = TRUE
    )
    code <- httr::status_code(res)
    if (code == 204L) return(NULL)
    if (code == 401L) stop("HTTP 401: the API key was rejected. Check CONNECT_API_KEY.", call. = FALSE)
    if (code == 403L) stop("HTTP 403: the API key lacks permission for this endpoint.", call. = FALSE)
    if (code < 200L || code >= 300L) {
      stop(sprintf("HTTP %d from %s", code, sub(paste0("^", api_root), "/__api__", tgt$url)),
           call. = FALSE)
    }
    txt <- httr::content(res, as = "text", encoding = "UTF-8")
    if (!nzchar(trimws(txt))) return(NULL)
    jsonlite::fromJSON(txt, simplifyVector = FALSE)
  }

  list(server = server, api_root = api_root, label = label, get_json = get_json)
}

# --- response shaping ------------------------------------------------------

# Some endpoints return a bare array, others wrap it in {results: [...]}.
api_rows <- function(x) {
  if (is.list(x) && !is.null(names(x)) && "results" %in% names(x)) return(x$results)
  x
}

# Flatten one scalar field; nested values become compact JSON so nothing is
# dropped silently from the inventory.
api_cell <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  if (is.atomic(x) && length(x) == 1L) return(as.character(x))
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null"))
}

# Build an all-character data frame column-wise: far faster than one row at a
# time, and tables from different pages always bind together.
api_table <- function(x) {
  if (is.null(x) || length(x) == 0L) return(data.frame())
  if (is.data.frame(x)) return(as.data.frame(x, stringsAsFactors = FALSE))
  if (!is.list(x)) return(data.frame(value = as.character(x), stringsAsFactors = FALSE))
  if (!is.null(names(x))) x <- list(x)
  x <- lapply(x, function(r) if (is.list(r)) r else list(value = r))
  keys <- unique(unlist(lapply(x, names), use.names = FALSE))
  keys <- keys[!is.na(keys) & nzchar(keys)]
  if (!length(keys)) return(data.frame())
  out <- lapply(keys, function(k) {
    vapply(x, function(r) api_cell(r[[k]]), character(1), USE.NAMES = FALSE)
  })
  names(out) <- keys
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
}

# --- paging ----------------------------------------------------------------

# Cursor-paged endpoints (usage instrumentation) expose paging$`next`.
api_paged_cursor <- function(client, endpoint, query = list(), max_pages = 60L,
                             deadline = NULL) {
  pieces <- list()
  seen <- character(0)
  truncated <- FALSE
  page <- client$get_json(endpoint, query)
  i <- 0L
  repeat {
    i <- i + 1L
    if (is.null(page)) break
    if (!is.list(page) || !"results" %in% names(page)) {
      stop("Unexpected paged response shape", call. = FALSE)
    }
    pieces[[length(pieces) + 1L]] <- api_table(page$results)
    nxt <- page$paging[["next"]]
    if (is.null(nxt) || !nzchar(nxt)) break
    if (nxt %in% seen) stop("Repeated pagination cursor; aborting to avoid a loop", call. = FALSE)
    # Two separate brakes: a page count, and a wall-clock budget so that a
    # very large estate cannot leave somebody staring at a blank dashboard.
    if (i >= max_pages || (!is.null(deadline) && Sys.time() > deadline)) {
      truncated <- TRUE
      break
    }
    seen <- c(seen, nxt)
    page <- client$get_json(nxt)
  }
  out <- dplyr::bind_rows(pieces)
  attr(out, "truncated") <- truncated
  out
}

# Page-numbered endpoints (users, groups) expose total / current_page.
api_paged_numbered <- function(client, endpoint, query = list(), page_size = 500L,
                               max_pages = 60L) {
  pieces <- list()
  page_number <- 1L
  repeat {
    page <- client$get_json(endpoint, c(query, list(page_number = page_number,
                                                    page_size = page_size)))
    if (is.null(page)) break
    d <- api_table(api_rows(page))
    if (!nrow(d)) break
    pieces[[length(pieces) + 1L]] <- d
    total <- suppressWarnings(as.integer(page$total %||% NA))
    if (!is.na(total) && page_number * page_size >= total) break
    if (nrow(d) < page_size) break
    page_number <- page_number + 1L
    if (page_number > max_pages) break
  }
  dplyr::bind_rows(pieces)
}

# --- identity --------------------------------------------------------------

api_whoami <- function(client) {
  me <- client$get_json("/v1/user")
  list(
    username  = api_cell(me$username),
    email     = api_cell(me$email),
    user_role = tolower(api_cell(me$user_role) %||% ""),
    guid      = api_cell(me$guid)
  )
}

api_server_version <- function(client) {
  s <- tryCatch(client$get_json("/v1/server_settings"), error = function(e) NULL)
  api_cell(s$version) %||% NA_character_
}

# --- fetch log -------------------------------------------------------------

# One row per API section, so a failed call is recorded rather than silently
# read as a zero.
new_fetch_log <- function() new.env(parent = emptyenv())

log_fetch <- function(log, section, status, rows = NA_integer_, detail = "") {
  log$entries <- c(log$entries %||% list(), list(data.frame(
    section = section, status = status, rows = as.integer(rows), detail = detail,
    checked_utc = iso_utc(Sys.time()), stringsAsFactors = FALSE
  )))
  invisible(NULL)
}

fetch_log_table <- function(log) {
  e <- log$entries %||% list()
  if (!length(e)) {
    return(empty_df(section = character(0), status = character(0), rows = integer(0),
                    detail = character(0), checked_utc = character(0)))
  }
  dplyr::bind_rows(e)
}

# Run one API section, recording success or a redacted failure.
try_section <- function(log, section, key, fn) {
  tryCatch({
    value <- fn()
    n <- if (is.data.frame(value)) nrow(value) else length(value)
    log_fetch(log, section, "OK", n)
    list(ok = TRUE, value = value)
  }, error = function(e) {
    log_fetch(log, section, "ERROR", NA_integer_,
              substr(api_redact(conditionMessage(e), key), 1L, 300L))
    list(ok = FALSE, value = NULL)
  })
}

# --- server version and capabilities ---------------------------------------

# Connect versions read "YYYY.MM.P", sometimes with a build suffix. Compare
# them numerically rather than as strings, so "2024.11.0" < "2026.11.1".
version_parts <- function(v) {
  v <- trimws(as.character(v %||% ""))
  if (!nzchar(v)) return(integer(0))
  v <- sub("[^0-9.].*$", "", v)
  parts <- suppressWarnings(as.integer(strsplit(v, ".", fixed = TRUE)[[1]]))
  parts[!is.na(parts)]
}

version_at_least <- function(have, want) {
  a <- version_parts(have)
  b <- version_parts(want)
  if (!length(a) || !length(b)) return(NA)
  n <- max(length(a), length(b))
  a <- c(a, rep(0L, n - length(a)))
  b <- c(b, rep(0L, n - length(b)))
  for (i in seq_len(n)) {
    if (a[i] > b[i]) return(TRUE)
    if (a[i] < b[i]) return(FALSE)
  }
  TRUE
}

# What this server can do. An unknown version is treated as "not supported"
# for anything optional, and the probe-based paths below find out for real.
connect_capabilities <- function(version) {
  at_least <- function(v) isTRUE(version_at_least(version, v))
  list(
    version = version %||% NA_character_,
    # Unified usage endpoint; before this, sessions and visits are separate.
    content_hits = at_least("2025.04.0"),
    # include=owner,tags on the content list.
    content_include = at_least("2024.06.0"),
    # The hit record carries the content's app mode.
    hits_app_mode = at_least("2026.10.0")
  )
}

# --- content catalog -------------------------------------------------------

# Whether a server paginates GET /v1/content is not something to assume: it
# has changed between releases and is not stated for every version. So ask,
# then check the answer. A wrapped {results,...} response means it paginates;
# a bare array might be everything, or might be a silently truncated first
# page, and the only way to tell is to ask for a second page and see whether
# anything new comes back.
api_collect_content <- function(client, include = NULL, page_size = 500L,
                                max_pages = 500L, log = NULL, key = NULL) {
  base_query <- if (has_text(include)) list(include = include) else list()
  note <- function(status, n, detail) {
    if (!is.null(log)) log_fetch(log, "Catalog paging", status, n, detail)
  }

  first <- client$get_json("/v1/content", base_query)
  if (is.null(first)) return(list(items = list(), paged = FALSE, complete = TRUE))

  # A page can contain something that is not a content item at all: an error
  # body served with a 200, an envelope, a bare string. Keep only what has a
  # GUID, so nothing downstream has to defend itself against the rest.
  guid_of <- function(x) {
    g <- pluck(x, "guid")
    if (is.null(g)) NA_character_ else tolower(trimws(as.character(g)[1]))
  }
  keep_items <- function(rows) {
    if (!length(rows)) return(list())
    ok <- vapply(rows, is_content_item, logical(1))
    if (!all(ok)) {
      note("REVIEW", sum(!ok),
           sprintf("Ignored %d response %s with no content GUID.", sum(!ok),
                   if (sum(!ok) == 1L) "entry" else "entries"))
    }
    rows[ok]
  }

  # Case 1: the server returned a paging envelope, so it paginates.
  if (is.list(first) && !is.null(names(first)) && "results" %in% names(first)) {
    items <- list()
    seen <- character(0)
    page <- 1L
    repeat {
      res <- if (page == 1L) first else {
        client$get_json("/v1/content", c(base_query,
                                         list(page_number = page, page_size = page_size)))
      }
      rows <- keep_items(api_rows(res))
      if (!length(rows)) break
      ids <- vapply(rows, guid_of, character(1), USE.NAMES = FALSE)
      fresh <- !ids %in% seen
      if (!any(fresh)) break
      items <- c(items, rows[fresh])
      seen <- c(seen, ids[fresh])
      total <- suppressWarnings(as.integer(pluck(res, "total") %||% NA))
      if (!is.na(total) && length(seen) >= total) break
      # Deliberately no "fewer rows than I asked for, so that was the last
      # page" shortcut: servers cap page_size to their own maximum, so every
      # page comes back short and that test would stop after page one. Stop
      # on an empty page, on a page with nothing new, or on the reported
      # total - all three of which are true regardless of the server's cap.
      page <- page + 1L
      if (page > max_pages) {
        note("TRUNCATED", length(items),
             sprintf("Stopped after %d pages of the content list.", max_pages))
        return(list(items = items, paged = TRUE, complete = FALSE))
      }
    }
    note("OK", length(items), sprintf("Server paginates the content list; read %d pages.", page))
    return(list(items = items, paged = TRUE, complete = TRUE))
  }

  # Case 2: a bare array. Probe for a second page before trusting it.
  items <- keep_items(if (is.list(first) && is.null(names(first))) first else list(first))
  if (!length(items)) return(list(items = list(), paged = FALSE, complete = TRUE))
  seen <- vapply(items, guid_of, character(1), USE.NAMES = FALSE)

  probe <- tryCatch(
    keep_items(api_rows(client$get_json(
      "/v1/content", c(base_query, list(page_number = 2L, page_size = page_size))))),
    error = function(e) NULL)
  probe_ids <- if (length(probe)) vapply(probe, guid_of, character(1), USE.NAMES = FALSE) else character(0)
  if (!length(probe_ids) || !any(!probe_ids %in% seen)) {
    note("OK", length(items),
         "Server returns the whole content list in one response; a second page added nothing.")
    return(list(items = items, paged = FALSE, complete = TRUE))
  }

  # The probe found content the first response did not have, so the bare call
  # was a truncated first page after all. Keep going from page two.
  items <- c(items, probe[!probe_ids %in% seen])
  seen <- c(seen, probe_ids[!probe_ids %in% seen])
  page <- 3L
  repeat {
    rows <- keep_items(api_rows(client$get_json(
      "/v1/content", c(base_query, list(page_number = page, page_size = page_size)))))
    if (!length(rows)) break
    ids <- vapply(rows, guid_of, character(1), USE.NAMES = FALSE)
    fresh <- !ids %in% seen
    if (!any(fresh)) break
    items <- c(items, rows[fresh])
    seen <- c(seen, ids[fresh])
    page <- page + 1L
    if (page > max_pages) {
      note("TRUNCATED", length(items),
           sprintf("Stopped after %d pages of the content list.", max_pages))
      return(list(items = items, paged = TRUE, complete = FALSE))
    }
  }
  note("OK", length(items),
       sprintf("Bare content list was a first page only; paged to %d pages.", page - 1L))
  list(items = items, paged = TRUE, complete = TRUE)
}
