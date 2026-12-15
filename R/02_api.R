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
api_paged_cursor <- function(client, endpoint, query = list(), max_pages = 60L) {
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
    if (i >= max_pages) {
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
