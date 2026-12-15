# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - recorded usage
#
# Which endpoints to read depends on the server version:
#
#   before 2025.04   two separate streams. An *interactive session* is somebody
#                    using a Shiny or Streamlit application; a *content visit*
#                    is somebody opening a report, a document or an API. The
#                    visits endpoint explicitly excludes Shiny, so the two do
#                    not overlap and adding them is correct.
#   2025.04 onwards  one unified *content hits* stream covering everything.
#
# Raw events are aggregated to one row per application per day and then thrown
# away. That is small enough to snapshot, it is what every chart needs, and it
# means no individual's event log is carried around.
#
# A zero means "no recorded events were returned" and never "nobody uses
# this". When a query fails or is cut short the caller is told, so the absence
# is reported as unknown rather than as zero.
# ---------------------------------------------------------------------------

USAGE_STREAMS <- c("sessions", "visits", "hits")

empty_usage_daily <- function() {
  empty_df(content_guid = character(0), date = as.Date(character(0)),
           sessions = integer(0), visits = integer(0), hits = integer(0))
}

empty_usage_totals <- function(guids = character(0)) {
  n <- length(guids)
  out <- empty_df(content_guid = guids)
  for (s in USAGE_STREAMS) {
    out[[paste0(s, "_events")]] <- rep(0L, n)
    out[[paste0(s, "_users")]] <- rep(0L, n)
    out[[paste0(s, "_last")]] <- rep(NA_character_, n)
  }
  out$identified_users <- rep(0L, n)
  out
}

# --- collection -------------------------------------------------------------

# Pull one instrumentation stream and reduce it to (guid, user, time) rows.
usage_stream <- function(client, cfg, log, section, endpoint, time_fields, window,
                         deadline = NULL) {
  query <- list(from = iso_utc(window$start), to = iso_utc(window$end),
                limit = cfg$page_size, asc_order = "true")
  res <- try_section(log, section, cfg$api_key, function() {
    api_paged_cursor(client, endpoint, query, cfg$max_usage_pages, deadline = deadline)
  })
  if (!res$ok) return(list(ok = FALSE, events = NULL, truncated = FALSE))

  d <- res$value
  truncated <- isTRUE(attr(d, "truncated"))
  if (truncated) {
    log_fetch(log, section, "TRUNCATED", nrow(d),
              sprintf(paste("Stopped after %s events. Raise CONNECT_MAX_USAGE_PAGES or",
                            "CONNECT_FETCH_DEADLINE_SECONDS, or shorten",
                            "CONNECT_USAGE_LOOKBACK_DAYS."), fmt_int(nrow(d))))
  }
  if (!nrow(d) || !"content_guid" %in% names(d)) {
    return(list(ok = TRUE, truncated = truncated,
                events = empty_df(content_guid = character(0), user_guid = character(0),
                                  t = as.POSIXct(character(0), tz = "UTC"))))
  }
  field <- time_fields[time_fields %in% names(d)]
  if (!length(field)) {
    log_fetch(log, section, "REVIEW", nrow(d),
              sprintf("No recognised timestamp field. Saw: %s",
                      paste(utils::head(names(d), 12), collapse = ", ")))
  }
  times <- if (length(field)) parse_time(d[[field[1]]]) else
    as.POSIXct(rep(NA_real_, nrow(d)), origin = "1970-01-01", tz = "UTC")
  list(
    ok = TRUE,
    truncated = truncated,
    events = empty_df(content_guid = tolower(trimws(col_or(d, "content_guid"))),
                      user_guid = col_or(d, "user_guid"),
                      t = times)
  )
}

# Aggregate one stream to per-application, per-day counts.
usage_count_days <- function(events, value_name) {
  blank <- empty_df(content_guid = character(0), date = as.Date(character(0)))
  blank[[value_name]] <- integer(0)
  if (is.null(events) || !nrow(events)) return(blank)
  keep <- has_text(events$content_guid) & !is.na(events$t)
  e <- events[keep, , drop = FALSE]
  if (!nrow(e)) return(blank)
  tb <- table(e$content_guid, as.Date(e$t, tz = "UTC"))
  idx <- which(tb > 0, arr.ind = TRUE)
  out <- empty_df(content_guid = rownames(tb)[idx[, 1]],
                  date = as.Date(colnames(tb)[idx[, 2]]))
  out[[value_name]] <- as.integer(tb[idx])
  out
}

usage_count_totals <- function(events, guids, prefix) {
  n <- length(guids)
  out <- empty_df(content_guid = guids)
  out[[paste0(prefix, "_events")]] <- rep(0L, n)
  out[[paste0(prefix, "_users")]] <- rep(0L, n)
  out[[paste0(prefix, "_last")]] <- rep(NA_character_, n)
  if (is.null(events) || !nrow(events)) return(out)
  idx <- split(seq_len(nrow(events)), factor(events$content_guid, levels = guids))
  out[[paste0(prefix, "_events")]] <- vapply(idx, length, integer(1), USE.NAMES = FALSE)
  out[[paste0(prefix, "_users")]] <- vapply(idx, function(i) {
    u <- events$user_guid[i]
    length(unique(u[has_text(u)]))
  }, integer(1), USE.NAMES = FALSE)
  out[[paste0(prefix, "_last")]] <- vapply(idx, function(i) {
    t <- events$t[i]
    t <- t[!is.na(t)]
    if (!length(t)) NA_character_ else iso_utc(max(t))
  }, character(1), USE.NAMES = FALSE)
  out
}

PLAN_HITS <- list(list(name = "hits", section = "Content hits",
                       endpoint = "/v1/instrumentation/content/hits",
                       time_fields = c("timestamp", "time", "started")))

PLAN_LEGACY <- list(
  list(name = "sessions", section = "Interactive sessions",
       endpoint = "/v1/instrumentation/shiny/usage",
       time_fields = c("started")),
  list(name = "visits", section = "Content visits",
       endpoint = "/v1/instrumentation/content/visits",
       time_fields = c("time", "timestamp"))
)

# Candidate plans in preference order. The reported version decides which to
# try first, but it is only ever a hint: a server can report a version whose
# endpoint it does not actually serve, and an unreadable usage tab is a much
# worse outcome than one extra 404. So the other plan is always the fallback.
usage_plans <- function(caps) {
  if (isTRUE(caps$content_hits)) list(PLAN_HITS, PLAN_LEGACY)
  else list(PLAN_LEGACY, PLAN_HITS)
}

usage_collect <- function(client, cfg, guids, log, window, caps, deadline = NULL) {
  blank <- list(ok = FALSE, truncated = FALSE, streams = character(0),
                daily = empty_usage_daily(), totals = empty_usage_totals(guids))
  if (!isTRUE(cfg$fetch_usage)) {
    log_fetch(log, "Usage", "SKIPPED", NA_integer_, "CONNECT_FETCH_USAGE is false.")
    return(blank)
  }

  plans <- usage_plans(caps)
  pulled <- NULL
  ok <- FALSE
  truncated <- FALSE
  for (i in seq_along(plans)) {
    plan <- plans[[i]]
    endpoints <- paste(vapply(plan, function(p) p$endpoint, character(1)), collapse = ", ")
    log_fetch(log, "Usage endpoints", if (i == 1L) "OK" else "FALLBACK", length(plan),
              sprintf("Server reports %s, %s: %s.", caps$version %||% "an unknown version",
                      if (i == 1L) "so reading" else "first choice failed, falling back to",
                      endpoints))
    attempt <- lapply(plan, function(p) {
      usage_stream(client, cfg, log, p$section, p$endpoint, p$time_fields, window, deadline)
    })
    names(attempt) <- vapply(plan, function(p) p$name, character(1))
    pulled <- attempt
    ok <- all(vapply(attempt, function(p) isTRUE(p$ok), logical(1)))
    truncated <- any(vapply(attempt, function(p) isTRUE(p$truncated), logical(1)))
    if (ok) break
  }

  daily <- NULL
  totals <- empty_df(content_guid = guids)
  for (s in USAGE_STREAMS) {
    events <- if (!is.null(pulled[[s]])) pulled[[s]]$events else NULL
    day <- usage_count_days(events, s)
    daily <- if (is.null(daily)) day else merge(daily, day, by = c("content_guid", "date"),
                                                all = TRUE)
    totals <- merge(totals, usage_count_totals(events, guids, s), by = "content_guid",
                    all.x = TRUE)
  }
  if (nrow(daily)) {
    for (s in USAGE_STREAMS) daily[[s]][is.na(daily[[s]])] <- 0L
    daily <- daily[order(daily$content_guid, daily$date), , drop = FALSE]
    rownames(daily) <- NULL
  } else {
    daily <- empty_usage_daily()
  }
  totals <- totals[match(guids, totals$content_guid), , drop = FALSE]

  # Streams can share a user, so the user figure is a union and never a sum.
  all_events <- dplyr::bind_rows(lapply(pulled, function(p) p$events))
  if (!is.null(all_events) && nrow(all_events)) {
    all_events <- all_events[has_text(all_events$user_guid), , drop = FALSE]
    per <- split(all_events$user_guid, factor(all_events$content_guid, levels = guids))
    totals$identified_users <- vapply(per, function(u) length(unique(u)), integer(1),
                                      USE.NAMES = FALSE)
  } else {
    totals$identified_users <- 0L
  }
  if (!ok) {
    # Do not let a failed query masquerade as a quiet application.
    for (nm in setdiff(names(totals), "content_guid")) totals[[nm]] <- NA
  }

  list(ok = ok, truncated = truncated, streams = names(pulled),
       daily = daily, totals = totals)
}

# Which streams actually carried anything, so charts and copy can describe
# what this server reports rather than what the code can imagine.
usage_streams_present <- function(daily) {
  if (is.null(daily) || !nrow(daily)) return(character(0))
  present <- vapply(USAGE_STREAMS, function(s) {
    s %in% names(daily) && sum(as_num0(daily[[s]])) > 0
  }, logical(1))
  USAGE_STREAMS[present]
}

USAGE_STREAM_LABELS <- c(sessions = "Interactive sessions", visits = "Content visits",
                         hits = "Content hits")

# --- series -----------------------------------------------------------------

# Day buckets read well over a month; past that they turn into noise, so the
# series switches to ISO weeks.
usage_bucket_size <- function(days) if (days <= 35L) "day" else "week"

usage_bucket_start <- function(dates, bucket) {
  if (identical(bucket, "week")) lubridate::floor_date(dates, unit = "week", week_start = 1)
  else as.Date(dates)
}

# Totals per bucket across a set of applications, with empty buckets kept so
# that a quiet week reads as a dip rather than disappearing from the axis.
usage_series <- function(daily, guids, from, to, bucket = "week") {
  from <- as.Date(from)
  to <- as.Date(to)
  step <- if (identical(bucket, "week")) "1 week" else "1 day"
  axis <- seq(usage_bucket_start(from, bucket), usage_bucket_start(to, bucket), by = step)
  out <- empty_df(bucket_start = axis)
  for (s in USAGE_STREAMS) out[[s]] <- rep(0L, length(axis))
  if (is.null(daily) || !nrow(daily)) return(out)
  d <- daily[daily$content_guid %in% guids, , drop = FALSE]
  if (!nrow(d)) return(out)
  d$bucket_start <- usage_bucket_start(d$date, bucket)
  present <- intersect(USAGE_STREAMS, names(d))
  agg <- stats::aggregate(d[, present, drop = FALSE],
                          by = list(bucket_start = d$bucket_start), FUN = sum)
  hit <- match(out$bucket_start, agg$bucket_start)
  for (s in present) out[[s]] <- ifelse(is.na(hit), 0L, agg[[s]][hit])
  out
}

usage_total_column <- function(d) sum_columns(d, USAGE_STREAMS)

# One short weekly vector per application, for the sparkline in a table row.
usage_sparklines <- function(daily, guids, to, weeks = 12L) {
  axis <- seq(usage_bucket_start(as.Date(to) - (weeks - 1L) * 7L, "week"),
              usage_bucket_start(as.Date(to), "week"), by = "1 week")
  blank <- rep(0L, length(axis))
  out <- stats::setNames(replicate(length(guids), blank, simplify = FALSE), guids)
  if (is.null(daily) || !nrow(daily)) return(out)
  d <- daily[daily$content_guid %in% guids & daily$date >= min(axis), , drop = FALSE]
  if (!nrow(d)) return(out)
  d$bucket_start <- usage_bucket_start(d$date, "week")
  d$events <- usage_total_column(d)
  agg <- stats::aggregate(list(events = d$events),
                          by = list(content_guid = d$content_guid,
                                    bucket_start = d$bucket_start), FUN = sum)
  for (g in unique(agg$content_guid)) {
    rows <- agg[agg$content_guid == g, , drop = FALSE]
    v <- blank
    hit <- match(rows$bucket_start, axis)
    v[hit[!is.na(hit)]] <- rows$events[!is.na(hit)]
    out[[g]] <- v
  }
  out
}

# --- classification ---------------------------------------------------------

# Advisory only. "No recorded use" is a prompt to ask the owner, never an
# instruction to switch anything off.
usage_activity <- function(totals, published, usage_ok, now) {
  n <- nrow(totals)
  if (!n) return(character(0))
  if (!isTRUE(usage_ok)) return(rep("Usage unavailable", n))
  events <- as_num0(totals$total_events)
  last_cols <- intersect(paste0(USAGE_STREAMS, "_last"), names(totals))
  last <- do.call(pmax, c(lapply(last_cols, function(k) parse_time(totals[[k]])),
                          list(na.rm = TRUE)))
  days <- as.numeric(difftime(now, last, units = "days"))
  ifelse(!published, "Never published",
    ifelse(is.na(events) | events == 0, "No recorded use",
      ifelse(!is.na(days) & days <= 30, "Active",
        ifelse(!is.na(days) & days <= 90, "Occasional", "Dormant"))))
}

ACTIVITY_LEVELS <- c("Active", "Occasional", "Dormant", "No recorded use",
                     "Never published", "Usage unavailable")

as_num0 <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  v[is.na(v)] <- 0
  v
}
