# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - recorded usage
#
# Two streams are read and kept separate, because they mean different things:
# an *interactive session* is somebody using a Shiny or Streamlit application,
# a *content visit* is somebody opening a report, a document or an API. Some
# content reports only one of the two.
#
# Raw events are aggregated to one row per application per day and then thrown
# away. That is small enough to snapshot, it is what every chart in the app
# actually needs, and it means no individual's event log is carried around.
#
# A zero here means "no recorded events were returned" and never "nobody uses
# this". When a query fails the caller is told, so the absence is reported as
# unknown rather than as zero.
# ---------------------------------------------------------------------------

USAGE_DAILY_COLUMNS <- c("content_guid", "date", "sessions", "visits")

empty_usage_daily <- function() {
  empty_df(content_guid = character(0), date = as.Date(character(0)),
           sessions = integer(0), visits = integer(0))
}

empty_usage_totals <- function(guids = character(0)) {
  n <- length(guids)
  empty_df(
    content_guid = guids,
    session_events = rep(0L, n), session_users = rep(0L, n),
    session_last = rep(NA_character_, n),
    visit_events = rep(0L, n), visit_users = rep(0L, n),
    visit_last = rep(NA_character_, n),
    identified_users = rep(0L, n)
  )
}

# --- collection -------------------------------------------------------------

# Pull one instrumentation stream and reduce it to (guid, user, time) rows.
usage_stream <- function(client, cfg, log, section, endpoint, time_fields, window) {
  query <- list(from = iso_utc(window$start), to = iso_utc(window$end),
                limit = cfg$page_size, asc_order = "true")
  res <- try_section(log, section, cfg$api_key, function() {
    api_paged_cursor(client, endpoint, query, cfg$max_usage_pages)
  })
  if (!res$ok) return(list(ok = FALSE, events = NULL, truncated = FALSE))

  d <- res$value
  truncated <- isTRUE(attr(d, "truncated"))
  if (truncated) {
    log_fetch(log, section, "TRUNCATED", nrow(d),
              sprintf("Stopped after %d pages. Raise CONNECT_MAX_USAGE_PAGES or shorten the window.",
                      cfg$max_usage_pages))
  }
  if (!nrow(d) || !"content_guid" %in% names(d)) {
    return(list(ok = TRUE, events = empty_df(content_guid = character(0),
                                             user_guid = character(0),
                                             t = as.POSIXct(character(0), tz = "UTC")),
                truncated = truncated))
  }
  field <- time_fields[time_fields %in% names(d)]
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
  if (is.null(events) || !nrow(events)) {
    out <- empty_df(content_guid = character(0), date = as.Date(character(0)))
    out[[value_name]] <- integer(0)
    return(out)
  }
  keep <- has_text(events$content_guid) & !is.na(events$t)
  e <- events[keep, , drop = FALSE]
  if (!nrow(e)) {
    out <- empty_df(content_guid = character(0), date = as.Date(character(0)))
    out[[value_name]] <- integer(0)
    return(out)
  }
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

usage_collect <- function(client, cfg, guids, log, window) {
  if (!isTRUE(cfg$fetch_usage)) {
    log_fetch(log, "Usage", "SKIPPED", NA_integer_, "CONNECT_FETCH_USAGE is false.")
    return(list(ok = FALSE, truncated = FALSE, daily = empty_usage_daily(),
                totals = empty_usage_totals(guids)))
  }

  s <- usage_stream(client, cfg, log, "Interactive sessions",
                    "/v1/instrumentation/shiny/usage", c("started"), window)
  v <- usage_stream(client, cfg, log, "Content visits",
                    "/v1/instrumentation/content/visits", c("time", "timestamp"), window)
  ok <- s$ok && v$ok

  daily <- merge(usage_count_days(s$events, "sessions"),
                 usage_count_days(v$events, "visits"),
                 by = c("content_guid", "date"), all = TRUE)
  if (nrow(daily)) {
    daily$sessions[is.na(daily$sessions)] <- 0L
    daily$visits[is.na(daily$visits)] <- 0L
    daily <- daily[order(daily$content_guid, daily$date), , drop = FALSE]
    rownames(daily) <- NULL
  } else {
    daily <- empty_usage_daily()
  }

  totals <- merge(usage_count_totals(s$events, guids, "session"),
                  usage_count_totals(v$events, guids, "visit"),
                  by = "content_guid", all = TRUE)
  # The two streams overlap, so the user figure is the union and never the sum.
  both <- dplyr::bind_rows(s$events, v$events)
  if (!is.null(both) && nrow(both)) {
    both <- both[has_text(both$user_guid), , drop = FALSE]
    per <- split(both$user_guid, factor(both$content_guid, levels = guids))
    union_counts <- vapply(per, function(u) length(unique(u)), integer(1), USE.NAMES = FALSE)
    totals$identified_users <- union_counts[match(totals$content_guid, guids)]
  } else {
    totals$identified_users <- 0L
  }
  if (!ok) {
    # Do not let a failed query masquerade as a quiet application.
    for (nm in setdiff(names(totals), "content_guid")) totals[[nm]] <- NA
  }

  list(ok = ok, truncated = s$truncated || v$truncated, daily = daily, totals = totals)
}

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
  out <- empty_df(bucket_start = axis, sessions = rep(0L, length(axis)),
                  visits = rep(0L, length(axis)))
  if (is.null(daily) || !nrow(daily)) return(out)
  d <- daily[daily$content_guid %in% guids, , drop = FALSE]
  if (!nrow(d)) return(out)
  d$bucket_start <- usage_bucket_start(d$date, bucket)
  agg <- stats::aggregate(cbind(sessions, visits) ~ bucket_start, data = d, FUN = sum)
  hit <- match(out$bucket_start, agg$bucket_start)
  out$sessions <- ifelse(is.na(hit), 0L, agg$sessions[hit])
  out$visits <- ifelse(is.na(hit), 0L, agg$visits[hit])
  out
}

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
  d$events <- d$sessions + d$visits
  agg <- stats::aggregate(events ~ content_guid + bucket_start, data = d, FUN = sum)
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
  events <- as_num0(totals$session_events) + as_num0(totals$visit_events)
  last <- pmax(parse_time(totals$session_last), parse_time(totals$visit_last), na.rm = TRUE)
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
