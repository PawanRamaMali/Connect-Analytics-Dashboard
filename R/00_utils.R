# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - small shared helpers
# ---------------------------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || all(is.na(x))) y else x

has_text <- function(x) {
  x <- as.character(x)
  !is.na(x) & nzchar(trimws(x))
}

blank_na <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}

iso_utc <- function(t) format(as.POSIXct(t), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

parse_time <- function(x) suppressWarnings(lubridate::ymd_hms(x, quiet = TRUE, tz = "UTC"))

# --- number and date formatting --------------------------------------------

fmt_int <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "--", formatC(x, format = "d", big.mark = ","))
}

fmt_pct <- function(x, digits = 0) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "--", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_compact <- function(x) {
  vapply(suppressWarnings(as.numeric(x)), function(v) {
    if (is.na(v)) return("--")
    if (abs(v) >= 1e6) return(paste0(formatC(v / 1e6, format = "f", digits = 1), "M"))
    if (abs(v) >= 1e4) return(paste0(formatC(v / 1e3, format = "f", digits = 1), "K"))
    formatC(v, format = "d", big.mark = ",")
  }, character(1), USE.NAMES = FALSE)
}

pluralise <- function(n, one, many = paste0(one, "s")) {
  paste(fmt_int(n), if (isTRUE(n == 1L)) one else many)
}

# "0d ago" reads oddly for something opened this morning.
fmt_days_ago <- function(days) {
  vapply(suppressWarnings(as.numeric(days)), function(x) {
    if (is.na(x)) return("--")
    if (x <= 0) return("today")
    if (x == 1) return("yesterday")
    if (x < 365) return(paste0(formatC(x, format = "d"), "d ago"))
    paste0(formatC(x / 365, format = "f", digits = 1), "y ago")
  }, character(1), USE.NAMES = FALSE)
}

fmt_ago <- function(from, to = Sys.time()) {
  secs <- as.numeric(difftime(to, from, units = "secs"))
  if (is.na(secs)) return("unknown")
  if (secs < 90) return("just now")
  mins <- secs / 60
  if (mins < 90) return(sprintf("%d min ago", round(mins)))
  hours <- mins / 60
  if (hours < 36) return(sprintf("%d h ago", round(hours)))
  sprintf("%d d ago", round(hours / 24))
}

# --- data frame helpers -----------------------------------------------------

empty_df <- function(...) {
  cols <- list(...)
  as.data.frame(cols, stringsAsFactors = FALSE)
}

# Safe column read: a correctly sized vector even when the field is absent.
col_or <- function(d, nm, default = NA_character_) {
  n <- if (is.data.frame(d)) nrow(d) else 0L
  if (is.data.frame(d) && nm %in% names(d)) as.character(d[[nm]]) else rep(default, n)
}

# A JSON boolean normally arrives as TRUE/FALSE, but "true" and 1 both turn up
# in the wild, and as.logical("1") is NA - which would read a locked
# application as unlocked. Absent or unreadable is FALSE, never NA: this
# decides a status, so it may not be three-valued.
api_flag <- function(x) {
  if (is.logical(x)) return(!is.na(x) & x)
  tolower(trimws(as.character(x))) %in% c("true", "t", "yes", "y", "1")
}

as_lgl <- function(x) {
  x <- as.logical(x)
  x[is.na(x)] <- FALSE
  x
}

# Counts for a fixed set of levels, in level order, with zeros kept.
count_levels <- function(x, levels) {
  tb <- table(factor(as.character(x), levels = levels))
  stats::setNames(as.integer(tb), levels)
}

# Row-wise sum of named columns, treating missing columns and NA as zero.
# Written out rather than using rowSums() because a single-row frame would
# collapse to a vector and rowSums() would then fail.
sum_columns <- function(d, cols) {
  n <- nrow(d)
  total <- rep(0, n)
  for (k in cols) if (k %in% names(d)) total <- total + as_num0(d[[k]])
  total
}

# Walk a nested list without assuming the shape. An API that returns a plain
# string where an object was expected - a tag as "Migrated" rather than
# {id, name}, an owner as a username rather than a record - would otherwise
# stop the whole read with "$ operator is invalid for atomic vectors".
pluck <- function(x, ...) {
  for (key in c(...)) {
    if (!is.list(x) || is.null(names(x))) return(NULL)
    x <- x[[key]]
    if (is.null(x)) return(NULL)
  }
  x
}

# Does this look like a content item rather than an error body, an envelope
# or some other thing a server handed back?
is_content_item <- function(x) {
  is.list(x) && !is.null(names(x)) && has_text(as.character(pluck(x, "guid") %||% ""))
}
