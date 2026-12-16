# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - configuration
#
# Every setting is read from environment variables. The administrator API key
# is never stored in the repository, never written to disk by this app and
# never rendered in the UI.
# ---------------------------------------------------------------------------

env_chr <- function(name, default = NA_character_) {
  v <- trimws(Sys.getenv(name, unset = ""))
  if (!nzchar(v)) default else v
}

env_int <- function(name, default) {
  v <- suppressWarnings(as.integer(env_chr(name, NA_character_)))
  if (is.na(v)) default else v
}

env_lgl <- function(name, default) {
  v <- tolower(env_chr(name, NA_character_))
  if (is.na(v)) default else v %in% c("1", "true", "yes", "y", "on")
}

# Trailing slashes and an accidental "/__api__" suffix are common in copied URLs.
normalize_server <- function(url) {
  if (!has_text(url)) return(NA_character_)
  sub("/+$", "", sub("/__api__/?$", "", trimws(url)))
}

app_config <- function() {
  cfg <- list(
    # --- naming -----------------------------------------------------------
    # CONNECT_APP_TITLE matches the rest of the variables; APP_TITLE is
    # accepted too, because it is the name people reach for first.
    app_title           = env_chr("CONNECT_APP_TITLE",
                                  env_chr("APP_TITLE", "Connect Analytics Dashboard")),
    # --- source platform (required) ---------------------------------------
    server              = normalize_server(env_chr("CONNECT_SERVER")),
    api_key             = env_chr("CONNECT_API_KEY"),
    # --- target platform (optional) ---------------------------------------
    target_server       = normalize_server(env_chr("CONNECT_TARGET_SERVER")),
    target_api_key      = env_chr("CONNECT_TARGET_API_KEY"),
    # --- status sources ---------------------------------------------------
    tag_category        = env_chr("CONNECT_MIGRATION_TAG_CATEGORY", "Migration"),
    register_path       = env_chr("CONNECT_REGISTER_PATH", file.path("data", "migration_register.csv")),
    register_pin        = env_chr("CONNECT_REGISTER_PIN"),
    # The agreed scope: the applications the review is accountable for,
    # whether or not the platform still has them.
    baseline_path       = env_chr("CONNECT_BASELINE_PATH", file.path("data", "scope_baseline.csv")),
    baseline_pin        = env_chr("CONNECT_BASELINE_PIN"),
    # --- snapshots (pins) --------------------------------------------------
    snapshot_pin        = env_chr("CONNECT_SNAPSHOT_PIN"),
    pin_board_path      = env_chr("CONNECT_PIN_BOARD_PATH"),
    snapshot_max_age    = env_int("CONNECT_SNAPSHOT_MAX_AGE_MINUTES", 60L),
    snapshot_write      = env_lgl("CONNECT_SNAPSHOT_WRITE", TRUE),
    history_points      = env_int("CONNECT_SNAPSHOT_HISTORY", 120L),
    # --- reading the platform ---------------------------------------------
    lookback_days       = env_int("CONNECT_USAGE_LOOKBACK_DAYS", 90L),
    timeout_seconds     = env_int("CONNECT_TIMEOUT_SECONDS", 60L),
    page_size           = env_int("CONNECT_PAGE_SIZE", 500L),
    # 60 pages of 500 was a quiet truncation on any busy estate: a page cap
    # should be a safety net, not the thing that decides what you see.
    max_usage_pages     = env_int("CONNECT_MAX_USAGE_PAGES", 4000L),
    fetch_deadline      = env_int("CONNECT_FETCH_DEADLINE_SECONDS", 900L),
    catalog_max_pages   = env_int("CONNECT_CATALOG_MAX_PAGES", 500L),
    fetch_usage         = env_lgl("CONNECT_FETCH_USAGE", TRUE),
    allow_register_edit = env_lgl("CONNECT_ALLOW_REGISTER_EDIT", TRUE),
    require_admin       = env_lgl("CONNECT_REQUIRE_ADMIN", TRUE)
  )

  cfg$has_target <- has_text(cfg$target_server) && has_text(cfg$target_api_key)
  cfg$pins_available <- requireNamespace("pins", quietly = TRUE)
  cfg$snapshots_on <- has_text(cfg$snapshot_pin) && cfg$pins_available
  cfg$register_in_pin <- has_text(cfg$register_pin) && cfg$pins_available
  # "none" turns the baseline off without having to move the file, which an
  # empty value cannot do: an empty environment variable just means "unset",
  # and unset falls back to the default path.
  if (tolower(cfg$baseline_path %||% "") %in% c("none", "off", "false")) {
    cfg$baseline_path <- NA_character_
  }
  cfg$baseline_in_pin <- has_text(cfg$baseline_pin) && cfg$pins_available
  cfg$problems <- config_problems(cfg)
  cfg
}

config_problems <- function(cfg) {
  p <- character(0)
  if (!has_text(cfg$api_key)) {
    p <- c(p, "CONNECT_API_KEY is not set. Export an administrator API key before starting the dashboard.")
  }
  if (!has_text(cfg$server)) {
    p <- c(p, "CONNECT_SERVER is not set. Set it to the base URL of the Connect server, for example https://connect.example.com")
  } else if (!grepl("^https?://[^/?#]+$", cfg$server)) {
    p <- c(p, sprintf("CONNECT_SERVER ('%s') is not a bare base URL. Expected the scheme and host only, with no path.", cfg$server))
  } else if (!grepl("^https://", cfg$server) &&
             !grepl("^https?://(localhost|127[.]0[.]0[.]1)", cfg$server)) {
    p <- c(p, "CONNECT_SERVER must use https:// so the API key is never sent in clear text.")
  }
  if (has_text(cfg$target_server) && !has_text(cfg$target_api_key)) {
    p <- c(p, "CONNECT_TARGET_SERVER is set but CONNECT_TARGET_API_KEY is missing, so target-side detection is off.")
  }
  if (cfg$lookback_days < 1L || cfg$lookback_days > 730L) {
    p <- c(p, "CONNECT_USAGE_LOOKBACK_DAYS must be between 1 and 730.")
  }
  if ((has_text(cfg$snapshot_pin) || has_text(cfg$register_pin)) && !cfg$pins_available) {
    p <- c(p, "A pin name is configured but the 'pins' package is not installed, so pin storage is off. Run install.packages('pins').")
  }
  p
}

# Blocking problems stop the data fetch; an absent target server does not.
config_is_usable <- function(cfg) {
  has_text(cfg$api_key) && has_text(cfg$server) && grepl("^https?://[^/?#]+$", cfg$server)
}

# Shown on the Diagnostics tab. The key is reduced to a fingerprint so that two
# people can confirm they are using the same credential without it being on
# screen.
key_fingerprint <- function(key) {
  if (!has_text(key)) return("not set")
  sprintf("set (%d characters, ends ...%s)", nchar(key),
          substr(key, max(1L, nchar(key) - 3L), nchar(key)))
}

config_display <- function(cfg) {
  rows <- list(
    c("CONNECT_APP_TITLE", sprintf("%s%s", cfg$app_title,
                                   if (identical(cfg$app_title, "Connect Analytics Dashboard"))
                                     " (the default)" else "")),
    c("CONNECT_SERVER", cfg$server %||% "not set"),
    c("CONNECT_API_KEY", key_fingerprint(cfg$api_key)),
    c("CONNECT_TARGET_SERVER", cfg$target_server %||% "not set"),
    c("CONNECT_TARGET_API_KEY", if (has_text(cfg$target_api_key)) "set (hidden)" else "not set"),
    c("CONNECT_MIGRATION_TAG_CATEGORY", cfg$tag_category),
    c("CONNECT_REGISTER_PATH", cfg$register_path),
    c("CONNECT_REGISTER_PIN", cfg$register_pin %||% "not set"),
    c("CONNECT_BASELINE_PATH", cfg$baseline_path %||% "not set"),
    c("CONNECT_BASELINE_PIN", cfg$baseline_pin %||% "not set"),
    c("CONNECT_SNAPSHOT_PIN", cfg$snapshot_pin %||% "not set"),
    c("CONNECT_PIN_BOARD_PATH", cfg$pin_board_path %||% "not set (pins go to the Connect server)"),
    c("CONNECT_SNAPSHOT_MAX_AGE_MINUTES", as.character(cfg$snapshot_max_age)),
    c("CONNECT_SNAPSHOT_WRITE", as.character(cfg$snapshot_write)),
    c("CONNECT_SNAPSHOT_HISTORY", as.character(cfg$history_points)),
    c("CONNECT_USAGE_LOOKBACK_DAYS", as.character(cfg$lookback_days)),
    c("CONNECT_TIMEOUT_SECONDS", as.character(cfg$timeout_seconds)),
    c("CONNECT_PAGE_SIZE", as.character(cfg$page_size)),
    c("CONNECT_MAX_USAGE_PAGES", as.character(cfg$max_usage_pages)),
    c("CONNECT_CATALOG_MAX_PAGES", as.character(cfg$catalog_max_pages)),
    c("CONNECT_FETCH_DEADLINE_SECONDS", as.character(cfg$fetch_deadline)),
    c("CONNECT_FETCH_USAGE", as.character(cfg$fetch_usage)),
    c("CONNECT_ALLOW_REGISTER_EDIT", as.character(cfg$allow_register_edit)),
    c("CONNECT_REQUIRE_ADMIN", as.character(cfg$require_admin))
  )
  data.frame(
    Setting = vapply(rows, `[`, character(1), 1L),
    Value = vapply(rows, `[`, character(1), 2L),
    stringsAsFactors = FALSE
  )
}
