# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - the migration status vocabulary
#
# The platform API can describe what an application *is*; it cannot know what
# the team has decided to do with it. Everything in this file is about that
# second question: the statuses, how other people's spellings map onto them,
# and how each one looks.
#
# Retirement happens in three steps, and they are three different statuses:
# Retire is the decision, Retired is the lock on the platform that carries it
# out, and Deleted is the content being gone. Only the first is something
# somebody types; the other two are read from the platform.
# ---------------------------------------------------------------------------

# Pipeline order. The segmented bar's block order, the legend and the table's
# sort all follow this vector, so none of them can disagree.
STATUS_LEVELS <- c("Migrated", "In progress", "To migrate", "On hold", "Retire", "Retired",
                   "Deleted", "Not decided")

# A settled outcome: the work is finished, either by moving it or by agreeing
# not to. This is what the headline progress figure measures.
STATUS_SETTLED <- c("Migrated", "Retire", "Retired", "Deleted")

# Status colour never carries meaning on its own: every status travels with
# this icon and its label. Light and dark steps come from a palette validated
# for colour-vision separation against both surfaces.
STATUS_META <- list(
  "Migrated" = list(
    icon = "✓", light = "#0ca30c", dark = "#0ca30c", ink = "#ffffff",
    hint = "Running on the target platform; the source copy can be retired after sign-off."),
  "In progress" = list(
    icon = "◑", light = "#fab219", dark = "#fab219", ink = "#0b0b0b",
    hint = "Migration has started: build, test or validation is under way."),
  "To migrate" = list(
    icon = "→", light = "#2a78d6", dark = "#3987e5", ink = "#ffffff",
    hint = "Agreed to move, not yet started."),
  "On hold" = list(
    icon = "■", light = "#ec835a", dark = "#ec835a", ink = "#0b0b0b",
    hint = "Blocked or deferred: a dependency, an owner or an approval is outstanding."),
  "Retire" = list(
    icon = "✕", light = "#d03b3b", dark = "#d03b3b", ink = "#ffffff",
    hint = "Agreed not to move: decommission, archive or replace instead."),
  "Retired" = list(
    icon = "⊗", light = "#b02a8f", dark = "#b53f99", ink = "#ffffff",
    hint = "Locked on the platform: it can no longer be opened or run, so the retirement has been carried out. The content itself is still there until somebody deletes it."),
  "Deleted" = list(
    icon = "⌀", light = "#6250d6", dark = "#9085e9", ink = "#ffffff",
    hint = "Tracked in the scope baseline, but the GUID was not found when the catalog was read. It has been removed from the platform, by its owner or by an administrator."),
  "Not decided" = list(
    icon = "?", light = "#898781", dark = "#898781", ink = "#ffffff",
    hint = "No decision recorded yet. This is the backlog the review has to clear.")
)

status_meta <- function(status, field, fallback) {
  vapply(as.character(status), function(s) {
    m <- STATUS_META[[s]]
    if (is.null(m) || is.null(m[[field]])) fallback else as.character(m[[field]])
  }, character(1), USE.NAMES = FALSE)
}

status_colour <- function(status, mode = "light") {
  status_meta(status, if (identical(mode, "dark")) "dark" else "light", "#898781")
}

status_icon <- function(status) status_meta(status, "icon", "?")
status_ink  <- function(status) status_meta(status, "ink", "#ffffff")
status_hint <- function(status) status_meta(status, "hint", "")

status_factor <- function(x) factor(as.character(x), levels = STATUS_LEVELS)

status_is_settled <- function(x) as.character(x) %in% STATUS_SETTLED

# --- normalisation ----------------------------------------------------------

# Teams spell these differently in tags and spreadsheets. Map the common
# variants onto the canonical vocabulary rather than silently dropping them.
STATUS_SYNONYMS <- list(
  "Migrated"    = c("migrated", "migration complete", "complete", "completed", "done",
                    "live on target", "cutover complete", "moved", "finished"),
  "In progress" = c("in progress", "in-progress", "inprogress", "migrating", "in flight",
                    "in-flight", "wip", "work in progress", "started", "in uat", "uat",
                    "testing", "validation", "building"),
  "To migrate"  = c("to migrate", "to-migrate", "tomigrate", "planned", "queued", "scheduled",
                    "pending migration", "approved", "ready", "backlog", "yes"),
  "On hold"     = c("on hold", "on-hold", "onhold", "hold", "blocked", "paused", "deferred",
                    "waiting", "at risk", "escalated"),
  "Retire"      = c("retire", "to retire", "decommission", "archive", "sunset",
                    "do not migrate", "will not migrate", "no migration",
                    "out of scope", "no",
                    "retire employee exited", "retire owner exited"),
  # Past tense: the retirement has happened. "locked" is what the platform
  # itself reports, and is the usual way one of these arrives.
  "Retired"     = c("retired", "locked", "content locked", "locked on the platform",
                    "decommissioned", "archived", "sunsetted", "retired and locked",
                    "disabled", "switched off", "taken offline"),
  "Deleted"     = c("deleted", "delete", "removed", "gone", "not found", "missing",
                    "no longer present", "retired by user", "deleted by user",
                    "removed from the platform"),
  "Not decided" = c("not decided", "not-decided", "undecided", "tbd", "to be decided",
                    "pending", "pending decision", "unknown", "review", "under review",
                    "not assessed", "pending owner decision", "awaiting owner decision",
                    "no decision", "")
)

# Collapse separators so "to_migrate", "to-migrate" and "To Migrate" agree.
status_key <- function(x) {
  raw <- tolower(trimws(as.character(x)))
  raw[is.na(raw)] <- ""
  trimws(gsub("  +", " ", gsub("[^a-z0-9]+", " ", raw)))
}

normalize_status <- function(x) {
  key <- status_key(x)
  out <- rep(NA_character_, length(key))
  for (canon in names(STATUS_SYNONYMS)) {
    out[is.na(out) & key %in% STATUS_SYNONYMS[[canon]]] <- canon
  }
  # An unrecognised value is information, not noise: it is reported as
  # undecided and listed in the fetch log, never thrown away quietly.
  out[is.na(out)] <- "Not decided"
  out
}

status_is_recognised <- function(x) {
  key <- status_key(x)
  known <- unlist(STATUS_SYNONYMS, use.names = FALSE)
  key %in% known
}
