# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Overview
#
# The shape of the whole estate in one page: how far the review has got, where
# the undecided backlog sits, and how the scope has moved over time. The
# per-phase working lists are on the Phases tab, which is where somebody picks
# an application up; this tab is where they decide which one to pick up next.
#
# The denominator is the scope baseline, not the catalog. An application that
# has been deleted from the platform still occupies a row, because it has not
# stopped being something the review is accountable for.
# ---------------------------------------------------------------------------

mod_overview_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_overview_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      d <- state$apps()
      if (!nrow(d)) return(empty_scope_banner())

      mode <- state$mode()
      cfg <- state$cfg
      inv <- state$inventory()
      total <- nrow(d)
      counts <- count_levels(d$migration_status, STATUS_LEVELS)
      parts <- status_parts_table(d$migration_status, mode)

      n_settled <- sum(as_lgl(d$settled))
      n_undecided <- unname(counts[["Not decided"]])
      n_decided <- total - n_undecided
      n_retire <- unname(counts[["Retire"]])
      n_deleted <- unname(counts[["Deleted"]])
      n_migrate <- unname(counts[["Migrated"]]) + unname(counts[["In progress"]]) +
        unname(counts[["To migrate"]])
      replied <- sum(blank_na(d$baseline_response) == "Replied")
      contacted <- sum(has_text(d$baseline_communication_date))
      verify <- guids_to_verify(d)
      has_baseline <- isTRUE((inv$meta$baseline_n %||% 0L) > 0L)

      htmltools::tagList(
        state$notice_ui(),
        cad_completeness_banner(inv, cfg),
        scope_banner(inv, cfg, d),

        cad_grid(
          min = "340px",
          cad_section(
            "Migration progress",
            sprintf("Share of the %s in scope that have reached a settled outcome: migrated, deliberately retired, or already gone from the platform.",
                    pluralise(total, "application")),
            cad_hero(
              fmt_pct(n_settled / total),
              sprintf("%s settled", pluralise(n_settled, "application")),
              sprintf("%s migrated, %s to retire and %s no longer on the platform. %s still have no decision recorded.",
                      fmt_int(unname(counts[["Migrated"]])), fmt_int(n_retire),
                      fmt_int(n_deleted), fmt_int(n_undecided))
            ),
            cad_meter("Decision coverage", n_decided, total, mode = mode,
                      fill = status_colour(if (n_decided == total) "Migrated" else "To migrate", mode),
                      caption = "A decision is anything other than 'Not decided'. This is the figure the tracker leads on.")
          ),
          cad_section(
            "Scope at a glance",
            if (has_baseline) {
              sprintf("Counted across the agreed scope of %s, not just what the catalog returns today.",
                      pluralise(inv$meta$baseline_n, "application"))
            } else {
              "Counted across whatever the catalog returned. No scope baseline is configured."
            },
            cad_tiles(
              cad_stat_tile("Applications in scope", fmt_int(total),
                            if (has_baseline) {
                              sprintf("%s on the platform, %s gone",
                                      fmt_int(inv$meta$on_platform %||% total),
                                      fmt_int(inv$meta$missing_from_platform %||% 0L))
                            } else sprintf("of %s on the server", fmt_int(nrow(state$apps())))),
              cad_stat_tile("Retirement decisions", fmt_int(n_retire),
                            "agreed not to move",
                            swatch = status_colour("Retire", mode),
                            icon = status_icon("Retire"),
                            tip = "A retirement decision is not a completed retirement. Owner approval, dependencies, archiving and the source GUID all still need verifying."),
              cad_stat_tile("Migration decisions", fmt_int(n_migrate),
                            "migrated, in progress or queued",
                            swatch = status_colour("To migrate", mode),
                            icon = status_icon("To migrate")),
              cad_stat_tile("Pending decisions", fmt_int(n_undecided),
                            "no decision on record",
                            swatch = status_colour("Not decided", mode),
                            icon = status_icon("Not decided")),
              cad_stat_tile("Replies recorded", fmt_int(replied),
                            sprintf("of %s contacted", fmt_int(contacted)),
                            tip = "Taken from the scope baseline's outreach columns. Unrecorded communication is not inferred."),
              cad_stat_tile("GUIDs to verify", fmt_int(verify),
                            "identity not confirmed",
                            tip = "Baseline rows whose GUID was matched provisionally rather than taken directly from the platform. Confirm before acting on them.")
            )
          )
        ),

        cad_section(
          "Migration status across the scope",
          "One bar, split by status. Hover or focus a block for its name, count and share.",
          cad_segmented_bar(parts, total = total),
          cad_status_counts(parts, total = total)
        ),

        progress_history_card(state),

        cad_grid(
          cad_section(
            "Status by owner",
            "Owners with the largest estate first. Each row is that owner's applications split by status; row width is their share of the largest row.",
            cad_stacked_rows(d, "owner_label", "migration_status", mode = mode,
                             subtitle_col = "owner_email"),
            cad_legend(parts)
          ),
          cad_section(
            "Where the undecided backlog sits",
            "Applications with no decision recorded yet, by owner. These are the conversations the review still has to have.",
            backlog_by_owner(d, mode)
          )
        ),

        cad_grid(
          outreach_card(d, mode, has_baseline),
          cad_section(
            "Applications by content type",
            "Interactive content usually carries the most migration effort; an unpublished draft often needs none at all.",
            ranked_count(d$app_class, mode)
          )
        ),

        cad_note(sprintf(
          "Status is resolved in this order: absence from the platform, then the decision register, then a platform tag in the '%s' category, then presence on the target platform, then 'Not decided'. The Applications tab names the deciding source for every row.",
          cfg$tag_category)),
        cad_note("A retirement decision is not a completed retirement, and unrecorded communication is not inferred. Verify owner approval, dependencies, archiving and the source GUID before anything is removed.")
      )
    })
  })
}

# --- pieces -----------------------------------------------------------------

# Nothing in scope at all is a configuration problem, not a filter: the tables
# do their own filtering now, so an empty page here means the platform and the
# baseline between them returned no applications.
empty_scope_banner <- function() {
  cad_banner("No applications in scope",
             htmltools::p("Neither the content catalog nor the scope baseline returned anything to report on. The Diagnostics tab's fetch log records what each call returned."),
             tone = "warn")
}

# The scope reconciliation is the thing most likely to surprise somebody, so
# it is stated rather than left to be inferred from a count.
scope_banner <- function(inv, cfg, d) {
  m <- inv$meta
  if (!isTRUE((m$baseline_n %||% 0L) > 0L)) {
    return(cad_banner(
      "No scope baseline configured",
      htmltools::p(sprintf(paste("The dashboard is reporting on the %s the catalog returned.",
                                 "Point CONNECT_BASELINE_PATH at a scope baseline to track an",
                                 "agreed list instead, including applications the platform no",
                                 "longer has."), pluralise(m$n_apps, "application"))),
      htmltools::p(class = "cad-meta",
                   "tools/import_tracker.R converts a tracker workbook into that file."),
      tone = "info"))
  }
  gone <- m$missing_from_platform %||% 0L
  extra <- m$outside_baseline %||% 0L
  if (gone == 0L && extra == 0L) return(NULL)
  bits <- list()
  if (gone > 0L) {
    bits <- c(bits, list(htmltools::tags$li(htmltools::HTML(sprintf(
      "<strong>%s</strong> in the baseline %s not found in the catalog when it was read, so %s reported as <strong>Deleted</strong> rather than dropped from the totals. %s listed by GUID under 'Scope exceptions' on the Phases tab.",
      pluralise(gone, "application"), if (gone == 1L) "was" else "were",
      if (gone == 1L) "it is" else "they are",
      if (gone == 1L) "It is" else "They are")))))
  }
  if (extra > 0L) {
    bits <- c(bits, list(htmltools::tags$li(htmltools::HTML(sprintf(
      "<strong>%s</strong> on the platform %s in the baseline, so %s shown as 'Not in the baseline' and nobody has been asked about %s. %s listed by GUID under 'Scope exceptions' on the Phases tab.",
      pluralise(extra, "application"), if (extra == 1L) "is not" else "are not",
      if (extra == 1L) "it is" else "they are",
      if (extra == 1L) "it" else "them",
      if (extra == 1L) "It is" else "They are")))))
  }
  cad_banner("Scope and catalog differ", htmltools::tags$ul(bits), tone = "info")
}

ranked_count <- function(values, mode) {
  agg <- as.data.frame(table(values), stringsAsFactors = FALSE)
  if (!nrow(agg)) return(cad_empty("Nothing to rank yet."))
  names(agg) <- c("label", "value")
  cad_ranked_bars(agg, mode = mode)
}

backlog_by_owner <- function(d, mode) {
  u <- d[d$migration_status == "Not decided", , drop = FALSE]
  if (!nrow(u)) return(cad_empty("Every application in scope has a decision recorded."))
  agg <- as.data.frame(table(u$owner_label), stringsAsFactors = FALSE)
  names(agg) <- c("label", "value")
  email <- tapply(u$owner_email, u$owner_label, function(x) {
    x <- unique(x[has_text(x)])
    if (length(x)) x[1] else NA_character_
  })
  agg$sub <- unname(email[agg$label])
  cad_ranked_bars(agg, fill = status_colour("Not decided", mode), sub_col = "sub",
                  mode = mode)
}

outreach_card <- function(d, mode, has_baseline) {
  if (!has_baseline) {
    return(cad_section(
      "Recorded activity",
      "Measured over the usage window. A zero is the absence of recorded events, not proof that an application is unused.",
      ranked_count(d$activity, mode)))
  }
  s <- response_summary(d)
  cad_section(
    "Owner outreach",
    "Where each application's owner conversation got to, as recorded in the scope baseline. Unrecorded communication is not inferred.",
    if (!nrow(s)) cad_empty("The baseline carries no outreach columns.") else {
      agg <- empty_df(label = s$Response, value = s$Count)
      cad_ranked_bars(agg, mode = mode, max_rows = 8L)
    },
    cad_note("'Not verified' means the baseline has no evidence either way, not that nobody was contacted.")
  )
}

# Snapshots are what make this possible: each one leaves a row behind, so the
# estate's own history can be drawn rather than inferred.
progress_history_card <- function(state) {
  cfg <- state$cfg
  history <- state$history()
  mode <- state$mode()

  if (!snapshot_available(cfg)) {
    return(cad_section(
      "Migration progress over time",
      "Not available yet.",
      cad_empty(paste(
        "Set CONNECT_SNAPSHOT_PIN to store a snapshot of the estate in a pin. Every snapshot",
        "leaves one row behind, and this chart draws that history."))))
  }
  if (nrow(history) < 2L) {
    return(cad_section(
      "Migration progress over time",
      sprintf("%s recorded so far.", pluralise(nrow(history), "snapshot")),
      cad_empty("Two or more snapshots are needed before a trend can be drawn. Refresh from the platform again later and the line will start here.")))
  }

  pts <- utils::tail(history, 60L)
  when <- parse_time(pts$recorded_utc)
  labels <- lapply(seq_along(when), function(i) list(
    short = format(when[i], "%d %b"),
    long = format(when[i], "%d %B %Y, %H:%M UTC")))
  denom <- pmax(as_num0(pts$applications), 1)

  cad_section(
    "Migration progress over time",
    sprintf("Share of the scope settled at each of the last %s. The scope itself changes size, so this is a share rather than a count.",
            pluralise(nrow(pts), "snapshot")),
    cad_line_chart(
      series = list(
        list(name = "Settled", values = 100 * as_num0(pts$settled) / denom,
             colour = status_colour("Migrated", mode)),
        list(name = "Awaiting a decision", values = 100 * as_num0(pts$Not.decided) / denom,
             colour = status_colour("Not decided", mode))
      ),
      x_labels = labels, mode = mode,
      y_fmt = function(v) paste0(round(v), "%"),
      value_fmt = function(v) paste0(formatC(v, format = "f", digits = 1), "%"),
      y_title = "Percentage of all applications in scope. Each snapshot records the whole scope, so this is the only figure on the dashboard that is not recomputed from the applications read this session."))
}
