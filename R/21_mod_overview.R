# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Overview
#
# The question this tab answers is "how far have we got, and what is left?".
# Everything else is a supporting detail, so there is exactly one hero figure
# and the rest of the page explains it.
# ---------------------------------------------------------------------------

mod_overview_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_overview_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      d <- state$filtered()
      if (!nrow(d)) return(no_matches_banner())

      mode <- state$mode()
      cfg <- state$cfg
      inv <- state$inventory()
      total <- nrow(d)

      counts <- count_levels(d$migration_status, STATUS_LEVELS)
      n_settled <- sum(as_lgl(d$settled))
      n_undecided <- unname(counts[["Not decided"]])
      n_decided <- total - n_undecided
      n_flight <- unname(counts[["In progress"]]) + unname(counts[["To migrate"]])
      n_hold <- unname(counts[["On hold"]])
      n_active <- sum(d$activity == "Active", na.rm = TRUE)
      parts <- status_parts_table(d$migration_status, mode)

      htmltools::tagList(
        state$notice_ui(),
        cad_completeness_banner(inv, cfg),

        cad_grid(
          min = "340px",
          cad_section(
            "Migration progress",
            sprintf("The share of the %s in scope that have reached a settled outcome: migrated, or deliberately retired.",
                    pluralise(total, "application")),
            cad_hero(
              fmt_pct(n_settled / total),
              sprintf("%s settled", pluralise(n_settled, "application")),
              sprintf("%s migrated and %s retired. %s still have no decision recorded.",
                      fmt_int(unname(counts[["Migrated"]])), fmt_int(unname(counts[["Retire"]])),
                      fmt_int(n_undecided))
            ),
            cad_meter("Decision recorded", n_decided, total, mode = mode,
                      fill = status_colour(if (n_decided == total) "Migrated" else "To migrate", mode),
                      caption = "A decision is anything other than 'Not decided': already migrated, in progress, queued, held or retired.")
          ),
          cad_section(
            "The estate at a glance",
            "Every count responds to the filters in the sidebar.",
            cad_tiles(
              cad_stat_tile("Applications in scope", fmt_int(total),
                            sprintf("of %s on the server", fmt_int(nrow(state$all())))),
              cad_stat_tile("Awaiting a decision", fmt_int(n_undecided),
                            "no register entry, tag or target match",
                            swatch = status_colour("Not decided", mode),
                            icon = status_icon("Not decided")),
              cad_stat_tile("In flight", fmt_int(n_flight),
                            "in progress or queued to migrate",
                            swatch = status_colour("In progress", mode),
                            icon = status_icon("In progress")),
              cad_stat_tile("Blocked or on hold", fmt_int(n_hold),
                            "waiting on an owner, a dependency or an approval",
                            swatch = status_colour("On hold", mode),
                            icon = status_icon("On hold")),
              cad_stat_tile(
                "Used in the last 30 days", fmt_int(n_active),
                sprintf("of %s, over a %s-day window", fmt_int(total),
                        fmt_int(cfg$lookback_days)),
                spark = state$overview_spark(),
                tip = if (isTRUE(inv$meta$usage_ok)) {
                  "Counted from recorded interactive sessions and content visits. A zero means no recorded events, not proof that nobody uses it."
                } else {
                  "Usage could not be read from the platform; see the Diagnostics tab."
                })
            )
          )
        ),

        cad_section(
          "Migration status of the estate",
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
          cad_section(
            "Applications by content type",
            "Interactive content usually carries the most migration effort; an unpublished draft often needs none at all.",
            ranked_count(d$app_class, mode)
          ),
          cad_section(
            "Recorded activity",
            sprintf("Measured over the last %s days. A zero is the absence of recorded events, not proof that an application is unused.",
                    fmt_int(cfg$lookback_days)),
            ranked_count(d$activity, mode)
          )
        ),

        cad_note(sprintf(
          "Status is resolved in this order: the decision register, then a platform tag in the '%s' category, then presence on the target platform, then 'Not decided'. The Applications tab names the deciding source for every row.",
          cfg$tag_category))
      )
    })
  })
}

# --- pieces -----------------------------------------------------------------

no_matches_banner <- function() {
  cad_banner("No applications match the current filters",
             htmltools::p("Clear a filter in the sidebar to bring applications back into scope."),
             tone = "warn")
}

ranked_count <- function(values, mode) {
  agg <- as.data.frame(table(values), stringsAsFactors = FALSE)
  if (!nrow(agg)) return(cad_empty("Nothing to rank yet."))
  names(agg) <- c("label", "value")
  cad_ranked_bars(agg, mode = mode)
}

backlog_by_owner <- function(d, mode) {
  u <- d[d$migration_status == "Not decided", , drop = FALSE]
  if (!nrow(u)) {
    return(cad_empty("Every application in scope has a decision recorded."))
  }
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
        "leaves one row behind, and this chart draws that history."))
    ))
  }
  if (nrow(history) < 2L) {
    return(cad_section(
      "Migration progress over time",
      sprintf("%s recorded so far.", pluralise(nrow(history), "snapshot")),
      cad_empty("Two or more snapshots are needed before a trend can be drawn. Refresh from the platform again later and the line will start here.")
    ))
  }

  pts <- utils::tail(history, 60L)
  when <- parse_time(pts$recorded_utc)
  labels <- lapply(seq_along(when), function(i) list(
    short = format(when[i], "%d %b"),
    long = format(when[i], "%d %B %Y, %H:%M UTC")))
  settled_pct <- 100 * as_num0(pts$settled) / pmax(as_num0(pts$applications), 1)

  cad_section(
    "Migration progress over time",
    sprintf("Share of the estate settled at each of the last %s. The estate itself changes size, so this is a share rather than a count.",
            pluralise(nrow(pts), "snapshot")),
    cad_line_chart(
      series = list(
        list(name = "Settled", values = settled_pct, colour = status_colour("Migrated", mode)),
        list(name = "Awaiting a decision",
             values = 100 * as_num0(pts$Not.decided) / pmax(as_num0(pts$applications), 1),
             colour = status_colour("Not decided", mode))
      ),
      x_labels = labels, mode = mode,
      y_fmt = function(v) paste0(round(v), "%"),
      value_fmt = function(v) paste0(formatC(v, format = "f", digits = 1), "%"),
      y_title = "Percentage of all applications on the server. This chart ignores the sidebar filters, because each snapshot records the whole estate.")
  )
}
