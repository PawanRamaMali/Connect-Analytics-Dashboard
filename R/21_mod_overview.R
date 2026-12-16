# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Overview
#
# The front page answers "how far have we got, across the whole agreed scope,
# and what is left?". It leads with the same figures as the migration tracker
# it replaces: scope size, decisions taken, outreach, and the per-phase split.
#
# The denominator is the scope baseline, not the catalog. An application that
# has been deleted from the platform still occupies a row, because it has not
# stopped being something the review is accountable for.
# ---------------------------------------------------------------------------

mod_overview_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

# The front page is where somebody decides to send the list to an owner, so
# the report downloads from here rather than only from the Applications tab.
report_bar <- function(ns, d, inv) {
  htmltools::div(
    class = "cad-report-bar",
    htmltools::div(
      class = "cad-report-text",
      htmltools::div(class = "cad-report-title", "Migration report"),
      htmltools::div(class = "cad-report-sub", sprintf(
        "%s across %s, as read %s. The download follows the sidebar filters.",
        pluralise(nrow(d), "application"),
        pluralise(length(unique(d$phase)), "phase"),
        fmt_ago(inv$meta$fetched_at)))
    ),
    htmltools::div(
      class = "cad-report-actions",
      shiny::downloadButton(ns("report_xlsx"), "Download report",
                            class = "btn-sm btn-primary"),
      shiny::downloadButton(ns("report_csv"), "Applications (CSV)",
                            class = "btn-sm btn-outline-secondary"),
      shiny::downloadButton(ns("report_phase_csv"), "By phase (CSV)",
                            class = "btn-sm btn-outline-secondary")
    )
  )
}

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
        report_bar(session$ns, d, inv),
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
                            } else sprintf("of %s on the server", fmt_int(nrow(state$all())))),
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

        phase_card(d, mode, has_baseline),

        phase_tabs_card(d, mode, has_baseline),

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

    stamp <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

    output$report_xlsx <- shiny::downloadHandler(
      filename = function() paste0("migration_report_", stamp(), ".xlsx"),
      content = function(file) write_workbook(file, state, overview_export(state$filtered()))
    )
    output$report_csv <- shiny::downloadHandler(
      filename = function() paste0("migration_applications_", stamp(), ".csv"),
      content = function(file) {
        utils::write.csv(overview_export(state$filtered()), file, row.names = FALSE, na = "")
      }
    )
    output$report_phase_csv <- shiny::downloadHandler(
      filename = function() paste0("migration_by_phase_", stamp(), ".csv"),
      content = function(file) {
        utils::write.csv(phase_summary(state$filtered()), file, row.names = FALSE, na = "")
      }
    )
  })
}

# The columns somebody actually wants when they send this to an owner: what it
# is, whose it is, what was decided and whether it is still there.
overview_export <- function(d) {
  if (is.null(d) || !nrow(d)) return(data.frame(Note = "No applications in scope."))
  lead <- c("guid", "display_name", "name", "phase", "migration_status", "status_source",
            "on_platform", "in_baseline", "owner_label", "owner_email", "app_class",
            "app_mode", "activity", "total_events", "last_activity", "days_since_deploy",
            "decision_date", "decided_by", "decision_notes",
            "baseline_migration_decision", "baseline_response",
            "baseline_communication_date", "baseline_guid_match_confidence", "app_url")
  present <- intersect(lead, names(d))
  out <- d[, c(present, setdiff(names(d), present)), drop = FALSE]
  out[order(match(out$phase, unique(out$phase)),
            match(out$migration_status, STATUS_LEVELS), out$display_name), , drop = FALSE]
}

# --- pieces -----------------------------------------------------------------

no_matches_banner <- function() {
  cad_banner("No applications match the current filters",
             htmltools::p("Clear a filter in the sidebar to bring applications back into scope."),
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
      "<strong>%s</strong> in the baseline %s not found in the catalog, so %s reported as <strong>Deleted</strong> rather than dropped from the totals.",
      pluralise(gone, "application"), if (gone == 1L) "was" else "were",
      if (gone == 1L) "it is" else "they are")))))
  }
  if (extra > 0L) {
    bits <- c(bits, list(htmltools::tags$li(htmltools::HTML(sprintf(
      "<strong>%s</strong> on the platform %s in the baseline, so %s shown as 'Not in the baseline'. Add %s to the scope if %s in scope.",
      pluralise(extra, "application"), if (extra == 1L) "is not" else "are not",
      if (extra == 1L) "it is" else "they are",
      if (extra == 1L) "it" else "them", if (extra == 1L) "it is" else "they are")))))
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

# The tracker's central table: every phase, split by what has been decided and
# how far the outreach got.
phase_card <- function(d, mode, has_baseline) {
  if (!has_baseline) return(NULL)
  s <- phase_summary(d)
  if (!nrow(s)) return(NULL)
  cad_section(
    "Portfolio and outreach by phase",
    "Each phase of the review, split by decision and by how far the owner conversation got. Counts respond to the sidebar filters.",
    htmltools::div(
      class = "cad-stack",
      lapply(seq_len(nrow(s)), function(i) {
        row <- d[d$phase == s$Phase[i], , drop = FALSE]
        counts <- count_levels(row$migration_status, STATUS_LEVELS)
        blocks <- lapply(STATUS_LEVELS, function(st) {
          k <- unname(counts[[st]])
          if (is.na(k) || k == 0) return(NULL)
          htmltools::div(
            class = "cad-stack-block",
            style = sprintf("flex:%d 1 0; background:%s;", k, status_colour(st, mode)),
            !!!tip_attrs(sprintf("%s - %s: %s of %s", s$Phase[i], st,
                                 pluralise(k, "application"), fmt_int(s$Total[i]))))
        })
        htmltools::div(
          class = "cad-stack-row",
          htmltools::div(
            class = "cad-stack-name",
            htmltools::div(class = "cad-stack-name-main", s$Phase[i]),
            htmltools::div(class = "cad-stack-name-sub",
                           sprintf("%s replied, %s contacted", fmt_int(s$Replied[i]),
                                   fmt_int(s$`Contact recorded`[i])))
          ),
          htmltools::div(
            class = "cad-stack-track",
            htmltools::div(class = "cad-stack-bar",
                           style = sprintf("width:%.2f%%;",
                                           100 * s$Total[i] / max(s$Total, 1)), blocks)
          ),
          htmltools::div(class = "cad-stack-value", fmt_int(s$Total[i]))
        )
      })
    ),
    cad_legend(status_parts_table(d$migration_status, mode)),
    htmltools::div(class = "cad-table-wrap", style = "margin-top:16px;",
                   reactable::reactable(
                     s, compact = TRUE, borderless = TRUE, sortable = TRUE,
                     defaultPageSize = 10,
                     columns = list(Phase = reactable::colDef(minWidth = 150))))
  )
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
      y_title = "Percentage of all applications in scope. This chart ignores the sidebar filters, because each snapshot records the whole scope."))
}

# --- the per-phase application lists ----------------------------------------

# One tab per phase, each listing the applications in it. This is the part of
# the front page somebody actually works from: the name to open, the URL to
# send on, who owns it and where its decision stands.
phase_tabs_card <- function(d, mode, has_baseline) {
  if (!nrow(d)) return(NULL)
  phases <- levels(phase_factor(d$phase, d$baseline_phase_order))
  phases <- phases[phases %in% d$phase]
  if (!length(phases)) return(NULL)

  panels <- lapply(phases, function(ph) {
    rows <- d[blank_na(d$phase) == ph, , drop = FALSE]
    bslib::nav_panel(
      title = sprintf("%s (%s)", ph, fmt_int(nrow(rows))),
      htmltools::div(class = "cad-phase-panel", phase_table(rows, mode))
    )
  })

  cad_section(
    "Applications by phase",
    sprintf("Every application in each phase, with its address, its owner and where its decision stands. %s",
            if (has_baseline) {
              "An application the platform no longer has keeps its row here rather than disappearing from its phase."
            } else {
              "Phases come from the scope baseline; without one every application sits in a single group."
            }),
    do.call(bslib::navset_tab, panels)
  )
}

phase_table <- function(rows, mode) {
  if (!nrow(rows)) return(cad_empty("No applications in this phase match the current filters."))
  live <- as_lgl(rows$on_platform)
  tbl <- data.frame(
    Status = match(rows$migration_status, STATUS_LEVELS),
    Application = rows$display_name,
    Owner = rows$owner_label,
    URL = ifelse(live & has_text(rows$app_url), rows$app_url,
                 ifelse(has_text(rows$app_url), rows$app_url, "")),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  reactable::reactable(
    tbl,
    defaultPageSize = 10,
    showPageSizeOptions = TRUE,
    pageSizeOptions = c(10, 25, 50, 100),
    searchable = nrow(tbl) > 10,
    highlight = TRUE, compact = TRUE, borderless = TRUE,
    defaultSorted = list(Status = "asc"),
    columns = list(
      Status = reactable::colDef(
        width = 134, align = "left",
        cell = function(value, index) cad_status_pill(rows$migration_status[index], mode)),
      Application = reactable::colDef(
        minWidth = 170,
        cell = function(value, index) {
          # A link to content that has been removed would 404, so a deleted
          # application is named rather than linked.
          if (live[index] && has_text(rows$app_url[index])) {
            htmltools::tags$a(href = rows$app_url[index], target = "_blank",
                              rel = "noopener noreferrer", title = rows$guid[index], value)
          } else {
            htmltools::tags$span(title = rows$guid[index], value)
          }
        }),
      Owner = reactable::colDef(
        minWidth = 120,
        cell = function(value, index) {
          email <- rows$owner_email[index]
          htmltools::tagList(
            htmltools::div(value),
            if (has_text(email)) htmltools::div(class = "cad-cell-sub", email))
        }),
      URL = reactable::colDef(
        minWidth = 230, class = "cad-mono",
        cell = function(value, index) {
          if (!has_text(value)) {
            return(htmltools::tags$span(class = "cad-cell-muted", "not on the platform"))
          }
          htmltools::tags$span(title = value, value)
        })
    )
  )
}
