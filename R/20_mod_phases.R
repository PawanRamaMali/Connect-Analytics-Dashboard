# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Phases
#
# The landing page, and the one people work from: the phase table the
# migration tracker leads on, then every application inside each phase with
# the address to open, the owner to ask and where its decision stands.
#
# The denominator is the scope baseline, not the catalog. An application that
# has been deleted from the platform keeps its row in its phase, because it
# has not stopped being something the review is accountable for.
# ---------------------------------------------------------------------------

mod_phases_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_phases_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      d <- state$apps()
      if (!nrow(d)) return(empty_scope_banner())

      mode <- state$mode()
      cfg <- state$cfg
      inv <- state$inventory()
      has_baseline <- isTRUE((inv$meta$baseline_n %||% 0L) > 0L)

      htmltools::tagList(
        report_bar(ns, d, inv),
        state$notice_ui(),
        cad_completeness_banner(inv, cfg),
        scope_banner(inv, cfg, d),
        phase_card(d, mode, has_baseline),
        phase_tabs_card(d, mode, has_baseline),
        cad_note("Every table on this page filters itself: type under a column heading to narrow it, and use the search box to look across all of its columns at once. Filtering a table changes what that table shows, and nothing else on the page."),
        cad_note("A retirement decision is not a completed retirement, and unrecorded communication is not inferred. Verify owner approval, dependencies, archiving and the source GUID before anything is removed.")
      )
    })

    stamp <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

    output$report_xlsx <- shiny::downloadHandler(
      filename = function() paste0("migration_report_", stamp(), ".xlsx"),
      content = function(file) write_workbook(file, state, overview_export(state$apps()))
    )
    output$report_csv <- shiny::downloadHandler(
      filename = function() paste0("migration_applications_", stamp(), ".csv"),
      content = function(file) {
        utils::write.csv(overview_export(state$apps()), file, row.names = FALSE, na = "")
      }
    )
    output$report_phase_csv <- shiny::downloadHandler(
      filename = function() paste0("migration_by_phase_", stamp(), ".csv"),
      content = function(file) {
        utils::write.csv(phase_summary(state$apps()), file, row.names = FALSE, na = "")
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

# The landing page is where somebody decides to send the list to an owner, so
# the report downloads from here rather than only from the Applications tab.
# A download is always the whole scope: a table's own filters narrow that
# table, not the file somebody is about to send on.
report_bar <- function(ns, d, inv) {
  htmltools::div(
    class = "cad-report-bar",
    htmltools::div(
      class = "cad-report-text",
      htmltools::div(class = "cad-report-title", "Migration report"),
      htmltools::div(class = "cad-report-sub", sprintf(
        "%s across %s, as read %s. The download covers the whole scope.",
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

# The tracker's central table: every phase, split by what has been decided and
# how far the outreach got.
phase_card <- function(d, mode, has_baseline) {
  s <- phase_summary(d)
  if (!nrow(s)) return(NULL)
  cad_section(
    "Portfolio and outreach by phase",
    if (has_baseline) {
      "Each phase of the review, split by decision and by how far the owner conversation got."
    } else {
      "Phases come from the scope baseline. Without one every application sits in a single group."
    },
    # Every column flexes rather than being pinned to a width, so the slack on
    # a wide monitor is shared out instead of being dumped into the first
    # column and leaving one enormous filter box above the phase names.
    htmltools::div(class = "cad-table-wrap",
                   cad_table(
                     s, page_size = 10L, searchable = FALSE, pagination = nrow(s) > 10,
                     columns = c(
                       list(Phase = reactable::colDef(minWidth = 200)),
                       stats::setNames(
                         lapply(setdiff(names(s), "Phase"), function(nm) {
                           reactable::colDef(minWidth = if (nm == "Contacted") 112 else 96,
                                             align = "right",
                                             filterMethod = cad_number_filter())
                         }),
                         setdiff(names(s), "Phase"))))),
    htmltools::div(
      class = "cad-stack", style = "margin-top:18px;",
      lapply(seq_len(nrow(s)), function(i) {
        row <- d[blank_na(d$phase) == s$Phase[i], , drop = FALSE]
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
                                   fmt_int(s$Contacted[i])))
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
    cad_legend(status_parts_table(d$migration_status, mode))
  )
}

# One tab per phase, each listing the applications in it. This is the part of
# the page somebody actually works from: the name to open, the URL to send on,
# who owns it and where its decision stands.
phase_tabs_card <- function(d, mode, has_baseline) {
  if (!nrow(d)) return(NULL)
  phases <- levels(phase_factor(d$phase, d$baseline_phase_order))
  phases <- phases[phases %in% blank_na(d$phase)]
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
    sprintf("Every application in each phase, with its address, its owner and where its decision stands. Filter any column, or search across all of them. %s",
            if (has_baseline) {
              "An application the platform no longer has keeps its row here rather than disappearing from its phase."
            } else {
              "Without a scope baseline these are the applications the catalog returned."
            }),
    do.call(bslib::navset_tab, panels)
  )
}

phase_table <- function(rows, mode) {
  if (!nrow(rows)) return(cad_empty("No applications in this phase."))
  live <- as_lgl(rows$on_platform)
  tbl <- data.frame(
    Status = match(rows$migration_status, STATUS_LEVELS),
    Application = rows$display_name,
    Owner = rows$owner_label,
    Email = blank_na(rows$owner_email),
    Type = rows$app_class,
    URL = blank_na(rows$app_url),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  cad_table(
    tbl,
    page_size = 25L,
    defaultSorted = list(Status = "asc"),
    columns = list(
      Status = cad_status_column(rows$migration_status, mode),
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
      Owner = reactable::colDef(minWidth = 120),
      Email = reactable::colDef(minWidth = 160,
                                cell = function(v) if (has_text(v)) v else
                                  htmltools::tags$span(class = "cad-cell-muted", "not recorded")),
      Type = reactable::colDef(minWidth = 140),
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
