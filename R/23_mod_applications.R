# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Applications
#
# The table the rest of the dashboard points at. Every chart elsewhere has its
# full, inspectable version here, and every row can be expanded to the whole
# record behind it.
# ---------------------------------------------------------------------------

mod_applications_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_applications_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      cad_section(
        "Applications",
        "Every application in scope, the status that applies to it and the source that decided it. Filter any column, search across all of them, and expand a row for the full record.",
        aside = htmltools::tagList(
          shiny::downloadButton(ns("csv"), "CSV", class = "btn-sm btn-outline-secondary"),
          shiny::downloadButton(ns("xlsx"), "Workbook", class = "btn-sm btn-outline-secondary")
        ),
        htmltools::div(class = "cad-table-wrap", reactable::reactableOutput(ns("table")))
      )
    })

    output$table <- reactable::renderReactable({
      d <- state$apps()
      shiny::req(!is.null(d))
      mode <- state$mode()
      inv <- state$inventory()
      if (!nrow(d)) {
        return(reactable::reactable(
          data.frame(Message = "No applications in scope.")))
      }
      sparks <- state$sparklines()
      usage_ok <- isTRUE(inv$meta$usage_ok)
      target_checked <- isTRUE(inv$meta$target_checked)

      tbl <- data.frame(
        # Held as the pipeline rank so the column sorts Migrated -> Not decided
        # rather than alphabetically; the cell renders the pill itself, and
        # cad_status_column() teaches the filter to read the name behind it.
        Status = match(d$migration_status, STATUS_LEVELS),
        Application = d$display_name,
        Owner = d$owner_label,
        Phase = blank_na(d$phase),
        Type = d$app_class,
        Activity = d$activity,
        Trend = seq_len(nrow(d)),
        Events = as_num0(d$total_events),
        `Last used` = fmt_days_ago(d$days_since_activity),
        `Decided by` = d$status_source,
        stringsAsFactors = FALSE, check.names = FALSE
      )

      cad_table(
        tbl,
        page_size = 25L,
        defaultSorted = list(Status = "asc"),
        rowClass = "cad-row",
        columns = list(
          Status = cad_status_column(d$migration_status, mode),
          Application = reactable::colDef(
            minWidth = 190,
            cell = function(value, index) {
              htmltools::tags$a(href = d$app_url[index], target = "_blank",
                                rel = "noopener noreferrer", title = d$guid[index], value)
            }),
          Owner = reactable::colDef(minWidth = 110),
          Phase = reactable::colDef(minWidth = 110),
          Type = reactable::colDef(minWidth = 115),
          Activity = reactable::colDef(minWidth = 105),
          Trend = reactable::colDef(
            name = "12 weeks", width = 120, sortable = FALSE, filterable = FALSE,
            cell = function(value, index) {
              if (!usage_ok) return("--")
              cad_sparkline(sparks[[d$guid[index]]] %||% 0L,
                            colour = status_colour(d$migration_status[index], mode),
                            mode = mode, width = 96, height = 22,
                            label = sprintf("%s: weekly recorded events", d$display_name[index]))
            }),
          Events = reactable::colDef(
            width = 100, align = "right",
            # A number filter reads as a threshold: "500" means 500 or more,
            # and ">" or "<" in front of it says which way.
            filterMethod = cad_number_filter(),
            cell = function(value) if (usage_ok) fmt_compact(value) else "--"),
          `Last used` = reactable::colDef(width = 110, align = "right"),
          `Decided by` = reactable::colDef(minWidth = 150)
        ),
        details = function(index) {
          app_detail(d[index, , drop = FALSE], mode, target_checked, usage_ok,
                     sparks[[d$guid[index]]])
        }
      )
    })

    export_table <- shiny::reactive({
      d <- state$apps()
      shiny::req(!is.null(d))
      lead <- c("guid", "name", "title", "display_name", "migration_status", "status_source",
                "decision_date", "decided_by", "decision_notes", "owner_username",
                "owner_email", "owner_name", "app_class", "app_mode", "access_scope",
                "published", "locked", "locked_message", "last_deployed",
              "days_since_deploy", "activity",
                paste0(rep(USAGE_STREAMS, each = 3), c("_events", "_users", "_last")),
                "identified_users", "total_events", "last_activity", "days_since_activity",
                "found_on_target", "all_tags", "tag_status_raw", "recorded_target_url",
                "app_url", "phase", "in_baseline", "on_platform",
                paste0("baseline_", setdiff(BASELINE_COLUMNS, c("source_guid", "phase"))))
      present <- intersect(lead, names(d))
      d[, c(present, setdiff(names(d), present)), drop = FALSE]
    })

    stamp <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

    output$csv <- shiny::downloadHandler(
      filename = function() paste0("connect_analytics_applications_", stamp(), ".csv"),
      content = function(file) utils::write.csv(export_table(), file, row.names = FALSE, na = "")
    )

    output$xlsx <- shiny::downloadHandler(
      filename = function() paste0("connect_analytics_dashboard_", stamp(), ".xlsx"),
      content = function(file) write_workbook(file, state, export_table())
    )
  })
}

# --- pieces -----------------------------------------------------------------

app_detail <- function(row, mode, target_checked, usage_ok, spark) {
  cad_detail_list(list(
    "GUID" = row$guid,
    "Name" = cad_na(col_or(row, "name")),
    "On the platform" = if (as_lgl(row$on_platform)) "Yes" else
      "No - the GUID was not found when the catalog was read",
    "Phase" = cad_na(row$phase, "Not in the baseline"),
    "Owner response" = cad_na(row$baseline_response, "not recorded"),
    "Owner contacted" = cad_na(row$baseline_communication_date, "not recorded"),
    "Baseline decision" = cad_na(row$baseline_migration_decision, "not recorded"),
    "GUID match confidence" = cad_na(row$baseline_guid_match_confidence, "not recorded"),
    "Baseline comments" = cad_na(row$baseline_comments, "none"),
    "Owner" = paste0(cad_na(row$owner_label),
                     if (has_text(row$owner_email)) paste0(" (", row$owner_email, ")") else ""),
    "Status" = cad_status_pill(row$migration_status, mode),
    "Status decided by" = cad_na(row$status_source),
    "Locked on the platform" = if (as_lgl(row$locked)) {
      paste("Yes - it cannot be opened or run.",
            if (has_text(row$locked_message)) sprintf("The platform's message: %s",
                                                      row$locked_message) else "")
    } else "No",
    "Decision recorded" = if (has_text(row$decision_date)) {
      sprintf("%s by %s", row$decision_date, cad_na(row$decided_by, "an unnamed reviewer"))
    } else "Not recorded",
    "Decision notes" = cad_na(row$decision_notes, "None"),
    "Platform tags" = cad_na(row$all_tags, "None"),
    "Content type" = sprintf("%s (%s)", cad_na(row$app_class), cad_na(col_or(row, "app_mode"))),
    "Access" = cad_na(row$access_scope),
    "Last deployed" = if (is.na(row$days_since_deploy)) "Never deployed" else {
      sprintf("%s (%s)", cad_na(row$last_deployed), fmt_days_ago(row$days_since_deploy))
    },
    # Only the streams this server actually reports; naming the others would
    # invent a distinction the platform does not make at this version.
    "Recorded events" = if (!usage_ok) "Usage unavailable" else {
      present <- USAGE_STREAMS[vapply(USAGE_STREAMS, function(s) {
        k <- paste0(s, "_events")
        k %in% names(row) && as_num0(row[[k]]) > 0
      }, logical(1))]
      if (!length(present)) "none recorded in the window" else {
        paste(vapply(present, function(s) sprintf("%s %s", fmt_int(row[[paste0(s, "_events")]]),
                                                  tolower(USAGE_STREAM_LABELS[[s]])),
                     character(1)), collapse = ", ")
      }
    },
    "Identified users" = if (usage_ok) fmt_int(row$identified_users) else "Usage unavailable",
    "Last recorded use" = cad_na(row$last_activity, "No recorded use in the window"),
    "Weekly trend" = if (usage_ok && !is.null(spark)) {
      cad_sparkline(spark, colour = status_colour(row$migration_status, mode), mode = mode,
                    width = 180, height = 34)
    } else NULL,
    "On the target platform" = if (!target_checked) "Not checked" else {
      if (as_lgl(row$found_on_target)) "A matching application exists on the target"
      else "No match found"
    },
    "Open" = htmltools::tags$a(href = row$app_url, target = "_blank",
                               rel = "noopener noreferrer", "Open on the platform")
  ))
}

write_workbook <- function(file, state, applications) {
  inv <- state$inventory()
  parts <- status_parts_table(state$apps()$migration_status)
  summary <- empty_df(
    Status = parts$name,
    Applications = parts$count,
    Share = sprintf("%.1f%%", 100 * parts$count / max(sum(parts$count), 1))
  )
  notes <- empty_df(
    Item = c("Server", "Read at (UTC)", "Data source", "Usage window",
             "Applications in scope", "Signed in as", "Status precedence",
             "Reading a zero", "Target platform", "Decision register"),
    Value = c(
      inv$meta$server,
      iso_utc(inv$meta$fetched_at),
      if (identical(inv$meta$source, "snapshot")) "A stored snapshot pin" else "Read live from the platform",
      sprintf("%s to %s", iso_utc(inv$meta$window_start), iso_utc(inv$meta$fetched_at)),
      as.character(nrow(applications)),
      sprintf("%s (%s)", inv$meta$signed_in_as, inv$meta$signed_in_role),
      "Decision register, then platform tag, then presence on the target platform, then 'Not decided'.",
      "A zero means no recorded events were returned, not proof that an application is unused.",
      if (isTRUE(inv$meta$target_checked)) inv$meta$target_server else "Not configured",
      inv$meta$register_source %||% "not recorded")
  )
  daily <- inv$usage_daily
  if (!is.null(daily) && nrow(daily)) {
    daily <- daily[daily$content_guid %in% applications$guid, , drop = FALSE]
    daily$application <- inv$catalog$display_name[match(daily$content_guid, inv$catalog$guid)]
  }

  wb <- openxlsx::createWorkbook()
  header <- openxlsx::createStyle(fgFill = "#163A59", fontColour = "#FFFFFF",
                                  textDecoration = "bold", valign = "center")
  # The per-phase rollup is the table people copy out of the front page, so
  # it belongs in the report rather than only on screen.
  by_phase <- tryCatch(phase_summary(state$apps()), error = function(e) data.frame())
  # The two scope exceptions, as sheets: the counts in the banner are only
  # useful to somebody who can see which applications they are.
  columns <- function(g, cols) g[, intersect(cols, names(g)), drop = FALSE]
  missing <- tryCatch({
    g <- state$apps()
    columns(g[!as_lgl(g$on_platform), , drop = FALSE],
            c("guid", "display_name", "phase", "owner_label", "owner_email",
              "migration_status", "status_source", "baseline_migration_decision",
              "baseline_response", "baseline_guid_match_confidence",
              "baseline_comments", "app_url"))
  }, error = function(e) data.frame())
  unlisted <- tryCatch({
    g <- state$apps()
    columns(g[as_lgl(g$on_platform) & !as_lgl(g$in_baseline), , drop = FALSE],
            c("guid", "display_name", "name", "owner_label", "owner_email", "app_class",
              "app_mode", "access_scope", "last_deployed", "activity", "total_events",
              "migration_status", "app_url"))
  }, error = function(e) data.frame())
  sheets <- list(Readme = notes, Summary = summary, `By phase` = by_phase,
                 Applications = applications, `Not on the platform` = missing,
                 `Not in the baseline` = unlisted,
                 `Usage by day` = daily, Register = inv$register,
                 `Progress history` = state$history(), `Fetch log` = inv$log)
  for (nm in names(sheets)) {
    s <- sheets[[nm]]
    if (is.null(s) || !is.data.frame(s) || !ncol(s)) s <- data.frame(Note = "No rows returned.")
    openxlsx::addWorksheet(wb, nm, gridLines = FALSE)
    openxlsx::writeData(wb, nm, s, headerStyle = header, withFilter = nrow(s) > 0,
                        keepNA = FALSE)
    openxlsx::freezePane(wb, nm, firstRow = TRUE)
    openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(s)),
                           widths = pmin(44, pmax(14, nchar(names(s)) + 4)))
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}
