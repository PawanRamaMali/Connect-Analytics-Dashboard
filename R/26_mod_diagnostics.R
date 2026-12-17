# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Diagnostics
#
# Everything needed to decide whether to trust a number on the other tabs:
# where the data came from, how old it is, which API calls succeeded, and the
# precedence rules the statuses were resolved with.
# ---------------------------------------------------------------------------

mod_diagnostics_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_diagnostics_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    cfg <- state$cfg

    output$body <- shiny::renderUI({
      if (!config_is_usable(cfg)) return(state$config_banner())
      inv <- state$inventory()
      htmltools::tagList(
        if (length(cfg$problems)) {
          cad_banner("Configuration notes", htmltools::tags$ul(lapply(cfg$problems, htmltools::tags$li)),
                     tone = "warn")
        },
        cad_grid(
          min = "340px",
          cad_section(
            "Connection",
            "What this session read, and as whom. The API key is reduced to a fingerprint so that two people can confirm they are using the same credential without it appearing on screen.",
            if (is.null(inv)) cad_empty("Nothing read yet.") else connection_detail(cfg, inv)
          ),
          cad_section(
            "Snapshot",
            "Snapshots make the dashboard open quickly and are what give the progress chart its history.",
            snapshot_detail(cfg, inv, state),
            aside = if (snapshot_available(cfg)) {
              shiny::actionButton(ns("refresh_live"), "Read live and snapshot now",
                                  class = "btn-sm btn-outline-secondary")
            }
          )
        ),
        cad_section(
          "Environment variables",
          "Every setting is read from the environment at startup. Change one and restart the application.",
          htmltools::div(class = "cad-table-wrap", reactable::reactableOutput(ns("config")))
        ),
        cad_section(
          "API fetch log",
          "One row per call. A failed call is recorded, never read as a zero: the columns it would have filled say so instead.",
          htmltools::div(class = "cad-table-wrap", reactable::reactableOutput(ns("log")))
        ),
        cad_section(
          "How a status is decided",
          "In precedence order. The first source with an opinion wins, and the Applications tab names it for every row.",
          htmltools::tags$ol(
            class = "cad-ol",
            htmltools::tags$li(htmltools::tags$strong("Not on the platform"),
                               " - the GUID is in the scope baseline but the catalog did not return it, so it is reported as 'Deleted'."),
            htmltools::tags$li(htmltools::tags$strong("Locked on the platform"),
                               " - the content is locked, so it cannot be opened or run and the retirement has been carried out. Reported as 'Retired'. An application already recorded as 'Migrated' keeps that status: the lock is the end of that story, not a different one."),
            htmltools::tags$li(htmltools::tags$strong("Decision register"),
                               " - a row in the register: a deliberate human decision."),
            htmltools::tags$li(htmltools::tags$strong("Platform tag"),
                               sprintf(" - a tag under the '%s' category, so decisions already recorded on the platform are honoured.",
                                       cfg$tag_category)),
            htmltools::tags$li(htmltools::tags$strong("Target platform"),
                               " - an application with the same name or title already exists on the configured target server."),
            htmltools::tags$li(htmltools::tags$strong("Nothing yet"),
                               " - reported as 'Not decided'.")
          ),
          cad_note("Spellings are mapped onto the eight statuses by tense: an intention such as 'decommission' or 'do not migrate' becomes 'Retire', while a completed act such as 'decommissioned', 'archived' or 'locked' becomes 'Retired'. Anything unrecognised is reported as 'Not decided' and listed in the fetch log above."),
          cad_note("This dashboard issues GET requests only. It never deploys, never changes permissions, never deletes, and never reads the values of environment variables set on content. The register is the only thing it writes.")
        )
      )
    })

    shiny::observeEvent(input$refresh_live, state$refresh(force_live = TRUE))

    output$config <- reactable::renderReactable({
      cad_table(config_display(cfg), page_size = 25L,
                columns = list(
                  Setting = reactable::colDef(minWidth = 210, class = "cad-mono"),
                  Value = reactable::colDef(minWidth = 230)))
    })

    output$log <- reactable::renderReactable({
      inv <- state$inventory()
      if (is.null(inv)) return(reactable::reactable(data.frame(Message = "Nothing read yet.")))
      cad_table(
        inv$log, page_size = 25L,
        columns = list(
          section = reactable::colDef(name = "Section", minWidth = 180),
          status = reactable::colDef(
            name = "Result", width = 104,
            cell = function(v) htmltools::tags$span(class = paste0("cad-tag cad-tag-", tolower(v)), v)),
          rows = reactable::colDef(name = "Rows", width = 80, align = "right"),
          detail = reactable::colDef(name = "Detail", minWidth = 260),
          checked_utc = reactable::colDef(name = "Checked (UTC)", minWidth = 160,
                                          class = "cad-mono")))
    })
  })
}

connection_detail <- function(cfg, inv) {
  caps <- inv$meta$capabilities %||% list()
  streams <- inv$meta$usage_streams %||% character(0)
  cad_detail_list(list(
    "Server" = inv$meta$server,
    "Platform version" = cad_na(inv$meta$server_version, "not reported"),
    "Signed in as" = sprintf("%s (%s)", inv$meta$signed_in_as, inv$meta$signed_in_role),
    "Applications read" = sprintf("%s%s", fmt_int(inv$meta$n_apps),
                                  if (isTRUE(inv$meta$catalog_complete)) "" else " (cut short)"),
    "Content list paging" = if (isTRUE(inv$meta$catalog_paged)) {
      "This server paginates the content list, and every page was followed."
    } else {
      "This server returns the whole content list in one response, confirmed by asking for a second page."
    },
    "Usage endpoints" = if (!length(streams)) "none read" else {
      paste(unname(USAGE_STREAM_LABELS[streams]), collapse = " + ")
    },
    "Unified content hits" = if (isTRUE(caps$content_hits)) {
      "Supported (2025.04 or newer), so one stream covers all content."
    } else {
      "Not on this version (added in 2025.04), so sessions and visits are read separately."
    },
    "Data source" = if (identical(inv$meta$source, "snapshot")) "A stored snapshot" else "Read live from the platform",
    "Read at (UTC)" = sprintf("%s (%s)", iso_utc(inv$meta$fetched_at), fmt_ago(inv$meta$fetched_at)),
    "Usage window" = sprintf("%s to %s (%s days)", iso_utc(inv$meta$window_start),
                             iso_utc(inv$meta$fetched_at), fmt_int(inv$meta$lookback_days)),
    "Usage readable" = if (isTRUE(inv$meta$usage_ok)) {
      if (isTRUE(inv$meta$usage_truncated)) "Yes, but the page cap was reached" else "Yes"
    } else "No - the activity columns read 'Usage unavailable'",
    "Days of usage detail" = fmt_int(nrow(inv$usage_daily)),
    "Target platform" = if (!isTRUE(inv$meta$target_checked)) "Not configured" else {
      sprintf("%s (%s) - %s applications read%s", inv$meta$target_server,
              cad_na(inv$meta$target_version, "version not reported"),
              fmt_int(inv$meta$target_n %||% 0L),
              if (isTRUE(inv$meta$target_complete)) "" else ", cut short")
    },
    "Locked content" = if (!isTRUE(inv$meta$locked_reported)) {
      "Not reported by this server. Locking arrived in Connect 2024.08.0; nothing can be reported as Retired here."
    } else {
      sprintf("%s locked on the platform, reported as Retired",
              pluralise(inv$meta$locked_n %||% 0L, "application"))
    },
    "Decision register" = inv$meta$register_source %||% "not recorded",
    "Scope baseline" = baseline_detail(cfg, inv),
    "Migration tag values" = if (nrow(inv$tag_values)) {
      paste(inv$tag_values$name, collapse = ", ")
    } else sprintf("No '%s' tag category on this server", cfg$tag_category)
  ))
}

snapshot_detail <- function(cfg, inv, state) {
  if (!isTRUE(cfg$pins_available)) {
    return(cad_empty("The 'pins' package is not installed, so every load reads the platform live. Run install.packages('pins') to turn snapshots on."))
  }
  if (!snapshot_available(cfg)) {
    return(htmltools::tagList(
      cad_empty("No snapshot pin is configured, so every load reads the whole estate live."),
      cad_note("Set CONNECT_SNAPSHOT_PIN to a pin name to store a snapshot. Viewers then open the dashboard in a fraction of a second, and each snapshot leaves one row behind for the progress-over-time chart.")
    ))
  }
  versions <- snapshot_versions(cfg)
  history <- state$history()
  htmltools::tagList(
    cad_detail_list(list(
      "Board" = pin_board_describe(cfg),
      "Snapshot pin" = cfg$snapshot_pin,
      "History pin" = pin_history_name(cfg$snapshot_pin),
      "This session" = snapshot_status_line(cfg, inv),
      "Stored versions" = if (nrow(versions)) fmt_int(nrow(versions)) else "none yet",
      "Newest version" = if (nrow(versions)) as.character(versions$created[1]) else "none yet",
      "History points" = fmt_int(nrow(history)),
      "Accepted age" = sprintf("%s minutes", fmt_int(cfg$snapshot_max_age))
    )),
    if (!is.na(pin_board_error()) && !nrow(versions)) {
      cad_note(sprintf("The board reported: %s", pin_board_error()))
    }
  )
}

# Which pins the dashboard writes for itself, and which one it only ever
# reads, is the thing people get wrong: a configured-but-empty baseline pin
# looks like a bug and is simply a step not yet run.
baseline_detail <- function(cfg, inv) {
  n <- inv$meta$baseline_n %||% 0L
  src <- inv$meta$baseline_source %||% "not configured"
  if (n > 0L) return(sprintf("%s from %s", pluralise(n, "application"), src))
  if (isTRUE(cfg$baseline_in_pin)) {
    return(htmltools::tagList(
      htmltools::div(sprintf("%s is empty or unreadable.", src)),
      htmltools::div(class = "cad-meta", paste(
        "The dashboard only reads this pin; it never writes it. Publish the scope from",
        "a machine that has the tracker: set WRITE_TO_PIN <- TRUE in tools/import_tracker.R",
        "and run it."))))
  }
  htmltools::tagList(
    htmltools::div(sprintf("No scope read (%s).", src)),
    htmltools::div(class = "cad-meta",
                   "Without a baseline the dashboard reports only what the catalog returns, so deleted applications are not counted."))
}
