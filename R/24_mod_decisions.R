# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Decisions
#
# The only writing this dashboard does. A decision saved here goes to the
# register - a CSV file, or a pin when one is configured - and never back to
# the platform. Saving re-resolves every status locally, so the effect is
# immediate without another read of the estate.
# ---------------------------------------------------------------------------

mod_decisions_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_decisions_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    cfg <- state$cfg

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      reg <- state$inventory()$register
      htmltools::tagList(
        state$notice_ui(),
        cad_section(
          "Record a decision",
          paste("The platform can describe what an application is; only the team can say what",
                "happens to it. A decision saved here takes precedence over platform tags and",
                "over target-server detection."),
          if (!isTRUE(cfg$allow_register_edit)) {
            cad_banner(NULL, htmltools::p(
              "Editing is turned off. Set CONNECT_ALLOW_REGISTER_EDIT=true to record decisions here."),
              tone = "warn")
          } else decision_form(ns, input)
        ),
        cad_section(
          "Decision register",
          sprintf("%s recorded in %s. Filter any column to find one. An application missing from the register falls back to a platform tag, then to target-server detection, then to 'Not decided'.",
                  pluralise(nrow(reg), "decision"), state$register_store$describe),
          aside = shiny::downloadButton(ns("download"), "Download register",
                                        class = "btn-sm btn-outline-secondary"),
          htmltools::div(class = "cad-table-wrap", reactable::reactableOutput(ns("table")))
        )
      )
    })

    # The picker holds the whole catalog, so it is fed from the server rather
    # than rendered into the page.
    shiny::observeEvent(state$apps(), {
      d <- state$apps()
      shiny::req(d)
      shiny::updateSelectizeInput(
        session, "app",
        choices = stats::setNames(d$guid, sprintf("%s  -  %s  (%s)", d$display_name,
                                                  d$owner_label, substr(d$guid, 1, 8))),
        selected = shiny::isolate(input$app), server = TRUE)
    })

    chosen <- shiny::reactive({
      g <- input$app
      if (!has_text(g %||% "")) return(NULL)
      d <- state$apps()
      row <- d[d$guid == g, , drop = FALSE]
      if (!nrow(row)) NULL else row
    })

    # Pre-fill the form with whatever is already recorded for the chosen app.
    shiny::observeEvent(input$app, {
      row <- chosen()
      if (is.null(row)) return()
      shiny::updateSelectInput(session, "status", selected = row$migration_status[1])
      shiny::updateTextInput(session, "by", value = cad_na(row$decided_by, ""))
      shiny::updateTextInput(session, "notes", value = cad_na(row$decision_notes, ""))
      shiny::updateTextInput(session, "target", value = cad_na(row$recorded_target_url, ""))
      if (has_text(row$decision_date[1])) {
        dt <- suppressWarnings(as.Date(row$decision_date[1]))
        if (!is.na(dt)) shiny::updateDateInput(session, "date", value = dt)
      }
    }, ignoreInit = TRUE)

    output$hint <- shiny::renderUI({
      row <- chosen()
      if (is.null(row)) {
        return(htmltools::div(class = "cad-meta",
                              "Choose an application to see what is currently recorded for it."))
      }
      st <- row$migration_status[1]
      htmltools::div(
        class = "cad-hint",
        htmltools::div(
          class = "cad-hint-head",
          cad_status_pill(st, state$mode()),
          htmltools::tags$span(class = "cad-meta", sprintf("decided by: %s", row$status_source[1]))
        ),
        htmltools::div(class = "cad-meta", status_hint(st))
      )
    })

    shiny::observeEvent(input$save, {
      shiny::req(isTRUE(cfg$allow_register_edit))
      row <- chosen()
      if (is.null(row)) {
        shiny::showNotification("Choose an application first.", type = "warning")
        return()
      }
      ok <- tryCatch({
        register_upsert(state$register_store, row$guid[1], input$status,
                        decided_by = input$by, decision_date = format(input$date),
                        target_url = input$target, notes = input$notes)
        TRUE
      }, error = function(e) {
        shiny::showNotification(api_redact(conditionMessage(e), cfg$api_key),
                                type = "error", duration = 12)
        FALSE
      })
      if (ok) {
        state$reload_register()
        state$set_notice(sprintf("Recorded '%s' as %s.", row$display_name[1], input$status))
        shiny::showNotification(sprintf("Saved: '%s' is now %s.", row$display_name[1],
                                        input$status), type = "message")
      }
    })

    shiny::observeEvent(input$clear, {
      shiny::req(isTRUE(cfg$allow_register_edit))
      row <- chosen()
      if (is.null(row)) return()
      ok <- tryCatch({
        register_remove(state$register_store, row$guid[1])
        TRUE
      }, error = function(e) {
        shiny::showNotification(api_redact(conditionMessage(e), cfg$api_key), type = "error")
        FALSE
      })
      if (ok) {
        state$reload_register()
        state$set_notice(NULL)
        shiny::showNotification(
          "Removed from the register. The status falls back to a tag, the target server, or 'Not decided'.",
          type = "message")
      }
    })

    output$table <- reactable::renderReactable({
      inv <- state$inventory()
      shiny::req(inv)
      reg <- inv$register
      if (!nrow(reg)) {
        return(reactable::reactable(data.frame(Message = "No decisions recorded yet.")))
      }
      app <- inv$catalog$display_name[match(reg$content_guid, inv$catalog$guid)]
      app[is.na(app)] <- "No longer on this server"
      show <- data.frame(
        Application = app,
        Status = normalize_status(reg$migration_status),
        `Decided on` = reg$decision_date,
        `Decided by` = reg$decided_by,
        Notes = reg$notes,
        GUID = reg$content_guid,
        stringsAsFactors = FALSE, check.names = FALSE
      )
      mode <- state$mode()
      cad_table(
        show, page_size = 25L,
        defaultSorted = list(`Decided on` = "desc"),
        columns = list(
          Application = reactable::colDef(minWidth = 160),
          # The register stores the status as text, so this column needs no
          # rank behind it and filters on what it shows.
          Status = reactable::colDef(width = 134,
                                     cell = function(v) cad_status_pill(v, mode)),
          `Decided on` = reactable::colDef(width = 110),
          `Decided by` = reactable::colDef(width = 120),
          Notes = reactable::colDef(minWidth = 180),
          GUID = reactable::colDef(minWidth = 150, class = "cad-mono")
        ))
    })

    output$download <- shiny::downloadHandler(
      filename = function() paste0("migration_register_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
      content = function(file) {
        utils::write.csv(state$inventory()$register, file, row.names = FALSE, na = "")
      }
    )
  })
}

decision_form <- function(ns, input) {
  htmltools::tagList(
    htmltools::div(
      class = "cad-form",
      shiny::selectizeInput(ns("app"), "Application", choices = NULL, width = "100%",
                            options = list(placeholder = "Search by name, title or GUID")),
      shiny::selectInput(ns("status"), "Status", choices = STATUS_LEVELS,
                         selected = "To migrate", width = "100%"),
      shiny::textInput(ns("by"), "Decided by", value = "", width = "100%",
                       placeholder = "your name"),
      shiny::dateInput(ns("date"), "Decision date", value = Sys.Date(), width = "100%")
    ),
    htmltools::div(
      class = "cad-form cad-form-wide",
      shiny::textInput(ns("target"), "Target URL (optional)", width = "100%",
                       placeholder = "https://target.example.com/content/..."),
      shiny::textInput(ns("notes"), "Notes (optional)", width = "100%",
                       placeholder = "dependency, approval or validation reference")
    ),
    shiny::uiOutput(ns("hint")),
    htmltools::div(
      class = "cad-form-actions",
      shiny::actionButton(ns("save"), "Save decision", class = "btn-sm btn-primary"),
      shiny::actionButton(ns("clear"), "Remove this application's decision",
                          class = "btn-sm btn-outline-secondary")
    )
  )
}
