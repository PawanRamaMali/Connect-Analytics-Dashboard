# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Owners
#
# A migration is mostly a series of conversations, and this tab is the list of
# who to have them with: ordered by the size of each owner's undecided
# backlog, weighted by how much recorded use rides on it.
# ---------------------------------------------------------------------------

mod_owners_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mod_owners_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    summary <- shiny::reactive({
      d <- state$filtered()
      shiny::req(!is.null(d))
      owner_rollup(d)
    })

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      d <- state$filtered()
      if (!nrow(d)) return(no_matches_banner())
      s <- summary()
      mode <- state$mode()
      with_backlog <- sum(s$`Not decided` > 0)

      htmltools::tagList(
        state$notice_ui(),
        cad_grid(
          min = "300px",
          cad_section(
            "Who holds the estate",
            "Counted across the applications currently in scope.",
            cad_tiles(
              cad_stat_tile("Owners", fmt_int(nrow(s)),
                            sprintf("across %s", pluralise(nrow(d), "application"))),
              cad_stat_tile("With an undecided backlog", fmt_int(with_backlog),
                            "owners who still owe the review an answer",
                            swatch = status_colour("Not decided", mode),
                            icon = status_icon("Not decided")),
              cad_stat_tile("Unresolved owners",
                            fmt_int(sum(d$owner_label == "Unresolved owner")),
                            "no user record on the platform")
            )
          ),
          cad_section(
            "Largest undecided backlogs",
            "The owners to approach first. The figure is the number of their applications with no decision recorded.",
            backlog_by_owner(d, mode)
          )
        ),
        cad_section(
          "Every owner",
          "Ordered by undecided backlog, then by estate size. E-mail comes from the platform's own user directory.",
          aside = shiny::downloadButton(ns("csv"), "CSV", class = "btn-sm btn-outline-secondary"),
          htmltools::div(class = "cad-table-wrap", reactable::reactableOutput(ns("table")))
        )
      )
    })

    output$table <- reactable::renderReactable({
      s <- summary()
      if (!nrow(s)) {
        return(reactable::reactable(
          data.frame(Message = "No applications match the current filters.")))
      }
      usage_ok <- isTRUE(state$inventory()$meta$usage_ok)
      count_col <- function(name) reactable::colDef(name = name, width = 92, align = "right")
      reactable::reactable(
        s, defaultPageSize = 15, compact = TRUE, borderless = TRUE, highlight = TRUE,
        searchable = nrow(s) > 12,
        defaultSorted = list(`Not decided` = "desc"),
        columns = list(
          Owner = reactable::colDef(minWidth = 120, width = 132),
          Email = reactable::colDef(width = 190, cell = function(v) cad_na(v, "--")),
          Applications = reactable::colDef(width = 104, align = "right"),
          Migrated = count_col("Migrated"),
          `In progress` = count_col("In progress"),
          `To migrate` = count_col("To migrate"),
          `On hold` = count_col("On hold"),
          Retire = count_col("Retire"),
          `Not decided` = count_col("Not decided"),
          Active = count_col("Active"),
          Events = reactable::colDef(
            name = "Events", width = 96, align = "right",
            cell = function(v) if (usage_ok) fmt_compact(v) else "--")
        ))
    })

    output$csv <- shiny::downloadHandler(
      filename = function() paste0("connect_analytics_owners_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
      content = function(file) utils::write.csv(summary(), file, row.names = FALSE, na = "")
    )
  })
}

owner_rollup <- function(d) {
  if (!nrow(d)) return(data.frame())
  split_by <- paste(d$owner_label, d$owner_email, sep = "\r")
  parts <- split(seq_len(nrow(d)), split_by)
  rows <- lapply(names(parts), function(key) {
    i <- parts[[key]]
    bits <- strsplit(key, "\r", fixed = TRUE)[[1]]
    counts <- count_levels(d$migration_status[i], STATUS_LEVELS)
    row <- empty_df(
      Owner = bits[1],
      Email = if (length(bits) > 1 && has_text(bits[2])) bits[2] else NA_character_,
      Applications = length(i)
    )
    for (s in STATUS_LEVELS) row[[s]] <- unname(counts[[s]])
    row$Active <- sum(d$activity[i] == "Active", na.rm = TRUE)
    row$Events <- sum(as_num0(d$total_events[i]))
    row
  })
  out <- dplyr::bind_rows(rows)
  out <- out[order(-out$`Not decided`, -out$Applications, out$Owner), , drop = FALSE]
  rownames(out) <- NULL
  out
}
