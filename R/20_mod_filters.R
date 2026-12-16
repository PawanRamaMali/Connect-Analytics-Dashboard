# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - the shared filter sidebar
#
# One set of filters serves every tab, so a question asked on the Overview
# carries over to the Applications list and to Usage without being re-stated.
# ---------------------------------------------------------------------------

mod_filters_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    shiny::uiOutput(ns("scope")),
    shiny::checkboxGroupInput(ns("status"), "Migration status", choices = STATUS_LEVELS,
                              selected = STATUS_LEVELS),
    shiny::selectInput(ns("phase"), "Phase", choices = c("All phases" = "")),
    shiny::selectInput(ns("class"), "Content type", choices = c("All content types" = "")),
    shiny::selectInput(ns("activity"), "Recorded activity",
                       choices = c("All activity levels" = "")),
    shiny::selectizeInput(ns("owner"), "Owner", choices = NULL, multiple = TRUE,
                          options = list(placeholder = "All owners",
                                         plugins = list("remove_button"))),
    shiny::textInput(ns("search"), "Search", placeholder = "name, title, tag or GUID"),
    shiny::checkboxInput(ns("undecided"), "Only those awaiting a decision", FALSE),
    htmltools::div(
      class = "cad-sidebar-actions",
      shiny::actionButton(ns("reset"), "Reset filters",
                          class = "btn-sm btn-outline-secondary")
    )
  )
}

mod_filters_server <- function(id, catalog) {
  shiny::moduleServer(id, function(input, output, session) {

    # Repopulate the choice lists whenever a new inventory arrives, keeping
    # whatever the viewer had already chosen.
    shiny::observeEvent(catalog(), {
      d <- catalog()
      shiny::req(d)
      fill <- function(inputId, values, all_label) {
        values <- sort(unique(values[has_text(values)]))
        shiny::updateSelectInput(session, inputId,
                                 choices = c(stats::setNames("", all_label),
                                             stats::setNames(values, values)),
                                 selected = shiny::isolate(input[[inputId]]))
      }
      fill("phase", d$phase, "All phases")
      fill("class", d$app_class, "All content types")
      fill("activity", d$activity, "All activity levels")
      shiny::updateSelectizeInput(session, "owner",
                                  choices = sort(unique(d$owner_label[has_text(d$owner_label)])),
                                  selected = shiny::isolate(input$owner), server = TRUE)
    })

    shiny::observeEvent(input$reset, {
      shiny::updateCheckboxGroupInput(session, "status", selected = STATUS_LEVELS)
      shiny::updateSelectInput(session, "phase", selected = "")
      shiny::updateSelectInput(session, "class", selected = "")
      shiny::updateSelectInput(session, "activity", selected = "")
      shiny::updateSelectizeInput(session, "owner", selected = character(0))
      shiny::updateTextInput(session, "search", value = "")
      shiny::updateCheckboxInput(session, "undecided", value = FALSE)
    })

    spec <- shiny::reactive(list(
      status = input$status,
      phase = input$phase %||% "",
      class = input$class %||% "",
      activity = input$activity %||% "",
      owner = input$owner,
      search = trimws(input$search %||% ""),
      undecided = isTRUE(input$undecided)
    ))

    list(
      spec = spec,
      set_scope = function(text) output$scope <- shiny::renderUI({
        htmltools::div(class = "cad-scope", text)
      })
    )
  })
}

# A filter the caller left out means "do not filter on it", so fill the gaps
# rather than letting a missing field decide what the viewer sees.
normalize_spec <- function(spec) {
  one <- function(x) {
    x <- as.character(x %||% "")
    if (!length(x)) "" else x[1]
  }
  list(
    status = as.character(spec$status %||% character(0)),
    phase = one(spec$phase),
    class = one(spec$class),
    activity = one(spec$activity),
    owner = as.character(spec$owner %||% character(0)),
    search = trimws(one(spec$search)),
    undecided = isTRUE(spec$undecided)
  )
}

# Applied in one place so every tab sees exactly the same subset.
apply_filters <- function(d, spec) {
  if (is.null(d) || !nrow(d)) return(d)
  spec <- normalize_spec(spec)
  keep <- rep(TRUE, nrow(d))
  if (length(spec$status)) keep <- keep & d$migration_status %in% spec$status
  if (has_text(spec$phase)) keep <- keep & blank_na(d$phase) == spec$phase
  if (has_text(spec$class)) keep <- keep & d$app_class == spec$class
  if (has_text(spec$activity)) keep <- keep & d$activity == spec$activity
  if (length(spec$owner)) keep <- keep & d$owner_label %in% spec$owner
  if (isTRUE(spec$undecided)) keep <- keep & d$migration_status == "Not decided"
  if (has_text(spec$search)) {
    hay <- tolower(paste(col_or(d, "name"), col_or(d, "title"), d$guid, d$owner_label,
                         blank_na(d$all_tags)))
    keep <- keep & grepl(tolower(spec$search), hay, fixed = TRUE)
  }
  d[keep, , drop = FALSE]
}

filters_are_active <- function(spec) {
  spec <- normalize_spec(spec)
  isTRUE(spec$undecided) || has_text(spec$phase) || has_text(spec$class) || has_text(spec$activity) ||
    length(spec$owner) > 0 || has_text(spec$search) ||
    (length(spec$status) > 0 && length(spec$status) < length(STATUS_LEVELS))
}
