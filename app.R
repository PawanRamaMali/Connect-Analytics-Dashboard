# ---------------------------------------------------------------------------
# Connect Analytics Dashboard
#
# A read-only migration status board for a Posit Connect estate. The
# administrator API key is read from the CONNECT_API_KEY environment variable
# and is never written to disk, logged or shown in the interface.
#
#   CONNECT_SERVER=https://connect.example.com
#   CONNECT_API_KEY=<administrator API key>
#
# Everything else lives in R/: the data layer (config, api, status, register,
# usage, inventory, snapshot), the component layer (viz, charts) and one Shiny
# module per tab. See README.md.
# ---------------------------------------------------------------------------

library(shiny)
library(bslib)
library(htmltools)
suppressPackageStartupMessages({
  library(dplyr)
  library(reactable)
})

# Shiny auto-loads R/ when the app is launched from a directory; sourcing it
# here as well costs nothing and keeps `Rscript app.R` working too.
for (f in sort(list.files("R", pattern = "[.][Rr]$", full.names = TRUE))) {
  source(f, local = FALSE)
}

CFG <- app_config()
APP_TITLE <- "Connect Analytics Dashboard"

# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------

cad_theme <- bs_theme(
  version = 5,
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  heading_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif")
)

ui <- page_navbar(
  title = APP_TITLE,
  id = "nav",
  theme = cad_theme,
  fillable = FALSE,
  window_title = APP_TITLE,

  sidebar = sidebar(
    width = 292, title = "Filters", open = "desktop", class = "cad-sidebar",
    mod_filters_ui("filters")
  ),

  header = tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "dashboard.css"),
    tags$script(src = "charts.js", defer = NA)
  ),

  nav_panel("Overview", mod_overview_ui("overview")),
  nav_panel("Usage", mod_usage_ui("usage")),
  nav_panel("Applications", mod_applications_ui("applications")),
  nav_panel("Decisions", mod_decisions_ui("decisions")),
  nav_panel("Owners", mod_owners_ui("owners")),
  nav_panel("Diagnostics", mod_diagnostics_ui("diagnostics")),

  nav_spacer(),
  nav_item(uiOutput("status_box", inline = TRUE)),
  nav_item(input_dark_mode(id = "mode", mode = "light"))
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------

server <- function(input, output, session) {

  inventory <- reactiveVal(NULL)
  history <- reactiveVal(empty_history())
  load_error <- reactiveVal(NULL)
  notice <- reactiveVal(NULL)
  busy <- reactiveVal(FALSE)
  store <- register_store(CFG)

  colour_mode <- reactive(if (identical(input$mode, "dark")) "dark" else "light")

  # --- loading --------------------------------------------------------------

  # A snapshot is tried first: on a large estate it is the difference between
  # opening the dashboard and waiting for it.
  load_inventory <- function(force_live = FALSE) {
    if (!config_is_usable(CFG)) {
      load_error("Configuration incomplete.")
      return(invisible(NULL))
    }
    busy(TRUE)
    on.exit(busy(FALSE), add = TRUE)
    load_error(NULL)

    if (!force_live) {
      snap <- tryCatch(snapshot_load(CFG), error = function(e) NULL)
      if (!is.null(snap)) {
        inventory(snap)
        history(tryCatch(history_read(CFG), error = function(e) empty_history()))
        return(invisible(NULL))
      }
    }

    withProgress(message = "Reading the platform", value = 0, {
      result <- tryCatch(
        fetch_inventory(CFG, progress = function(msg, value) {
          setProgress(value = value, detail = msg)
        }),
        # Name the step. "$ operator is invalid for atomic vectors" on its own
        # tells nobody anything; "while reading the content catalog" does.
        error = function(e) {
          msg <- api_redact(conditionMessage(e), CFG$api_key)
          step <- fetch_current_step()
          structure(list(msg = if (has_text(step)) sprintf("%s (while %s)", msg, step) else msg),
                    class = "cad_error")
        })

      if (inherits(result, "cad_error")) {
        inventory(NULL)
        load_error(result$msg)
        return(invisible(NULL))
      }

      inventory(result)
      load_error(NULL)

      if (snapshot_available(CFG) && isTRUE(CFG$snapshot_write)) {
        setProgress(value = 1, detail = "Writing the snapshot")
        saved <- tryCatch(snapshot_save(CFG, result),
                          error = function(e) list(ok = FALSE, error = conditionMessage(e)))
        if (!isTRUE(saved$ok)) {
          showNotification(sprintf("Read the platform, but the snapshot could not be written: %s",
                                   saved$error), type = "warning", duration = 10)
        }
      }
      history(tryCatch(history_read(CFG), error = function(e) empty_history()))
    })
    invisible(NULL)
  }

  observeEvent(input$refresh, load_inventory(force_live = TRUE), ignoreInit = TRUE)
  observeEvent(input$retry, load_inventory(force_live = TRUE), ignoreInit = TRUE)
  session$onFlushed(function() load_inventory(), once = TRUE)

  catalog <- reactive({
    inv <- inventory()
    if (is.null(inv)) NULL else inv$catalog
  })

  # --- filters --------------------------------------------------------------

  filters <- mod_filters_server("filters", catalog)

  filtered <- reactive({
    d <- catalog()
    if (is.null(d)) return(NULL)
    apply_filters(d, filters$spec())
  })

  observe({
    d <- catalog()
    if (is.null(d)) return()
    f <- filtered()
    filters$set_scope(sprintf("Showing %s of %s applications.",
                              fmt_int(nrow(f)), fmt_int(nrow(d))))
  })

  # --- derived --------------------------------------------------------------

  # Computed once per inventory rather than once per table cell.
  sparklines <- reactive({
    inv <- inventory()
    if (is.null(inv)) return(list())
    usage_sparklines(inv$usage_daily, inv$catalog$guid, to = inv$meta$fetched_at, weeks = 12L)
  })

  overview_spark <- reactive({
    inv <- inventory()
    d <- filtered()
    if (is.null(inv) || is.null(d) || !nrow(d) || !isTRUE(inv$meta$usage_ok)) return(NULL)
    s <- usage_series(inv$usage_daily, d$guid, from = inv$meta$window_start,
                      to = inv$meta$fetched_at, bucket = "week")
    if (!nrow(s) || sum(s$sessions, s$visits) == 0) return(NULL)
    cad_sparkline(s$sessions + s$visits, mode = colour_mode(), width = 112, height = 26,
                  label = "Recorded events per week across the applications in scope")
  })

  # --- shared chrome --------------------------------------------------------

  config_banner <- function() {
    cad_banner(
      "The dashboard needs its environment variables",
      tags$p(paste("The administrator API key is read from the environment so that no",
                   "credential is ever stored in this project. Set the variables below,",
                   "then restart the application.")),
      tags$ul(lapply(CFG$problems, tags$li)),
      tags$p("In a .Renviron file beside the app, or in the environment of the process that runs it:"),
      tags$pre(paste("CONNECT_SERVER=https://connect.example.com",
                     "CONNECT_API_KEY=<administrator API key>", sep = "\n")),
      tone = "stop")
  }

  gate <- function() {
    if (!config_is_usable(CFG)) return(config_banner())
    if (!is.null(load_error())) {
      return(cad_banner(
        "The platform could not be read",
        tags$p(load_error()),
        tags$p(class = "cad-meta", "The API key is never included in this message."),
        actionButton("retry", "Try again", class = "btn-sm btn-outline-secondary"),
        tone = "stop"))
    }
    if (is.null(inventory())) {
      return(cad_banner(NULL, tags$p("Reading the platform..."), tone = "info"))
    }
    NULL
  }

  notice_ui <- function() {
    msg <- notice()
    if (is.null(msg)) return(NULL)
    div(class = "cad-banner cad-banner-ok", msg)
  }

  # Re-resolving locally keeps a save instant: the platform is not called again.
  reload_register <- function() {
    inv <- inventory()
    if (is.null(inv)) return(invisible(NULL))
    reg <- tryCatch(store$read(), error = function(e) empty_register())
    inv$register <- reg
    inv$catalog <- resolve_status(inv$catalog, reg, CFG)
    inventory(inv)
    invisible(NULL)
  }

  state <- list(
    cfg = CFG,
    inventory = inventory,
    history = history,
    register_store = store,
    all = catalog,
    filtered = filtered,
    mode = colour_mode,
    sparklines = sparklines,
    overview_spark = overview_spark,
    gate = gate,
    config_banner = config_banner,
    notice_ui = notice_ui,
    set_notice = function(msg) notice(msg),
    reload_register = reload_register,
    refresh = function(force_live = TRUE) load_inventory(force_live = force_live)
  )

  mod_overview_server("overview", state)
  mod_usage_server("usage", state)
  mod_applications_server("applications", state)
  mod_decisions_server("decisions", state)
  mod_owners_server("owners", state)
  mod_diagnostics_server("diagnostics", state)

  # --- navbar status --------------------------------------------------------

  output$status_box <- renderUI({
    inv <- inventory()
    label <- if (isTRUE(busy())) {
      "reading..."
    } else if (is.null(inv)) {
      "not read yet"
    } else {
      sprintf("%s %s", if (identical(inv$meta$source, "snapshot")) "snapshot" else "live",
              fmt_ago(inv$meta$fetched_at))
    }
    tagList(
      tags$span(class = "cad-navmeta", title = if (!is.null(inv)) iso_utc(inv$meta$fetched_at),
                label),
      actionButton("refresh", "Refresh", class = "btn-sm btn-outline-secondary",
                   title = "Read the estate from the platform again")
    )
  })
}

shinyApp(ui, server)
