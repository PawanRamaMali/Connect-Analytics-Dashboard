# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - Usage
#
# A migration plan built on the catalog alone treats a dormant test app and
# the application three departments open every morning as the same unit of
# work. This tab exists to tell them apart, and to answer the question that
# usually decides the running order: is the undecided backlog carrying real
# traffic, or is it mostly things nobody has opened in months?
#
# Throughout: a zero means no recorded events were returned. It is a reason to
# ask the owner, never a reason to switch something off.
# ---------------------------------------------------------------------------

mod_usage_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    shiny::uiOutput(ns("body"))
  )
}

mod_usage_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    bucket <- shiny::reactive({
      choice <- input$bucket %||% "auto"
      if (identical(choice, "auto")) usage_bucket_size(state$cfg$lookback_days) else choice
    })

    series <- shiny::reactive({
      inv <- state$inventory()
      shiny::req(inv)
      usage_series(inv$usage_daily, state$filtered()$guid,
                   from = inv$meta$window_start, to = inv$meta$fetched_at,
                   bucket = bucket())
    })

    output$body <- shiny::renderUI({
      gate <- state$gate()
      if (!is.null(gate)) return(gate)
      inv <- state$inventory()
      d <- state$filtered()
      mode <- state$mode()
      cfg <- state$cfg

      if (!isTRUE(inv$meta$usage_ok)) return(usage_unavailable_banner(cfg))
      if (!nrow(d)) return(no_matches_banner())

      total_events <- sum(as_num0(d$total_events))
      # Which streams this server reports is a property of its version, so
      # describe what came back rather than naming streams that cannot exist.
      streams <- intersect(USAGE_STREAMS, inv$meta$usage_streams %||% USAGE_STREAMS)
      per_stream <- vapply(streams, function(s) sum(as_num0(d[[paste0(s, "_events")]])),
                           numeric(1))
      per_stream <- per_stream[per_stream > 0]
      stream_text <- if (length(per_stream)) {
        paste(sprintf("%s %s", fmt_compact(per_stream),
                      tolower(USAGE_STREAM_LABELS[names(per_stream)])), collapse = " and ")
      } else "no recorded events"
      quiet <- sum(d$activity %in% c("No recorded use", "Dormant"))
      quiet_undecided <- sum(d$activity %in% c("No recorded use", "Dormant") &
                             d$migration_status == "Not decided")
      ranked <- d[order(-as_num0(d$total_events)), , drop = FALSE]
      top10 <- utils::head(ranked, 10L)
      concentration <- if (total_events > 0) sum(as_num0(top10$total_events)) / total_events else NA_real_

      htmltools::tagList(
        state$notice_ui(),
        cad_completeness_banner(inv, cfg),

        cad_section(
          "Recorded activity over time",
          sprintf("Interactive sessions and content visits across the %s in scope, over the last %s days. Hover the chart, or focus it and use the arrow keys, to read a period.",
                  pluralise(nrow(d), "application"), fmt_int(cfg$lookback_days)),
          aside = shiny::radioButtons(
            ns("bucket"), NULL, inline = TRUE,
            choices = c("Automatic" = "auto", "By day" = "day", "By week" = "week"),
            selected = input$bucket %||% "auto"),
          usage_timeline(series(), bucket(), mode, streams),
          cad_note(stream_explainer(streams))
        ),

        cad_grid(
          min = "340px",
          cad_section(
            "Where the usage actually is",
            "Recorded events split by the migration status of the application that served them. This is the chart that argues about the running order: a large undecided block means real traffic is riding on undecided applications.",
            usage_by_status(d, mode, total_events)
          ),
          cad_section(
            "How concentrated it is",
            "Usage is almost never evenly spread. The busiest few applications usually deserve the careful migration; the long tail usually deserves a conversation about retirement.",
            cad_tiles(
              cad_stat_tile("Recorded events", fmt_compact(total_events), stream_text),
              cad_stat_tile("Quiet or dormant", fmt_int(quiet),
                            sprintf("%s of them undecided", fmt_int(quiet_undecided)),
                            swatch = status_colour("Not decided", mode),
                            icon = status_icon("Not decided"))
            ),
            cad_meter("Share served by the ten busiest", sum(as_num0(top10$total_events)),
                      max(total_events, 1), mode = mode,
                      caption = sprintf("%s of all recorded events in the window come from %s.",
                                        fmt_pct(concentration),
                                        pluralise(nrow(top10), "application")))
          )
        ),

        cad_section(
          "Busiest applications",
          "Ranked by recorded events in the window, with the weekly trend beside each one and its migration status on the left.",
          aside = shiny::downloadButton(ns("download"), "CSV",
                                        class = "btn-sm btn-outline-secondary"),
          busiest_applications(d, state, mode)
        ),

        cad_grid(
          cad_section(
            "Quiet, and still undecided",
            "No recorded events in the window and no decision on record. Usually the cheapest part of the backlog to clear, because the answer is often 'retire it'.",
            quiet_undecided_list(d, mode)
          ),
          cad_section(
            "Usage by content type",
            "Where the recorded traffic sits across the kinds of content on the server.",
            usage_by_class(d, mode)
          )
        ),

        cad_note("Every figure here counts events the platform recorded over the window. Content that is embedded, scheduled or consumed through an API may be under-reported, so treat a surprising zero as a question for the owner.")
      )
    })

    output$download <- shiny::downloadHandler(
      filename = function() paste0("connect_analytics_usage_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
      content = function(file) {
        d <- state$filtered()
        cols <- intersect(c("guid", "display_name", "owner_label", "migration_status",
                            "app_class", "activity",
                            paste0(rep(USAGE_STREAMS, each = 2), c("_events", "_users")),
                            "identified_users", "total_events", "last_activity",
                            "days_since_activity"),
                          names(d))
        out <- d[order(-as_num0(d$total_events)), cols, drop = FALSE]
        utils::write.csv(out, file, row.names = FALSE, na = "")
      }
    )
  })
}

# --- pieces -----------------------------------------------------------------

usage_unavailable_banner <- function(cfg) {
  cad_banner(
    "Usage could not be read",
    htmltools::p(paste(
      "The dashboard could not read the instrumentation endpoints, so no activity figures",
      "are available. The Diagnostics tab's fetch log records exactly which call failed.")),
    htmltools::p(class = "cad-meta", if (isTRUE(cfg$fetch_usage)) {
      "Everything else on the dashboard still reflects the catalog; only activity is missing."
    } else {
      "CONNECT_FETCH_USAGE is set to false, so usage was deliberately skipped."
    }),
    tone = "warn")
}

# Series slots follow the fixed categorical order, so a stream keeps its
# colour whichever server reported it.
USAGE_STREAM_COLOURS <- list(
  sessions = c(light = "#2a78d6", dark = "#3987e5"),
  visits   = c(light = "#eb6834", dark = "#d95926"),
  hits     = c(light = "#2a78d6", dark = "#3987e5")
)

usage_timeline <- function(s, bucket, mode, streams = USAGE_STREAMS) {
  if (is.null(s) || !nrow(s)) return(cad_empty("No recorded activity in this window."))
  streams <- intersect(streams, USAGE_STREAMS)
  streams <- streams[vapply(streams, function(k) sum(as_num0(s[[k]])) > 0, logical(1))]
  if (!length(streams)) {
    return(cad_empty("No events were recorded for the applications currently in scope."))
  }
  series <- lapply(streams, function(k) list(
    name = unname(USAGE_STREAM_LABELS[k]),
    values = s[[k]],
    colour = unname(USAGE_STREAM_COLOURS[[k]][[if (identical(mode, "dark")) "dark" else "light"]])
  ))
  cad_line_chart(series = series, x_labels = chart_date_labels(s$bucket_start, bucket),
                 mode = mode, y_title = sprintf("Recorded events per %s.", bucket))
}

usage_by_status <- function(d, mode, total_events) {
  if (!is.finite(total_events) || total_events <= 0) {
    return(cad_empty("No recorded events to attribute."))
  }
  parts <- status_parts_table(d$migration_status, mode, weights = as_num0(d$total_events))
  htmltools::tagList(
    cad_segmented_bar(parts, total = total_events, unit = "recorded event", legend = TRUE),
    cad_meter_list(parts[parts$count > 0, , drop = FALSE], mode = mode,
                   unit = "recorded event")
  )
}

busiest_applications <- function(d, state, mode, n = 12L) {
  ranked <- d[order(-as_num0(d$total_events)), , drop = FALSE]
  ranked <- utils::head(ranked[as_num0(ranked$total_events) > 0, , drop = FALSE], n)
  if (!nrow(ranked)) {
    return(cad_empty("No recorded events for the applications currently in scope."))
  }
  sparks <- state$sparklines()
  agg <- empty_df(
    label = ranked$display_name,
    value = as_num0(ranked$total_events),
    href = ranked$app_url,
    swatch = status_colour(ranked$migration_status, mode),
    icon = status_icon(ranked$migration_status),
    sub = sprintf("%s - %s", ranked$owner_label, ranked$migration_status)
  )
  agg$spark <- I(lapply(seq_len(nrow(ranked)), function(i) {
    v <- sparks[[ranked$guid[i]]] %||% 0L
    cad_sparkline(v, colour = status_colour(ranked$migration_status[i], mode), mode = mode,
                  label = sprintf("%s: weekly recorded events, %s in total",
                                  ranked$display_name[i], fmt_int(ranked$total_events[i])))
  }))
  cad_ranked_bars(agg, href_col = "href", swatch_col = "swatch", swatch_icon_col = "icon",
                  sub_col = "sub", spark_col = "spark", unit = "recorded event",
                  mode = mode, max_rows = n, value_fmt = fmt_compact)
}

quiet_undecided_list <- function(d, mode, n = 10L) {
  q <- d[d$migration_status == "Not decided" &
         d$activity %in% c("No recorded use", "Dormant"), , drop = FALSE]
  if (!nrow(q)) {
    return(cad_empty("Nothing in scope is both quiet and undecided."))
  }
  q <- q[order(-as_num0(q$days_since_deploy)), , drop = FALSE]
  shown <- utils::head(q, n)
  htmltools::tagList(
    htmltools::div(
      class = "cad-list",
      lapply(seq_len(nrow(shown)), function(i) {
        htmltools::div(
          class = "cad-list-row",
          htmltools::div(
            class = "cad-list-main",
            htmltools::tags$a(href = shown$app_url[i], target = "_blank",
                              rel = "noopener noreferrer", shown$display_name[i]),
            htmltools::div(class = "cad-list-sub",
                           sprintf("%s - %s", shown$owner_label[i], shown$app_class[i]))
          ),
          htmltools::div(class = "cad-list-meta",
                         if (is.na(shown$days_since_deploy[i])) "never deployed"
                         else sprintf("deployed %s", fmt_days_ago(shown$days_since_deploy[i])))
        )
      })
    ),
    if (nrow(q) > n) {
      cad_note(sprintf("Showing the %s longest since deployment, of %s in scope. The Applications tab lists them all.",
                       fmt_int(n), pluralise(nrow(q), "application")))
    }
  )
}

usage_by_class <- function(d, mode) {
  agg <- stats::aggregate(list(value = as_num0(d$total_events)),
                          by = list(label = d$app_class), FUN = sum)
  agg <- agg[agg$value > 0, , drop = FALSE]
  if (!nrow(agg)) return(cad_empty("No recorded events to attribute."))
  cad_ranked_bars(agg, unit = "recorded event", mode = mode, value_fmt = fmt_compact)
}

# What the streams on this server actually mean. The visits endpoint excludes
# Shiny, so on an older server the two streams are disjoint and adding them is
# correct - which is the opposite of what you would assume from the names.
stream_explainer <- function(streams) {
  if (all(c("sessions", "visits") %in% streams)) {
    paste("This server reports usage as two separate streams. An interactive session is",
          "somebody using a Shiny or Streamlit application; a content visit is somebody",
          "opening a report, a document or an API. The visits stream excludes Shiny, so",
          "the two do not double-count and the totals here are their sum.")
  } else if ("hits" %in% streams) {
    paste("This server reports usage as a single unified content hits stream, which",
          "covers interactive applications and everything else together.")
  } else if ("sessions" %in% streams) {
    "Only interactive session data was returned, so non-interactive content shows no activity."
  } else if ("visits" %in% streams) {
    "Only content visit data was returned. That stream excludes Shiny, so interactive applications show no activity."
  } else {
    "No usage stream returned any events for the applications in scope."
  }
}
