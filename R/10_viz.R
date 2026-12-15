# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - figures and bar marks
#
# Charts are built as plain HTML and CSS so that mark geometry, the surface
# gaps between fills, the direct labels and both colour modes are exact rather
# than approximated by a plotting library's theme. Every mark carries a hover
# and keyboard-focus tooltip and an accessible name, every status travels with
# an icon and a label so colour never carries meaning alone, and every chart
# has a table view behind it.
# ---------------------------------------------------------------------------

# Categorical slot 1, used wherever a one-hue magnitude ramp is wanted.
accent_hue <- function(mode = "light") if (identical(mode, "dark")) "#3987e5" else "#2a78d6"
accent_track <- function(mode = "light") if (identical(mode, "dark")) "#184f95" else "#cde2fb"

# A mark that can be hovered or focused, and that reads the same to a screen
# reader as it does in the tooltip.
tip_attrs <- function(text) {
  list(`data-tip` = text, tabindex = "0", role = "img", `aria-label` = text)
}

cad_na <- function(x, fallback = "Not recorded") {
  if (is.null(x) || !length(x)) return(fallback)
  x <- as.character(x)[1]
  if (!has_text(x)) fallback else x
}

# --- layout -----------------------------------------------------------------

cad_section <- function(title, subtitle = NULL, ..., aside = NULL, class = NULL) {
  htmltools::div(
    class = paste("cad-card", class),
    htmltools::div(
      class = "cad-card-head",
      htmltools::div(
        class = "cad-card-heading",
        htmltools::h2(class = "cad-card-title", title),
        if (!is.null(subtitle)) htmltools::p(class = "cad-card-sub", subtitle)
      ),
      if (!is.null(aside)) htmltools::div(class = "cad-card-aside", aside)
    ),
    htmltools::div(class = "cad-card-body", ...)
  )
}

cad_grid <- function(..., min = "320px", class = NULL) {
  htmltools::div(
    class = paste("cad-grid", class),
    style = sprintf("--cad-grid-min:%s;", min),
    ...
  )
}

cad_empty <- function(text) htmltools::div(class = "cad-empty", text)

cad_note <- function(...) htmltools::p(class = "cad-meta cad-note", ...)

# --- figures ----------------------------------------------------------------

cad_hero <- function(value, label, sub = NULL, trend = NULL) {
  htmltools::div(
    class = "cad-hero",
    htmltools::div(class = "cad-hero-value", value),
    htmltools::div(class = "cad-hero-label", label),
    if (!is.null(sub)) htmltools::div(class = "cad-hero-sub", sub),
    if (!is.null(trend)) htmltools::div(class = "cad-hero-trend", trend)
  )
}

cad_stat_tile <- function(label, value, sub = NULL, swatch = NULL, icon = NULL,
                          tip = NULL, spark = NULL, accent = NULL) {
  htmltools::div(
    # The label only needs to dodge the badge when there is a badge.
    class = paste("cad-tile", if (!is.null(tip)) "has-tip"),
    style = if (!is.null(accent)) sprintf("--cad-tile-accent:%s;", accent),
    if (!is.null(tip)) {
      htmltools::tags$span(class = "cad-tile-tip", `data-tip` = tip, tabindex = "0",
                           `aria-label` = tip, "i")
    },
    htmltools::div(
      class = "cad-tile-label",
      if (!is.null(swatch)) {
        htmltools::tags$span(class = "cad-swatch", `aria-hidden` = "true",
                             style = paste0("background:", swatch, ";"), icon)
      },
      htmltools::tags$span(label)
    ),
    htmltools::div(class = "cad-tile-value", value),
    if (!is.null(spark)) htmltools::div(class = "cad-tile-spark", spark),
    if (!is.null(sub)) htmltools::div(class = "cad-tile-sub", sub)
  )
}

cad_tiles <- function(...) htmltools::div(class = "cad-tiles", ...)

# One ratio against its whole. The fill carries state and the track is a
# lighter step of the same ramp, so the state reads across the whole bar.
cad_meter <- function(label, numerator, denominator, fill = NULL, track = NULL,
                      caption = NULL, mode = "light") {
  fill <- fill %||% accent_hue(mode)
  track <- track %||% accent_track(mode)
  pct <- if (is.na(denominator) || denominator == 0) NA_real_ else numerator / denominator
  width <- if (is.na(pct)) 0 else max(0, min(100, 100 * pct))
  tip <- sprintf("%s: %s of %s (%s)", label, fmt_int(numerator), fmt_int(denominator),
                 fmt_pct(pct))
  htmltools::div(
    class = "cad-meter",
    htmltools::div(
      class = "cad-meter-head",
      htmltools::tags$span(class = "cad-meter-label", label),
      htmltools::tags$span(class = "cad-meter-value", fmt_pct(pct))
    ),
    htmltools::div(
      class = "cad-meter-track", style = paste0("background:", track, ";"),
      !!!tip_attrs(tip),
      htmltools::div(class = "cad-meter-fill",
                     style = sprintf("width:%.2f%%;background:%s;", width, fill))
    ),
    if (!is.null(caption)) htmltools::div(class = "cad-caption", caption)
  )
}

# Several ratios, one per named row, each against the same whole.
cad_meter_list <- function(df, mode = "light", unit = "application") {
  if (!nrow(df)) return(cad_empty("Nothing to show yet."))
  total <- max(sum(df$count), 1)
  htmltools::div(
    class = "cad-meters",
    lapply(seq_len(nrow(df)), function(i) {
      share <- df$count[i] / total
      tip <- sprintf("%s: %s (%s)", df$name[i], pluralise(df$count[i], unit), fmt_pct(share))
      htmltools::div(
        class = "cad-meter-row",
        htmltools::div(class = "cad-meter-row-name",
                       htmltools::tags$span(class = "cad-swatch", `aria-hidden` = "true",
                                            style = sprintf("background:%s;color:%s;",
                                                            df$colour[i], df$ink[i]),
                                            df$icon[i]),
                       htmltools::tags$span(df$name[i])),
        htmltools::div(class = "cad-meter-row-track",
                       htmltools::div(class = "cad-meter-row-fill",
                                      style = sprintf("width:%.2f%%;background:%s;",
                                                      100 * share, df$colour[i]),
                                      !!!tip_attrs(tip))),
        htmltools::div(class = "cad-meter-row-value", fmt_int(df$count[i]))
      )
    })
  )
}

# --- segmented bar ----------------------------------------------------------

# One whole split into parts. 28px tall, 4px corners, a 2px surface gap between
# blocks, each block's share printed at its leading edge where it fits. The
# legend lists the parts in block order and repeats no numbers.
cad_segmented_bar <- function(parts, total = NULL, legend = TRUE, unit = "application",
                              label_fn = NULL) {
  parts <- parts[parts$count > 0, , drop = FALSE]
  total <- total %||% sum(parts$count)
  if (!nrow(parts) || total == 0) return(cad_empty("No applications to show."))
  shares <- parts$count / total
  label_fn <- label_fn %||% function(i) fmt_pct(shares[i])
  blocks <- lapply(seq_len(nrow(parts)), function(i) {
    tip <- sprintf("%s: %s (%s of %s)", parts$name[i], pluralise(parts$count[i], unit),
                   fmt_pct(shares[i]), fmt_int(total))
    htmltools::div(
      class = "cad-seg-block",
      style = sprintf("flex: %.6f 1 0; background:%s; color:%s;", shares[i],
                      parts$colour[i], parts$ink[i]),
      !!!tip_attrs(tip),
      # Below about 7% the printed share collides with the block edge; that
      # value stays in the counts beneath and in the table view.
      if (shares[i] >= 0.07) htmltools::tags$span(class = "cad-seg-text", label_fn(i))
    )
  })
  htmltools::tagList(
    htmltools::div(class = "cad-seg", role = "group",
                   `aria-label` = sprintf("Split of %s", pluralise(total, unit)), blocks),
    if (legend) cad_legend(parts)
  )
}

cad_legend <- function(parts) {
  htmltools::div(
    class = "cad-legend",
    lapply(seq_len(nrow(parts)), function(i) {
      htmltools::div(
        class = "cad-legend-item",
        htmltools::tags$span(class = "cad-swatch", `aria-hidden` = "true",
                             style = sprintf("background:%s;color:%s;",
                                             parts$colour[i], parts$ink[i]),
                             parts$icon[i]),
        htmltools::tags$span(parts$name[i])
      )
    })
  )
}

# The segmented bar's legend deliberately repeats no numbers, so the counts
# live here: one compact cell per status with its swatch, count and share.
cad_status_counts <- function(parts, total = NULL, on_click_id = NULL) {
  total <- total %||% sum(parts$count)
  if (!nrow(parts) || total == 0) return(cad_empty("No applications in scope."))
  htmltools::div(
    class = "cad-counts",
    lapply(seq_len(nrow(parts)), function(i) {
      htmltools::div(
        class = "cad-count",
        htmltools::div(
          class = "cad-count-head",
          htmltools::tags$span(class = "cad-swatch", `aria-hidden` = "true",
                               style = sprintf("background:%s;color:%s;",
                                               parts$colour[i], parts$ink[i]),
                               parts$icon[i]),
          htmltools::tags$span(class = "cad-count-name", parts$name[i])
        ),
        htmltools::div(class = "cad-count-value", fmt_int(parts$count[i])),
        htmltools::div(class = "cad-count-share",
                       sprintf("%s of the estate", fmt_pct(parts$count[i] / total)))
      )
    })
  )
}

# --- ranked bars ------------------------------------------------------------

# Magnitude, high to low, one hue. Bars share a baseline and values are direct
# labelled at the end of each bar rather than read off an axis.
cad_ranked_bars <- function(df, value_col = "value", label_col = "label", fill = NULL,
                            unit = "application", max_rows = 12L, href_col = NULL,
                            swatch_col = NULL, swatch_icon_col = NULL, spark_col = NULL,
                            sub_col = NULL, mode = "light", value_fmt = fmt_int) {
  fill <- fill %||% accent_hue(mode)
  if (!nrow(df)) return(cad_empty("Nothing to rank yet."))
  df <- df[order(-as_num0(df[[value_col]])), , drop = FALSE]
  if (nrow(df) > max_rows) df <- df[seq_len(max_rows), , drop = FALSE]
  top <- max(as_num0(df[[value_col]]), na.rm = TRUE)
  if (!is.finite(top) || top <= 0) top <- 1
  htmltools::div(
    class = paste("cad-rank", if (!is.null(spark_col)) "cad-rank-spark"),
    lapply(seq_len(nrow(df)), function(i) {
      v <- as_num0(df[[value_col]][i])
      nm <- df[[label_col]][i]
      tip <- sprintf("%s: %s", nm, pluralise(v, unit))
      name_body <- if (!is.null(href_col) && has_text(df[[href_col]][i])) {
        htmltools::tags$a(href = df[[href_col]][i], target = "_blank",
                          rel = "noopener noreferrer", nm)
      } else nm
      htmltools::div(
        class = "cad-rank-row",
        htmltools::div(
          class = "cad-rank-name", title = nm,
          if (!is.null(swatch_col)) {
            htmltools::tags$span(class = "cad-swatch", `aria-hidden` = "true",
                                 style = paste0("background:", df[[swatch_col]][i], ";"),
                                 if (!is.null(swatch_icon_col)) df[[swatch_icon_col]][i])
          },
          htmltools::tags$span(
            class = "cad-rank-name-text",
            name_body,
            if (!is.null(sub_col) && has_text(df[[sub_col]][i])) {
              htmltools::tags$span(class = "cad-rank-name-sub", df[[sub_col]][i])
            }
          )
        ),
        htmltools::div(
          class = "cad-rank-track",
          htmltools::div(class = "cad-rank-fill",
                         style = sprintf("width:%.2f%%;background:%s;", 100 * v / top, fill),
                         !!!tip_attrs(tip))
        ),
        if (!is.null(spark_col)) htmltools::div(class = "cad-rank-spark-cell", df[[spark_col]][[i]]),
        htmltools::div(class = "cad-rank-value", value_fmt(v))
      )
    })
  )
}

# --- stacked rows -----------------------------------------------------------

# Several wholes on one shared axis: one row per group, blocks in status order,
# surface gaps between them, counts carried by the tooltip and the table view.
cad_stacked_rows <- function(df, group_col, status_col, mode = "light", max_rows = 12L,
                             unit = "application", subtitle_col = NULL) {
  if (!nrow(df)) return(cad_empty("Nothing to show yet."))
  groups <- df[[group_col]]
  totals <- sort(table(groups), decreasing = TRUE)
  keep <- names(totals)[seq_len(min(length(totals), max_rows))]
  widest <- max(as.integer(totals[keep]), na.rm = TRUE)
  sub_lookup <- if (!is.null(subtitle_col)) {
    tapply(df[[subtitle_col]], groups, function(x) {
      x <- unique(x[has_text(x)])
      if (!length(x)) NA_character_ else x[1]
    })
  } else NULL
  htmltools::div(
    class = "cad-stack",
    lapply(keep, function(g) {
      sub <- df[groups == g, , drop = FALSE]
      counts <- count_levels(sub[[status_col]], STATUS_LEVELS)
      n <- sum(counts)
      blocks <- lapply(STATUS_LEVELS, function(s) {
        k <- unname(counts[[s]])
        if (is.na(k) || k == 0) return(NULL)
        htmltools::div(
          class = "cad-stack-block",
          style = sprintf("flex:%d 1 0; background:%s;", k, status_colour(s, mode)),
          !!!tip_attrs(sprintf("%s - %s: %s of %s", g, s, pluralise(k, unit), fmt_int(n)))
        )
      })
      htmltools::div(
        class = "cad-stack-row",
        htmltools::div(
          class = "cad-stack-name",
          htmltools::div(class = "cad-stack-name-main", g),
          if (!is.null(sub_lookup) && has_text(sub_lookup[[g]])) {
            htmltools::div(class = "cad-stack-name-sub", sub_lookup[[g]])
          }
        ),
        htmltools::div(
          class = "cad-stack-track",
          # Rows stay comparable: each row's width is its share of the widest.
          htmltools::div(class = "cad-stack-bar",
                         style = sprintf("width:%.2f%%;", 100 * n / widest), blocks)
        ),
        htmltools::div(class = "cad-stack-value", fmt_int(n))
      )
    })
  )
}

# --- status chrome ----------------------------------------------------------

cad_status_pill <- function(status, mode = "light") {
  htmltools::tags$span(
    class = "cad-pill",
    style = sprintf("background:%s;color:%s;", status_colour(status, mode),
                    status_ink(status)),
    htmltools::tags$span(class = "cad-pill-icon", `aria-hidden` = "true", status_icon(status)),
    htmltools::tags$span(status)
  )
}

status_parts_table <- function(status_vector, mode = "light", weights = NULL) {
  if (is.null(weights)) {
    counts <- count_levels(status_vector, STATUS_LEVELS)
  } else {
    counts <- vapply(STATUS_LEVELS, function(s) {
      sum(as_num0(weights[as.character(status_vector) == s]))
    }, numeric(1))
  }
  empty_df(
    name = STATUS_LEVELS,
    count = unname(counts),
    colour = status_colour(STATUS_LEVELS, mode),
    ink = status_ink(STATUS_LEVELS),
    icon = status_icon(STATUS_LEVELS)
  )
}

# --- detail -----------------------------------------------------------------

cad_detail_list <- function(pairs) {
  pairs <- pairs[!vapply(pairs, function(v) is.null(v) || !length(v), logical(1))]
  htmltools::div(
    class = "cad-detail",
    htmltools::tags$dl(lapply(names(pairs), function(k) {
      htmltools::tagList(htmltools::tags$dt(k), htmltools::tags$dd(pairs[[k]]))
    }))
  )
}

cad_banner <- function(title, ..., tone = c("info", "warn", "stop")) {
  tone <- match.arg(tone)
  htmltools::div(
    class = paste0("cad-banner cad-banner-", tone),
    if (!is.null(title)) htmltools::h2(title),
    ...
  )
}

# --- completeness -----------------------------------------------------------

# A short list is the one failure mode that looks exactly like good news, so
# it gets a banner rather than a line in a log nobody opens.
completeness_warnings <- function(inv, cfg) {
  if (is.null(inv)) return(character(0))
  m <- inv$meta
  w <- character(0)
  if (!isTRUE(m$catalog_complete)) {
    w <- c(w, sprintf(paste("The content list was cut short at %s applications: the page cap",
                            "was reached. Raise CONNECT_CATALOG_MAX_PAGES and refresh."),
                      fmt_int(m$n_apps)))
  }
  if (isTRUE(m$usage_truncated)) {
    w <- c(w, paste("Usage was cut short before the whole window had been read, so activity",
                    "figures are lower than the truth. Raise CONNECT_MAX_USAGE_PAGES or",
                    "CONNECT_FETCH_DEADLINE_SECONDS, or shorten CONNECT_USAGE_LOOKBACK_DAYS,",
                    "then refresh."))
  }
  if (!isTRUE(m$usage_ok) && isTRUE(cfg$fetch_usage)) {
    w <- c(w, paste("Usage could not be read at all. Every activity figure reads",
                    "'Usage unavailable' rather than zero; the fetch log says which call failed."))
  }
  if (isTRUE(m$target_checked) && !isTRUE(m$target_complete)) {
    w <- c(w, paste("The target server's content list was incomplete, so some already-migrated",
                    "applications may still be reported as undecided."))
  }
  w
}

cad_completeness_banner <- function(inv, cfg) {
  w <- completeness_warnings(inv, cfg)
  if (!length(w)) return(NULL)
  cad_banner(
    if (length(w) == 1L) "This view is incomplete" else "This view is incomplete",
    htmltools::tags$ul(lapply(w, htmltools::tags$li)),
    htmltools::p(class = "cad-meta",
                 "Counts below are of what was read, not of what exists. The Diagnostics tab has the per-call detail."),
    tone = "warn")
}
