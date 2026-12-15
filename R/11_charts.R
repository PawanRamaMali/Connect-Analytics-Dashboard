# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - time series marks
#
# An HTML chart is interactive by default, so these ship a crosshair and a
# tooltip rather than leaving the reader to estimate values off an axis. The
# SVG is drawn here and the hover layer is wired up by www/charts.js, which
# reads the geometry back out of the data attributes on the wrapper.
#
# One axis, always. Interactive sessions and content visits are both counts of
# events, so they share a scale; nothing in this dashboard is ever drawn
# against a second y axis.
# ---------------------------------------------------------------------------

CHART_W <- 760
CHART_H <- 260

chart_ink <- function(mode) {
  if (identical(mode, "dark")) {
    list(grid = "#2c2c2a", axis = "#383835", muted = "#898781", text = "#c3c2b7",
         surface = "#1a1a19")
  } else {
    list(grid = "#e1e0d9", axis = "#c3c2b7", muted = "#898781", text = "#52514e",
         surface = "#fcfcfb")
  }
}

# A readable ceiling: 1, 2, 2.5 or 5 times a power of ten.
nice_ceiling <- function(x) {
  if (!is.finite(x) || x <= 0) return(1)
  mag <- 10^floor(log10(x))
  for (m in c(1, 2, 2.5, 5, 10)) if (x <= m * mag) return(m * mag)
  10 * mag
}

svg_path <- function(xs, ys) {
  paste0("M", paste(sprintf("%.2f %.2f", xs, ys), collapse = " L "))
}

# --- line chart -------------------------------------------------------------

# `series` is a list of list(name =, values =, colour =). `x_labels` are the
# tooltip labels, one per point; `axis_labels` are the sparse tick labels.
cad_line_chart <- function(series, x_labels, mode = "light", y_title = NULL,
                           height = CHART_H, area = NULL, max_ticks = 7L,
                           y_fmt = fmt_compact, value_fmt = fmt_int,
                           empty_text = "No recorded activity in this window.") {
  n <- length(x_labels)
  ink <- chart_ink(mode)
  if (!n || !length(series)) return(cad_empty(empty_text))

  top <- nice_ceiling(max(c(unlist(lapply(series, function(s) s$values)), 0), na.rm = TRUE))
  area <- area %||% (length(series) == 1L)

  # Direct labels sit in the right margin, so the margin has to be wide enough
  # for the longest series name rather than a guessed constant.
  label_direct <- length(series) > 1
  longest <- max(c(0, nchar(vapply(series, function(s) s$name, character(1)))))
  pad <- list(l = 46, r = if (label_direct) max(60, 18 + longest * 6.3) else 46,
              t = 14, b = 30)
  plot_w <- CHART_W - pad$l - pad$r
  plot_h <- height - pad$t - pad$b
  xs <- if (n == 1L) pad$l + plot_w / 2 else pad$l + (seq_len(n) - 1) * plot_w / (n - 1)
  y_of <- function(v) pad$t + plot_h * (1 - pmin(pmax(as_num0(v), 0), top) / top)

  # Where two lines finish close together their labels would overlap, so nudge
  # them apart while keeping their original order.
  end_y <- vapply(series, function(s) y_of(s$values[n]), numeric(1))
  label_y <- end_y
  if (label_direct && length(end_y) > 1) {
    ord <- order(end_y)
    spaced <- sort(end_y)
    for (i in seq_along(spaced)[-1]) {
      if (spaced[i] - spaced[i - 1] < 14) spaced[i] <- spaced[i - 1] + 14
    }
    shift <- max(0, max(spaced) - (pad$t + plot_h))
    label_y[ord] <- spaced - shift
  }

  # --- grid and axes ---
  grid_vals <- seq(0, top, length.out = 5)
  grid <- lapply(grid_vals, function(v) {
    y <- y_of(v)
    htmltools::tagList(
      htmltools::tags$line(x1 = pad$l, x2 = pad$l + plot_w, y1 = y, y2 = y,
                           stroke = if (v == 0) ink$axis else ink$grid, `stroke-width` = 1),
      htmltools::tags$text(x = pad$l - 8, y = y + 4, `text-anchor` = "end",
                           class = "cad-chart-tick", fill = ink$muted, y_fmt(v))
    )
  })

  tick_every <- max(1L, ceiling(n / max_ticks))
  ticks <- lapply(seq(1L, n, by = tick_every), function(i) {
    htmltools::tags$text(x = xs[i], y = height - 10, `text-anchor` = "middle",
                         class = "cad-chart-tick", fill = ink$muted, x_labels[[i]]$short)
  })

  # --- marks ---
  marks <- lapply(seq_along(series), function(k) {
    s <- series[[k]]
    ys <- y_of(s$values)
    htmltools::tagList(
      if (area) {
        htmltools::tags$path(
          d = paste0(svg_path(xs, ys), sprintf(" L %.2f %.2f L %.2f %.2f Z",
                                               xs[n], y_of(0), xs[1], y_of(0))),
          fill = s$colour, `fill-opacity` = 0.14, stroke = "none")
      },
      htmltools::tags$path(d = svg_path(xs, ys), fill = "none", stroke = s$colour,
                           `stroke-width` = 2, `stroke-linejoin` = "round",
                           `stroke-linecap` = "round"),
      # The current period gets a marker and, with room on the right, a direct
      # label, so identity never rests on the legend alone.
      htmltools::tags$circle(cx = xs[n], cy = ys[n], r = 4.5, fill = s$colour,
                             stroke = ink$surface, `stroke-width` = 2),
      if (label_direct) {
        htmltools::tagList(
          # A leader line keeps the label attached to its series once the
          # nudge above has moved it off the line's own end point.
          if (abs(label_y[k] - ys[n]) > 1) {
            htmltools::tags$line(x1 = xs[n] + 4, y1 = ys[n], x2 = xs[n] + 9,
                                 y2 = label_y[k], stroke = s$colour,
                                 `stroke-width` = 1, `stroke-opacity` = 0.5)
          },
          htmltools::tags$text(x = xs[n] + 11, y = label_y[k] + 4,
                               class = "cad-chart-label", fill = s$colour, s$name)
        )
      }
    )
  })

  dots <- lapply(seq_along(series), function(k) {
    htmltools::tags$circle(class = "cad-cross-dot", `data-series` = k - 1L, r = 4.5,
                           cx = -99, cy = -99, fill = series[[k]]$colour,
                           stroke = ink$surface, `stroke-width` = 2)
  })

  geometry <- list(
    xs = round(xs, 2),
    ys = lapply(series, function(s) round(y_of(s$values), 2)),
    rows = lapply(seq_len(n), function(i) list(
      label = x_labels[[i]]$long,
      values = vapply(series, function(s) value_fmt(s$values[i]), character(1), USE.NAMES = FALSE)
    )),
    series = lapply(series, function(s) list(name = s$name, colour = s$colour))
  )

  htmltools::div(
    class = "cad-chart",
    `data-cad-chart` = "1",
    `data-geometry` = as.character(jsonlite::toJSON(geometry, auto_unbox = TRUE)),
    `data-view-w` = CHART_W,
    htmltools::tags$svg(
      viewBox = sprintf("0 0 %d %d", CHART_W, height),
      role = "img", class = "cad-chart-svg",
      `aria-label` = sprintf("%s over %s",
                             paste(vapply(series, function(s) s$name, character(1)),
                                   collapse = " and "), pluralise(n, "period")),
      grid, ticks, marks,
      htmltools::tags$g(
        class = "cad-cross",
        htmltools::tags$line(class = "cad-cross-line", x1 = -99, x2 = -99,
                             y1 = pad$t, y2 = pad$t + plot_h, stroke = ink$axis,
                             `stroke-width` = 1),
        dots
      ),
      htmltools::tags$rect(class = "cad-chart-capture", x = pad$l, y = pad$t,
                           width = plot_w, height = plot_h, fill = "transparent")
    ),
    htmltools::div(class = "cad-chart-tip", `aria-hidden` = "true"),
    if (length(series) > 1) {
      htmltools::div(
        class = "cad-legend cad-chart-legend",
        lapply(series, function(s) {
          htmltools::div(class = "cad-legend-item",
                         htmltools::tags$span(class = "cad-dot", `aria-hidden` = "true",
                                              style = paste0("background:", s$colour, ";")),
                         htmltools::tags$span(s$name))
        })
      )
    },
    if (!is.null(y_title)) htmltools::div(class = "cad-caption", y_title)
  )
}

# --- sparkline --------------------------------------------------------------

# A 12-point trend in a table row or a stat tile: no axes, no labels, the
# current period marked. The figure beside it carries the number.
cad_sparkline <- function(values, colour = NULL, mode = "light", width = 104, height = 26,
                          label = NULL) {
  colour <- colour %||% accent_hue(mode)
  values <- as_num0(values)
  n <- length(values)
  if (!n) return(NULL)
  top <- max(values, 1)
  pad <- 3
  xs <- if (n == 1L) width / 2 else pad + (seq_len(n) - 1) * (width - 2 * pad) / (n - 1)
  ys <- (height - pad) - (height - 2 * pad) * (values / top)
  label <- label %||% sprintf("Trend over the last %s: %s to %s per period",
                              pluralise(n, "period"), fmt_int(values[1]), fmt_int(values[n]))
  htmltools::tags$svg(
    class = "cad-spark", width = width, height = height,
    viewBox = sprintf("0 0 %d %d", width, height), role = "img",
    `data-tip` = label, tabindex = "0", `aria-label` = label,
    htmltools::tags$path(
      d = paste0(svg_path(xs, ys), sprintf(" L %.2f %.2f L %.2f %.2f Z",
                                           xs[n], height - pad, xs[1], height - pad)),
      fill = colour, `fill-opacity` = 0.16, stroke = "none"),
    htmltools::tags$path(d = svg_path(xs, ys), fill = "none", stroke = colour,
                         `stroke-width` = 1.75, `stroke-linejoin` = "round",
                         `stroke-linecap` = "round"),
    htmltools::tags$circle(cx = xs[n], cy = ys[n], r = 2.5, fill = colour)
  )
}

# --- axis labels ------------------------------------------------------------

# Tooltip labels say what the bucket covers; axis ticks stay short.
chart_date_labels <- function(dates, bucket = "week") {
  lapply(seq_along(dates), function(i) {
    d <- dates[i]
    if (identical(bucket, "week")) {
      list(short = format(d, "%d %b"), long = sprintf("Week of %s", format(d, "%d %b %Y")))
    } else {
      list(short = format(d, "%d %b"), long = format(d, "%A %d %B %Y"))
    }
  })
}
