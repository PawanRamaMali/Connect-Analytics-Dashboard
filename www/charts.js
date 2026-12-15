/* ---------------------------------------------------------------------------
   Connect Analytics Dashboard - chart hover layer

   The SVG itself is drawn in R. This file does one job: turn a static line
   chart into one you can read values off, by tracking the pointer across the
   plot, snapping a crosshair to the nearest period and showing a tooltip with
   every series' value for that period.

   Geometry comes from the data-geometry attribute the R side writes, so this
   file never needs to know what the chart is about.
   --------------------------------------------------------------------------- */
(function () {
  "use strict";

  var ATTR = "data-cad-chart";

  function parseGeometry(el) {
    try {
      return JSON.parse(el.getAttribute("data-geometry"));
    } catch (e) {
      return null;
    }
  }

  // Values can arrive as a bare scalar when a series has a single point,
  // because R's JSON writer unboxes length-one vectors.
  function toArray(v) {
    if (v === null || v === undefined) return [];
    return Array.isArray(v) ? v : [v];
  }

  function nearestIndex(xs, x) {
    var best = 0;
    var bestDist = Infinity;
    for (var i = 0; i < xs.length; i++) {
      var d = Math.abs(xs[i] - x);
      if (d < bestDist) {
        bestDist = d;
        best = i;
      }
    }
    return best;
  }

  function buildTip(geometry, index) {
    var row = toArray(geometry.rows)[index];
    if (!row) return "";
    var series = toArray(geometry.series);
    var values = toArray(row.values);
    var html = '<div class="cad-chart-tip-title">' + escapeHtml(row.label) + "</div>";
    for (var i = 0; i < series.length; i++) {
      html +=
        '<div class="cad-chart-tip-row">' +
        '<span class="cad-dot" style="background:' + escapeHtml(series[i].colour) + '"></span>' +
        '<span class="cad-chart-tip-name">' + escapeHtml(series[i].name) + "</span>" +
        '<span class="cad-chart-tip-value">' + escapeHtml(values[i] || "--") + "</span>" +
        "</div>";
    }
    return html;
  }

  function escapeHtml(s) {
    return String(s === null || s === undefined ? "" : s).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }

  function activate(root, index) {
    var geometry = root.__cadGeometry;
    if (!geometry) return;
    var xs = toArray(geometry.xs);
    var ys = toArray(geometry.ys).map(toArray);
    var svg = root.querySelector(".cad-chart-svg");
    var line = root.querySelector(".cad-cross-line");
    var dots = root.querySelectorAll(".cad-cross-dot");
    var tip = root.querySelector(".cad-chart-tip");
    if (!svg || !line || !tip) return;

    var x = xs[index];
    line.setAttribute("x1", x);
    line.setAttribute("x2", x);
    for (var i = 0; i < dots.length; i++) {
      var seriesY = ys[i] || [];
      dots[i].setAttribute("cx", x);
      dots[i].setAttribute("cy", seriesY[index] === undefined ? -99 : seriesY[index]);
    }
    root.classList.add("is-hovering");

    tip.innerHTML = buildTip(geometry, index);
    // The SVG scales to the container, so translate user units into pixels
    // before positioning the HTML tooltip over it.
    var viewW = parseFloat(root.getAttribute("data-view-w")) || 760;
    var rect = svg.getBoundingClientRect();
    var scale = rect.width / viewW;
    var left = x * scale;
    tip.style.left = left + "px";
    tip.classList.toggle("is-right", left > rect.width * 0.62);
  }

  function deactivate(root) {
    root.classList.remove("is-hovering");
  }

  function wire(root) {
    if (root.__cadWired) return;
    root.__cadWired = true;
    var geometry = parseGeometry(root);
    if (!geometry) return;
    root.__cadGeometry = geometry;

    var svg = root.querySelector(".cad-chart-svg");
    if (!svg) return;
    var viewW = parseFloat(root.getAttribute("data-view-w")) || 760;

    function indexFromEvent(ev) {
      var rect = svg.getBoundingClientRect();
      if (!rect.width) return 0;
      var userX = ((ev.clientX - rect.left) / rect.width) * viewW;
      return nearestIndex(toArray(geometry.xs), userX);
    }

    svg.addEventListener("pointermove", function (ev) {
      activate(root, indexFromEvent(ev));
    });
    svg.addEventListener("pointerdown", function (ev) {
      activate(root, indexFromEvent(ev));
    });
    svg.addEventListener("pointerleave", function () {
      deactivate(root);
    });

    // Keyboard readers get the same values: focus the chart and step through
    // the periods with the arrow keys.
    svg.setAttribute("tabindex", "0");
    var cursor = toArray(geometry.xs).length - 1;
    svg.addEventListener("keydown", function (ev) {
      var len = toArray(geometry.xs).length;
      if (ev.key === "ArrowRight") cursor = Math.min(len - 1, cursor + 1);
      else if (ev.key === "ArrowLeft") cursor = Math.max(0, cursor - 1);
      else if (ev.key === "Home") cursor = 0;
      else if (ev.key === "End") cursor = len - 1;
      else if (ev.key === "Escape") {
        deactivate(root);
        return;
      } else return;
      ev.preventDefault();
      activate(root, cursor);
    });
    svg.addEventListener("blur", function () {
      deactivate(root);
    });
  }

  function wireAll(scope) {
    var nodes = (scope || document).querySelectorAll("[" + ATTR + "]");
    for (var i = 0; i < nodes.length; i++) wire(nodes[i]);
  }

  // Charts arrive whenever Shiny re-renders a panel, so watch for them rather
  // than wiring once at load.
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", function () {
      wireAll(document);
    });
  } else {
    wireAll(document);
  }

  var observer = new MutationObserver(function (mutations) {
    for (var i = 0; i < mutations.length; i++) {
      var added = mutations[i].addedNodes;
      for (var j = 0; j < added.length; j++) {
        var node = added[j];
        if (node.nodeType !== 1) continue;
        if (node.hasAttribute && node.hasAttribute(ATTR)) wire(node);
        if (node.querySelectorAll) wireAll(node);
      }
    }
  });
  observer.observe(document.documentElement, { childList: true, subtree: true });
})();
