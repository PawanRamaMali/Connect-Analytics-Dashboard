# ---------------------------------------------------------------------------
# Connect Analytics Dashboard - tables
#
# Every table filters itself. There is no filter panel: the row of boxes under
# the header is where a question gets narrowed, which keeps the narrowing
# attached to the table it applies to instead of hiding it somewhere else and
# leaving every other number on the page quietly re-scoped.
#
# cad_table() is the one place the table behaviour is set, so a column filter,
# a page size and an empty-result message read the same wherever they appear.
# ---------------------------------------------------------------------------

CAD_PAGE_SIZES <- c(10L, 25L, 50L, 100L, 250L)

cad_table <- function(data, ..., page_size = 15L, filterable = TRUE,
                      searchable = TRUE, pagination = TRUE, wrap = FALSE,
                      empty = "Nothing to show.") {
  if (is.null(data) || !is.data.frame(data) || !ncol(data) || !nrow(data)) {
    return(reactable::reactable(data.frame(Message = empty),
                                compact = TRUE, borderless = TRUE))
  }
  reactable::reactable(
    data,
    ...,
    filterable = filterable,
    searchable = searchable,
    pagination = pagination,
    highlight = TRUE,
    compact = TRUE,
    borderless = TRUE,
    resizable = TRUE,
    # Rows stay one line deep by default so a long URL cannot push a table to
    # three times its height; a caller that needs the whole cell says so.
    wrap = wrap,
    defaultPageSize = page_size,
    showPageSizeOptions = TRUE,
    pageSizeOptions = CAD_PAGE_SIZES,
    paginationType = "jump",
    language = reactable::reactableLang(
      searchPlaceholder = "Search every column",
      searchLabel = "Search this table",
      filterPlaceholder = "filter",
      filterLabel = "Filter {name}",
      noData = "No rows match these filters",
      pageSizeOptions = "Show {rows}"
    )
  )
}

# The Status column carries the pipeline rank rather than the name, so that it
# sorts Migrated -> Not decided instead of alphabetically. The rank is also
# what a filter would see, so the filter is taught to read the name behind it;
# without this, typing "retire" into the Status box would match nothing at all.
cad_status_filter <- function() {
  reactable::JS(sprintf(
    "function(rows, columnId, filterValue) {
       var levels = %s;
       var needle = String(filterValue).toLowerCase();
       return rows.filter(function(row) {
         var name = levels[row.values[columnId] - 1] || '';
         return name.toLowerCase().indexOf(needle) > -1;
       });
     }",
    jsonlite::toJSON(STATUS_LEVELS)))
}

cad_status_column <- function(statuses, mode = "light", width = 134) {
  reactable::colDef(
    name = "Status", width = width, align = "left",
    cell = function(value, index) cad_status_pill(statuses[index], mode),
    filterMethod = cad_status_filter()
  )
}

# A numeric column reads as a range, not as text: "25" should not match 125.
cad_number_filter <- function() {
  reactable::JS(
    "function(rows, columnId, filterValue) {
       var raw = String(filterValue).trim();
       var m = raw.match(/^(>=|<=|>|<|=)?\\s*(-?[0-9.]+)$/);
       if (!m) return rows;
       var op = m[1] || '>=';
       var n = parseFloat(m[2]);
       if (isNaN(n)) return rows;
       return rows.filter(function(row) {
         var v = parseFloat(row.values[columnId]);
         if (isNaN(v)) return false;
         if (op === '>') return v > n;
         if (op === '<') return v < n;
         if (op === '<=') return v <= n;
         if (op === '=') return v === n;
         return v >= n;
       });
     }")
}
