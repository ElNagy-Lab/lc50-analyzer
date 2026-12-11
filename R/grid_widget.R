# ---------------------------------------------------------------------------
# Spreadsheet widget (rhandsontable / Handsontable 6.2.2).
#
# Design notes
#  * All editable cells are text so that invalid input (e.g. "1,5") is kept as
#    typed and reported, instead of being rejected or coerced by the widget.
#  * Column 0 is a read-only, stable row ID. IDs are created client-side in a
#    beforeChange hook (www/app.js) so a row keeps its identity even before
#    the server sees it.
#  * Alive / Mortality (%) are display-only columns computed by the cell
#    renderer from the same row; they are never stored in the raw table.
#  * Validation flags are pushed from the server with a custom message and
#    applied by the renderer, so highlighting updates without reloading the
#    grid (which would reset the cursor and the undo history).
# ---------------------------------------------------------------------------

grid_keys <- function(table, mode = "grouped", show_unit = FALSE) {
  if (table == "treatment") {
    k <- c("concentration", "total", "dead", "alive", "mortality", "notes")
    if (show_unit) k <- c(k, "unit")
  } else {
    k <- c("control_label", "total", "dead", "alive", "mortality")
  }
  k
}

DERIVED_KEYS <- c("alive", "mortality")
READONLY_KEYS <- c("row_id", "control_label", DERIVED_KEYS)

grid_tooltips <- c(
  row_id = "Stable row identifier. It follows the observation through sorting, filtering and export.",
  concentration = "Numeric test concentration in the experiment unit. 0 is reserved for controls.",
  replicate_id = "Identifier of the replicate within this concentration (e.g. R1).",
  total = "Number of individuals exposed (positive whole number).",
  dead = "Number dead (whole number from 0 to Total Exposed).",
  alive = "Calculated: Total Exposed \u2212 Dead. Not editable.",
  mortality = "Calculated: 100 \u00d7 Dead / Total Exposed. Not editable.",
  exp_unit = "Independent experimental unit (dish, vial, beaker). Organisms within a unit are not independent replicates.",
  notes = "Free-text observation notes.",
  unit = "Unit recorded in an imported file. Must match the experiment unit; units are never converted.",
  control_label = "The single control group (fixed)."
)

build_grid <- function(view_df, keys, table, flags, token, height = 440, max_rows = NULL) {
  ids <- if ("row_id" %in% names(view_df)) as.character(view_df$row_id) else character()
  df <- view_df
  for (k in keys) if (!k %in% names(df)) df[[k]] <- rep("", nrow(df))
  df <- df[, keys, drop = FALSE]
  if (nrow(df) == 0)                      # Handsontable needs one row to show columns
    df <- as.data.frame(setNames(as.list(rep("", length(keys))), keys), stringsAsFactors = FALSE)
  for (k in intersect(DERIVED_KEYS, keys)) df[[k]] <- rep("", nrow(df))
  if ("control_label" %in% keys) df$control_label <- rep("Control", nrow(df))
  rownames(df) <- NULL
  idx <- function(k) { i <- match(k, keys); if (is.na(i)) -1L else i - 1L }
  headers <- unname(COL_LABELS[keys])

  hot <- rhandsontable::rhandsontable(
    df, colHeaders = headers, height = height, stretchH = "all",
    useTypes = FALSE, selectCallback = FALSE, overflow = "hidden",
    lc50 = list(keys = keys, table = table, flags = flags, token = token, ids = I(ids),
                idx = list(total = idx("total"), dead = idx("dead")))
  )
  renderer <- htmlwidgets::JS(
    "function(instance, td, row, col, prop, value, cp) { return lc50Renderer.apply(this, arguments); }")
  for (k in keys) {
    ro <- k %in% READONLY_KEYS
    hot <- rhandsontable::hot_col(hot, COL_LABELS[[k]], readOnly = ro, renderer = renderer,
                                  type = "text")
  }
  x <- hot$x
  x$rowHeaders <- TRUE                    # visible row numbers that follow inserts/deletes
  x$colWidths <- unname(vapply(keys, function(k) switch(k, notes = 240,
    concentration = 120, control_label = 110, replicate_id = 105, exp_unit = 140,
    mortality = 110, 100), numeric(1)))
  x$manualColumnResize <- TRUE
  x$minSpareRows <- 0                     # no automatic extra row
  x$maxRows <- if (is.null(max_rows)) 100000L else max_rows   # always explicit: updateSettings keeps old values
  x$fillHandle <- list(direction = "vertical", autoInsertRow = TRUE)
  x$outsideClickDeselects <- FALSE
  x$enterMoves <- list(row = 1, col = 0)
  x$tabMoves <- list(row = 0, col = 1)
  x$autoWrapRow <- TRUE
  x$undo <- TRUE
  x$copyPaste <- TRUE
  x$contextMenu <- if (table == "control") list(items = list(
    undo = list(name = "Undo"), redo = list(name = "Redo"), sep1 = "---------",
    copy = list(name = "Copy"),
    lc_clear = list(name = "Clear cells",
                    callback = htmlwidgets::JS("function(){ lc50ClearCells(this); }"))
  )) else list(items = list(
    row_above = list(name = "Insert row above"),
    row_below = list(name = "Insert row below"),
    sep1 = "---------",
    lc_dup = list(name = "Duplicate selected rows",
                  callback = htmlwidgets::JS("function(){ lc50DuplicateRows(this); }")),
    lc_fill = list(name = "Fill down (Ctrl+D)",
                   callback = htmlwidgets::JS("function(){ lc50FillDown(this); }")),
    lc_clear = list(name = "Clear cells",
                    callback = htmlwidgets::JS("function(){ lc50ClearCells(this); }")),
    lc_clear_row = list(name = "Clear row contents",
                        callback = htmlwidgets::JS("function(){ lc50ClearRows(this); }")),
    sep2 = "---------",
    remove_row = list(name = "Delete row(s)"),
    sep3 = "---------",
    undo = list(name = "Undo"),
    redo = list(name = "Redo"),
    sep4 = "---------",
    copy = list(name = "Copy"),
    cut = list(name = "Cut")
  ))
  # Column header tooltips
  x$afterGetColHeader <- htmlwidgets::JS(sprintf(
    "function(col, th){ var t=%s; if(col>=0 && t[col]) th.title=t[col]; }",
    jsonlite::toJSON(unname(grid_tooltips[keys]))))
  hot$x <- x
  htmlwidgets::onRender(hot, "function(el, x){ lc50AttachGrid(el, this.hot); }")
}
