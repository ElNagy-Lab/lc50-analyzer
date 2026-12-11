# ---------------------------------------------------------------------------
# Treatment sheet module and control sheet module.
#
# Row identity: every treatment row has a stable ID that is not shown. The
# browser keeps the IDs aligned with the rows (www/app.js) and sends them as
# input <grid>_rowids together with every change, so sorting, filtering and
# validation messages always refer to the right observation.
# ---------------------------------------------------------------------------

VIEW_FILTERS <- c("All observations" = "all", "Rows with errors" = "errors",
                  "Rows with warnings" = "warnings", "0% mortality" = "zero",
                  "100% mortality" = "full")

mod_grid_ui <- function(id) {
  ns <- NS(id)
  hot_id <- ns("hot")
  js_hot <- sprintf("lc50Hot('%s')", hot_id)
  tagList(
    div(class = "lc-toolbar", role = "toolbar",
      div(class = "lc-tool-group",
        numericInput(ns("n_rows"), NULL, value = 5, min = 1, max = 500, step = 1, width = "72px"),
        actionButton(ns("add_rows"), "Add rows", class = "btn-tool",
                     title = "Append the number of empty rows written in the box"),
        actionButton(ns("dup_rows"), "Duplicate", class = "btn-tool",
                     title = "Duplicate the selected rows"),
        actionButton(ns("clear_rows"), "Clear", class = "btn-tool",
                     title = "Clear the contents of the selected rows"),
        actionButton(ns("del_rows"), "Delete", class = "btn-tool btn-tool-danger",
                     title = "Delete the selected rows")
      ),
      div(class = "lc-tool-group",
        tags$button(type = "button", class = "btn btn-tool", title = "Undo (Ctrl+Z)",
                    onclick = paste0(js_hot, ".undo()"), "Undo"),
        tags$button(type = "button", class = "btn btn-tool", title = "Redo (Ctrl+Y)",
                    onclick = paste0(js_hot, ".redo()"), "Redo"),
        tags$button(type = "button", class = "btn btn-tool", title = "Fill the selection down from its first row (Ctrl+D)",
                    onclick = sprintf("lc50FillDown(%s)", js_hot), "Fill down")
      ),
      div(class = "lc-tool-group",
        selectInput(ns("sort_col"), NULL, width = "195px", selectize = FALSE,
                    choices = c("Sort by concentration" = "concentration", "Sort by Total" = "total",
                                "Sort by Dead" = "dead", "Original entry order" = "row_id")),
        actionButton(ns("sort_asc"), "\u2191", class = "btn-tool", title = "Sort ascending"),
        actionButton(ns("sort_desc"), "\u2193", class = "btn-tool", title = "Sort descending")
      ),
      div(class = "lc-tool-group lc-tool-right",
        selectInput(ns("view_filter"), NULL, choices = VIEW_FILTERS, width = "195px", selectize = FALSE))
    ),
    uiOutput(ns("filter_note")),
    div(class = "lc-grid-wrap", rhandsontable::rHandsontableOutput(hot_id, height = "460px")),
    div(class = "lc-grid-hint",
        "Paste blocks from Excel or Google Sheets directly into the sheet; rows are added as needed. ",
        "Right-click for row actions. Alive and Mortality (%) are calculated and cannot be edited.")
  )
}

mod_grid_server <- function(id, state, msgs, refresh) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    table <- "treatment"
    token <- reactiveVal(0)
    view_ids <- reactiveVal(character())
    local_refresh <- reactiveVal(0)
    current_keys <- reactiveVal(character())
    current_filter <- reactiveVal("all")

    filter_value <- reactive(input$view_filter %||% "all")

    view_rows <- function(st, m, f) {
      df <- st$treatments
      if (f == "all") return(df)
      d <- derive_rows(df, table)
      keep <- switch(f,
        errors   = df$row_id %in% rows_with(m, table, c("error", "incomplete")),
        warnings = df$row_id %in% rows_with(m, table, "warning"),
        zero     = !is.na(d$mortality) & d$mortality == 0,
        full     = !is.na(d$mortality) & d$mortality == 100,
        rep(TRUE, nrow(df)))
      df[keep, , drop = FALSE]
    }

    output$filter_note <- renderUI({
      f <- filter_value()
      if (f == "all") return(NULL)
      div(class = "lc-filter-note",
          sprintf("Showing %s only. Hidden rows are kept unchanged and are included in exports and analysis.",
                  tolower(names(VIEW_FILTERS)[VIEW_FILTERS == f])))
    })

    output$hot <- rhandsontable::renderRHandsontable({
      refresh(); local_refresh(); f <- filter_value()
      st <- isolate(state()); m <- isolate(msgs())
      keys <- grid_keys(table, show_unit = any(!is_blank(st$treatments$unit)))
      v <- view_rows(st, m, f)
      tk <- isolate(token()) + 1
      token(tk); view_ids(v$row_id); current_keys(keys); current_filter(f)
      build_grid(v, keys, table, grid_flags(m, table), tk)
    })

    # Edits coming back from the widget (data + hidden row IDs).
    observeEvent(input$hot, {
      p <- input$hot
      tk <- p$params$lc50$token
      if (is.null(tk) || !identical(as.numeric(tk), as.numeric(token()))) return()
      ri <- isolate(input$hot_rowids)
      if (is.null(ri) || !identical(as.numeric(ri$token), as.numeric(token()))) return()
      keys <- current_keys()
      edited <- grid_payload_to_df(p$data, keys)
      ids <- as.character(unlist(lapply(ri$ids, function(v) if (is.null(v)) "" else v)))
      if (length(ids) != nrow(edited)) {             # should not happen; never drop edits silently
        length(ids) <- nrow(edited); ids[is.na(ids)] <- ""
        ids[duplicated(ids) & nzchar(ids)] <- ""
      }
      edited$row_id <- ids
      st <- state()
      editable <- intersect(setdiff(keys, READONLY_KEYS), names(st$treatments))
      res <- merge_view_edits(st$treatments, view_ids(), edited, editable,
                              full_view = current_filter() == "all", "T", st$next_id$T)
      view_ids(res$view_ids)
      if (identical(res$master, st$treatments)) return()
      st$treatments <- res$master
      st$next_id$T <- res$next_id
      st$options$strict <- FALSE
      if (length(res$deleted))
        st <- log_action(st, "Deleted treatment row(s)", paste(res$deleted, collapse = ", "))
      state(st)
    }, ignoreInit = TRUE)

    # Push validation highlighting without reloading the grid.
    observe({
      session$sendCustomMessage("lc50-flags", list(id = ns("hot"), flags = grid_flags(msgs(), table)))
    })

    selected <- reactive(input$hot_selids %||% character())
    need_selection <- function() {
      if (!length(selected())) {
        showNotification("Select one or more rows in the sheet first.", type = "warning", duration = 3)
        return(FALSE)
      }
      TRUE
    }
    reload <- function() local_refresh(local_refresh() + 1)

    observeEvent(input$add_rows, {
      n <- suppressWarnings(as.integer(input$n_rows))
      if (is.na(n) || n < 1 || n > 500) {
        showNotification("Enter a number of rows between 1 and 500.", type = "warning", duration = 3)
        return()
      }
      st <- state()
      add <- empty_treatments(n)
      add$row_id <- make_ids("T", st$next_id$T, n)
      st$next_id$T <- st$next_id$T + n
      st$treatments <- rbind(st$treatments, add)
      state(st); reload()
    })
    observeEvent(input$dup_rows, {
      if (!need_selection()) return()
      st <- state()
      r <- duplicate_rows(st$treatments, selected(), "T", st$next_id$T)
      st$treatments <- r$df; st$next_id$T <- r$next_id
      state(log_action(st, "Duplicated treatment row(s)", paste(selected(), collapse = ", "))); reload()
    })
    observeEvent(input$clear_rows, {
      if (!need_selection()) return()
      st <- state()
      st$treatments <- clear_rows(st$treatments, selected(), TREAT_DATA_COLS)
      state(st); reload()
    })
    observeEvent(input$del_rows, {
      if (!need_selection()) return()
      showModal(modalDialog(
        title = "Delete rows",
        sprintf("Delete %d selected row(s)?", length(selected())),
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("del_confirm"), "Delete rows", class = "btn-danger")),
        easyClose = TRUE))
    })
    observeEvent(input$del_confirm, {
      removeModal()
      st <- state()
      st$treatments <- delete_rows(st$treatments, selected())
      state(log_action(st, "Deleted treatment row(s)", paste(selected(), collapse = ", "))); reload()
    })
    do_sort <- function(decreasing) {
      st <- state()
      col <- input$sort_col
      st$treatments <- if (col == "row_id") {
        df <- st$treatments
        num <- suppressWarnings(as.integer(sub("^[A-Z]", "", df$row_id)))
        df[order(is.na(num), if (decreasing) -num else num, df$row_id), , drop = FALSE]
      } else sort_raw(st$treatments, col, decreasing)
      rownames(st$treatments) <- NULL
      state(log_action(st, "Sorted treatment rows",
                       sprintf("%s, %s (row order only)", col, if (decreasing) "descending" else "ascending")))
      reload()
    }
    observeEvent(input$sort_asc, do_sort(FALSE))
    observeEvent(input$sort_desc, do_sort(TRUE))

    list(
      view_ids = view_ids,
      filter = filter_value,
      set_filter = function(f) updateSelectInput(session, "view_filter", selected = f),
      select = function(row_id, column = "") {
        session$sendCustomMessage("lc50-select", list(id = ns("hot"), row_id = row_id, column = column))
      }
    )
  })
}

# ---------------------------------------------------------------------------
# Control sheet: exactly one row. The user enters Total Exposed and Dead.
# ---------------------------------------------------------------------------
mod_control_grid_ui <- function(id) {
  ns <- NS(id)
  div(class = "lc-control-sheet",
      div(class = "lc-grid-wrap", rhandsontable::rHandsontableOutput(ns("hot"), height = "auto")),
      div(class = "lc-grid-hint", "Enter the number exposed and the number dead in the control."))
}

mod_control_grid_server <- function(id, state, msgs, refresh) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    token <- reactiveVal(0)
    current_keys <- reactiveVal(character())

    output$hot <- rhandsontable::renderRHandsontable({
      refresh()
      st <- isolate(state()); m <- isolate(msgs())
      keys <- grid_keys("control")
      ctrl <- non_blank(st$controls, "control")
      ctrl <- if (nrow(ctrl)) renumber_controls(ctrl[1, , drop = FALSE]) else ctrl
      tk <- isolate(token()) + 1
      token(tk); current_keys(keys)
      build_grid(ctrl, keys, "control", grid_flags(m, "control"), tk, height = 64, max_rows = 1)
    })

    observeEvent(input$hot, {
      p <- input$hot
      tk <- p$params$lc50$token
      if (is.null(tk) || !identical(as.numeric(tk), as.numeric(token()))) return()
      edited <- grid_payload_to_df(p$data, current_keys())
      st <- state()
      new <- conform_raw(edited[seq_len(min(1, nrow(edited))), , drop = FALSE], CONTROL_RAW_COLS)
      if (nrow(new) && nrow(st$controls)) new$notes[1] <- st$controls$notes[1]
      new <- renumber_controls(new[!row_is_blank(new, CTRL_DATA_COLS), , drop = FALSE])
      if (identical(new, renumber_controls(non_blank(st$controls, "control")))) return()
      st$controls <- new
      st$options$strict <- FALSE
      state(st)
    }, ignoreInit = TRUE)

    observe({
      session$sendCustomMessage("lc50-flags", list(id = ns("hot"), flags = grid_flags(msgs(), "control")))
    })

    list(select = function(row_id = "C0001", column = "total")
      session$sendCustomMessage("lc50-select", list(id = ns("hot"), row_id = "C0001", column = column)))
  })
}
