# ---------------------------------------------------------------------------
# Import (CSV/XLSX with column mapping, workbook/session restore), pasted
# blocks with preview, and export (workbook, raw CSV, summary, report).
# ---------------------------------------------------------------------------

mod_io_server <- function(id, state, msgs, bump, visible_ids) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    src <- reactiveVal(NULL)       # list(data, text_typed, kind, path, name)

    mapping_ui <- function(df) {
      g <- guess_mapping(names(df))
      choices <- c("(not mapped)" = "", names(df))
      labels <- c(concentration = "Concentration",
                  total = "Total Exposed", dead = "Dead",
                  notes = "Notes", unit = "Unit (per row)", record_type = "Record type (treatment / control)")
      div(class = "lc-map-grid", lapply(IMPORT_FIELDS, function(f)
        selectInput(ns(paste0("map_", f)), labels[[f]], choices, selected = g[[f]])))
    }
    current_mapping <- reactive({
      setNames(lapply(IMPORT_FIELDS, function(f) input[[paste0("map_", f)]] %||% ""), IMPORT_FIELDS)
    })

    import_options <- function() tagList(
      radioButtons(ns("import_how"), "Add to current data?", inline = TRUE,
                   c("Replace current data" = "replace", "Append to current data" = "append")),
      checkboxInput(ns("zero_ctrl"), "Rows with concentration 0 are the control", FALSE),
      div(class = "lc-help", "Rows whose Record type is \u201ccontrol\u201d go to the control table. Only one control type is supported per dataset."))

    # ---- File import -----------------------------------------------------------
    open_import <- function() {
      src(NULL)
      showModal(modalDialog(
        title = "Import data", size = "l", easyClose = FALSE,
        fileInput(ns("file"), "CSV, XLSX, or a saved session (.rds)",
                  accept = c(".csv", ".xlsx", ".xls", ".rds")),
        uiOutput(ns("import_body")),
        footer = tagList(modalButton("Cancel"), uiOutput(ns("import_footer"), inline = TRUE))))
    }

    observeEvent(input$file, {
      f <- input$file
      path <- f$datapath; name <- f$name
      if (grepl("\\.rds$", name, ignore.case = TRUE)) { src(list(kind = "session", path = path, name = name)); return() }
      ext <- tolower(tools::file_ext(name))
      newpath <- paste0(path, ".", ext); file.copy(path, newpath, overwrite = TRUE)
      if (ext %in% c("xlsx", "xls") && is_lc50_workbook(newpath)) {
        src(list(kind = "workbook", path = newpath, name = name)); return()
      }
      tryCatch({
        sheets <- list_sheets(newpath)
        rs <- read_source(newpath, if (length(sheets)) sheets[1] else NULL)
        src(c(rs, list(kind = "table", path = newpath, name = name, sheets = sheets)))
      }, error = function(e) showNotification(paste("Could not read the file:", conditionMessage(e)), type = "error"))
    })

    observeEvent(input$sheet, {
      s <- src(); if (is.null(s) || s$kind != "table") return()
      rs <- read_source(s$path, input$sheet)
      s$data <- rs$data; s$text_typed <- rs$text_typed
      src(s)
    }, ignoreInit = TRUE)

    output$import_body <- renderUI({
      s <- src(); if (is.null(s)) return(NULL)
      if (s$kind == "session") return(p("Saved session detected. Loading it replaces the current dataset and settings."))
      if (s$kind == "workbook") return(tagList(
        p("This is a workbook exported by LC50/LD50 Analyzer."),
        radioButtons(ns("wb_how"), NULL, c("Restore the full session (data, controls, settings)" = "restore",
                                           "Import raw rows through the column mapping" = "map")),
        conditionalPanel(sprintf("input['%s'] == 'map'", ns("wb_how")),
                         div(class = "lc-help", "Choose a sheet such as treatments_raw after selecting this option.")),
        uiOutput(ns("wb_map"))))
      table_body(s)
    })
    table_body <- function(s) tagList(
      if (length(s$sheets) > 1) selectInput(ns("sheet"), "Sheet", s$sheets, selected = input$sheet %||% s$sheets[1]),
      p(class = "lc-help", sprintf("%d rows, %d columns in \u201c%s\u201d. Values are read as text; nothing is converted.",
                                   nrow(s$data), ncol(s$data), s$name)),
      div(class = "lc-preview", DT::DTOutput(ns("preview"))),
      h6("Map columns"), mapping_ui(s$data), uiOutput(ns("issues")), import_options())

    output$wb_map <- renderUI({
      s <- src(); req(s, s$kind == "workbook", identical(input$wb_how, "map"))
      sheets <- readxl::excel_sheets(s$path)
      rs <- read_source(s$path, "treatments_raw")
      s2 <- c(rs, list(kind = "table", path = s$path, name = s$name, sheets = sheets))
      src(s2)
      NULL
    })

    output$preview <- DT::renderDT({
      s <- src(); req(s, s$kind == "table")
      DT::datatable(utils::head(s$data, 8), options = list(dom = "t", scrollX = TRUE, ordering = FALSE),
                    rownames = FALSE, class = "compact")
    })
    output$issues <- renderUI({
      s <- src(); req(s, s$kind == "table")
      iss <- mapping_issues(s$data, current_mapping())
      tt <- names(s$text_typed)[s$text_typed]
      if (length(tt)) iss <- c(iss, sprintf("Column(s) %s contain numbers stored as text; affected rows will be flagged for confirmation.",
                                           paste(sprintf("\u201c%s\u201d", tt), collapse = ", ")))
      if (!length(iss)) return(div(class = "lc-ok-note", "Mapping looks consistent."))
      div(class = "lc-warn-note", tags$ul(lapply(iss, tags$li)))
    })
    output$import_footer <- renderUI({
      s <- src(); if (is.null(s)) return(NULL)
      lbl <- switch(s$kind, session = "Load session", workbook = if (identical(input$wb_how, "map")) "Import rows" else "Restore session", "Import rows")
      actionButton(ns("do_import"), lbl, class = "btn-primary")
    })

    commit_rows <- function(df, text_typed, label, replace = identical(input$import_how, "replace")) {
      st <- state()
      mp <- current_mapping()
      if (!nzchar(mp$concentration) && !nzchar(mp$total)) {
        showNotification("Map at least Concentration, Total Exposed and Dead.", type = "error"); return(FALSE)
      }
      if (replace) { st$treatments <- empty_treatments(); st$controls <- empty_controls(); st$text_flags <- character() }
      imp <- apply_mapping(df, mp, text_typed, st, isTRUE(input$zero_ctrl))
      if (length(imp$control_labels) > 1) {
        showNotification(sprintf(paste(
          "The data contain more than one control type (%s). This app uses a single control;",
          "keep only the control you want to use and import again. Nothing was imported."),
          paste(imp$control_raw_labels, collapse = ", ")), type = "error", duration = 10)
        return(FALSE)
      }
      if (isTRUE(imp$control_pool_failed)) {
        showNotification("The control rows contain invalid counts and could not be combined into one control. Fix them in the file and import again. Nothing was imported.",
                         type = "error", duration = 10)
        return(FALSE)
      }
      if (nrow(imp$controls) && !replace && nrow(non_blank(st$controls, "control"))) {
        showNotification("A control is already entered. Clear it, or choose \u201cReplace current data\u201d, before importing another control.",
                         type = "error", duration = 8)
        return(FALSE)
      }
      st$treatments <- rbind(st$treatments, imp$treatments)
      if (nrow(imp$controls)) st$controls <- imp$controls
      st$next_id <- imp$next_id
      st$text_flags <- unique(c(st$text_flags, imp$text_flag_ids))
      if (isTRUE(imp$control_pooled)) {
        st <- log_action(st, "Control records combined", imp$controls$notes[1])
        showNotification(paste("Several control rows were combined into the single control:", imp$controls$notes[1]),
                         duration = 8)
      }
      st$options$strict <- FALSE
      st <- log_action(st, label, sprintf("%s: %d treatment and %d control row(s); mapping %s",
        if (replace) "replaced" else "appended", nrow(imp$treatments), nrow(imp$controls),
        paste(sprintf("%s<-%s", names(mp), unlist(mp))[nzchar(unlist(mp))], collapse = "; ")))
      if (length(imp$units_found)) st <- log_action(st, "Units found in import", paste(imp$units_found, collapse = ", "))
      state(st); bump(); TRUE
    }

    observeEvent(input$do_import, {
      s <- src(); req(s)
      ok <- tryCatch({
        if (s$kind == "session") {
          st <- readRDS(s$path)
          if (!is.list(st) || is.null(st$treatments)) stop("not a session file")
          state(log_action(st, "Session loaded", s$name)); bump(); TRUE
        } else if (s$kind == "workbook" && !identical(input$wb_how, "map")) {
          state(restore_from_workbook(s$path)); bump(); TRUE
        } else commit_rows(s$data, s$text_typed, paste("Imported", s$name))
      }, error = function(e) { showNotification(paste("Import failed:", conditionMessage(e)), type = "error"); FALSE })
      if (isTRUE(ok)) { removeModal(); showNotification("Import complete. Validation updated.", duration = 3) }
    })

    # ---- Paste block ----------------------------------------------------------
    pasted <- reactiveVal(NULL)
    open_paste <- function() {
      pasted(NULL)
      showModal(modalDialog(
        title = "Paste a block of data", size = "l", easyClose = FALSE,
        p(class = "lc-help", "Copy cells in Excel or Google Sheets and paste them below. You can review the column assignment before anything is added."),
        textAreaInput(ns("paste_text"), NULL, rows = 7, width = "100%",
                      placeholder = "Concentration\tTotal\tDead\n0.5\t20\t1\n1\t20\t4"),
        checkboxInput(ns("paste_header"), "First line contains column names", TRUE),
        uiOutput(ns("paste_body")),
        footer = tagList(modalButton("Cancel"), actionButton(ns("do_paste"), "Add rows", class = "btn-primary"))))
    }
    observe({
      txt <- input$paste_text
      if (is.null(txt) || !nzchar(trimws(txt))) { pasted(NULL); return() }
      df <- parse_pasted_block(txt, isTRUE(input$paste_header))
      if (!isTRUE(input$paste_header)) {
        default <- c("concentration", "total", "dead", "notes")
        names(df)[seq_len(min(ncol(df), length(default)))] <- default[seq_len(min(ncol(df), length(default)))]
      }
      pasted(df)
    })
    output$paste_body <- renderUI({
      df <- pasted(); if (is.null(df)) return(NULL)
      tagList(p(class = "lc-help", sprintf("%d row(s), %d column(s) detected.", nrow(df), ncol(df))),
              div(class = "lc-preview", DT::DTOutput(ns("paste_preview"))),
              h6("Map columns"), mapping_ui(df), uiOutput(ns("paste_issues")),
              checkboxInput(ns("zero_ctrl"), "Rows with concentration 0 are the control", FALSE))
    })
    output$paste_preview <- DT::renderDT(DT::datatable(utils::head(req(pasted()), 8),
      options = list(dom = "t", scrollX = TRUE, ordering = FALSE), rownames = FALSE, class = "compact"))
    output$paste_issues <- renderUI({
      iss <- mapping_issues(req(pasted()), current_mapping())
      if (!length(iss)) div(class = "lc-ok-note", "Columns look consistent.")
      else div(class = "lc-warn-note", tags$ul(lapply(iss, tags$li)))
    })
    observeEvent(input$do_paste, {
      df <- pasted(); req(df)
      ok <- commit_rows(df, NULL, "Pasted block", replace = FALSE)
      if (isTRUE(ok)) { removeModal(); showNotification(sprintf("%d row(s) added.", nrow(df)), duration = 3) }
    })

    # ---- Export ------------------------------------------------------------------
    open_export <- function() {
      showModal(modalDialog(
        title = "Export data", easyClose = TRUE,
        radioButtons(ns("exp_fmt"), "What to export", c(
          "Complete workbook (.xlsx): raw data, controls, metadata, summaries, corrections, validation report" = "xlsx",
          "Raw observations (.csv): treatments and controls, re-importable" = "raw_csv",
          "Concentration summary (.csv, derived values)" = "summary_csv",
          "Validation report (.csv)" = "report_csv")),
        checkboxInput(ns("exp_visible"), "Only rows visible in the current sheet filter", FALSE),
        div(class = "lc-help", "By default every observation is exported, regardless of filters. Raw values are exported exactly as entered."),
        footer = tagList(modalButton("Close"), downloadButton(ns("download"), "Download", class = "btn-primary"))))
    }
    stamp <- function() {
      nm <- gsub("[^A-Za-z0-9_-]+", "_", state()$meta$experiment_name %||% "")
      paste0(if (nzchar(nm)) nm else "lc50_dataset", "_", format(Sys.time(), "%Y%m%d-%H%M"))
    }
    output$download <- downloadHandler(
      filename = function() paste0(stamp(), switch(input$exp_fmt, xlsx = ".xlsx", raw_csv = "_raw.csv",
                                                   summary_csv = "_summary.csv", report_csv = "_validation.csv")),
      content = function(file) {
        st <- state()
        vis <- if (isTRUE(input$exp_visible)) visible_ids() else NULL
        switch(input$exp_fmt,
          xlsx = write_workbook(export_sheets(st, msgs(), vis), file),
          raw_csv = export_raw_csv(st, file, vis),
          summary_csv = readr::write_csv(concentration_summary(st$treatments), file, na = ""),
          report_csv = readr::write_csv(msgs(), file, na = ""))
        st <- log_action(st, "Exported", sprintf("%s%s", input$exp_fmt, if (!is.null(vis)) " (filtered rows only)" else ""))
        state(st)
      })

    output$save_session <- downloadHandler(
      filename = function() paste0(stamp(), "_session.rds"),
      content = function(file) saveRDS(state(), file))

    list(open_import = open_import, open_paste = open_paste, open_export = open_export)
  })
}
