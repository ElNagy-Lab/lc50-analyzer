# LC50/LD50 Analyzer - data entry, validation and control management.
# Run with:  shiny::runApp()   (from this directory)
library(shiny)
library(bslib)
library(ggplot2)
library(drc)

for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f, local = TRUE)

theme <- bs_theme(
  version = 5,
  bg = "#FFFFFF", fg = "#1C2733",
  primary = "#1F5F8B", secondary = "#5B6B7A",
  success = "#1D7A55", warning = "#A35F00", danger = "#B3261E", info = "#2B5FAD",
  base_font = font_collection(font_google("IBM Plex Sans", local = FALSE), "system-ui", "sans-serif"),
  font_scale = 0.92,
  "border-radius" = "4px"
)

header_ui <- div(class = "lc-header",
  div(class = "lc-brand",
    span(class = "lc-mark", "LC", tags$sub("50")),
    div(div(class = "lc-title", APP_NAME), uiOutput("header_meta", inline = TRUE))),
  uiOutput("status_pill", inline = TRUE),
  div(class = "lc-header-actions",
    actionButton("new_dataset", "New dataset", class = "btn-head"),
    downloadButton("io-save_session", "Save session", class = "btn-head", icon = NULL),
    actionButton("import", "Import", class = "btn-head"),
    actionButton("export", "Export", class = "btn-head"),
    actionButton("open_examples", "Examples", class = "btn-head"),
    actionButton("open_guide", "User guide", class = "btn-head")
  )
)

sidebar_ui <- sidebar(
  width = 330, open = "desktop", class = "lc-sidebar",
  accordion(
    id = "setup_acc", open = c("Experiment setup", "Control rule"), multiple = TRUE,
    accordion_panel("Experiment setup", mod_setup_ui("setup")),
    accordion_panel("Control rule",
      div(class = "lc-help lc-rule",
          tags$p("One control is required. Its mortality decides the correction automatically:"),
          tags$ul(tags$li(sprintf("\u2264 %g%%: no correction", CONTROL_RULE$no_correction_max)),
                  tags$li(sprintf("%g\u2013%g%%: Abbott correction is applied", CONTROL_RULE$no_correction_max, CONTROL_RULE$max_accept)),
                  tags$li(sprintf("> %g%%: the data are invalid and cannot be analysed", CONTROL_RULE$max_accept)))))
  )
)

main_tabs <- navset_card_tab(
  id = "main_tabs",
  nav_panel("Treatments", value = "treatments",
    div(class = "lc-control-block",
      div(class = "lc-control-head", h6("Control"), uiOutput("control_status_line", inline = TRUE)),
      mod_control_grid_ui("ctrlgrid")),
    h6(class = "lc-sub lc-sub-tight", "Treatments"),
    div(class = "lc-sheet-head",
      uiOutput("sheet_caption"),
      actionButton("paste_block", "Paste block\u2026", class = "btn-tool",
                   title = "Paste a large block with a preview and column mapping"),
      uiOutput("zero_fix", inline = TRUE)),
    mod_grid_ui("treat")),
  nav_panel("Log", value = "log", DT::DTOutput("log_table"))
)

ui <- page_fillable(
  theme = theme, padding = 0, gap = 0,
  title = APP_NAME,
  tags$head(tags$link(rel = "stylesheet", href = "app.css"),
            tags$script(src = "app.js")),
  header_ui,
  navset_underline(id = "top_nav", selected = "data",
    nav_panel("Data entry", value = "data",
      layout_sidebar(
        sidebar = sidebar_ui, fillable = FALSE, class = "lc-body",
        mod_dashboard_ui("val"),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(8, 4), xxl = c(9, 3)),
          main_tabs,
          card(class = "lc-msg-card", full_screen = TRUE,
               card_header("Validation messages"),
               card_body(mod_messages_ui("val")))
        )
      )),
    nav_panel("Standard analysis (Probit / Logit)", value = "standard",
      layout_sidebar(
        sidebar = sidebar(width = 320, class = "lc-sidebar", title = "Analysis settings",
                          mod_analysis_sidebar_ui("std")),
        fillable = FALSE, class = "lc-body",
        mod_analysis_main_ui("std"))),
    nav_panel("Advanced analysis (drc)", value = "advanced",
      layout_sidebar(
        sidebar = sidebar(width = 320, class = "lc-sidebar", title = "Advanced settings",
                          mod_advanced_sidebar_ui("adv")),
        fillable = FALSE, class = "lc-body",
        mod_advanced_main_ui("adv")))
  )
)

server <- function(input, output, session) {
  state <- reactiveVal(new_state())
  refresh <- reactiveVal(0)
  bump <- function() refresh(isolate(refresh()) + 1)

  msgs <- debounce(reactive(validate_dataset(state())), 250)
  ready <- reactive(readiness(state(), msgs()))
  cs <- reactive(concentration_summary(state()$treatments))
  range <- reactive(range_status(cs()))

  mod_setup_server("setup", state, refresh)
  ctrl_summary <- reactive(control_summary(state()$controls))
  ctrl_status <- reactive(control_status(CONTROL_RULE, ctrl_summary()))
  treat_grid <- mod_grid_server("treat", state, msgs, refresh)
  ctrl_grid <- mod_control_grid_server("ctrlgrid", state, msgs, refresh)
  goto <- mod_validation_server("val", state, msgs, ready, range, ctrl_status)
  io <- mod_io_server("io", state, msgs, bump, treat_grid$view_ids)
  std_result <- mod_analysis_server("std", state, msgs, ready)
  adv_result <- mod_advanced_server("adv", state, msgs, ready)

  # ---- Header -----------------------------------------------------------------
  output$header_meta <- renderUI({
    st <- state(); m <- st$meta
    unit <- if (identical(m$conc_unit, "Other")) m$conc_unit_other else m$conc_unit
    span(class = "lc-sub-title",
         paste(c(if (nzchar(m$experiment_name)) m$experiment_name else "Untitled experiment",
                 m$endpoint, unit), collapse = " | "))
  })
  output$status_pill <- renderUI({
    r <- ready()
    detail <- switch(r$status,
      errors = paste0(sprintf("%d blocking", r$errors),
                      if (r$incomplete) sprintf(", %d incomplete", r$incomplete) else ""),
      editing = sprintf("%d incomplete row(s)", r$incomplete),
      warnings = sprintf("%d to review", r$warnings),
      ready = if (r$warnings) "warnings reviewed" else "",
      "")
    div(class = paste0("lc-status lc-status-", r$status), role = "status", `aria-live` = "polite",
        span(class = "lc-status-dot"), span(class = "lc-status-label", r$label),
        if (nzchar(detail)) span(class = "lc-status-detail", detail))
  })

  # ---- Header actions -----------------------------------------------------------
  observeEvent(input$new_dataset, showModal(modalDialog(
    title = "Start a new dataset",
    "This clears all observations, controls and settings. Save the session or export first if you need them.",
    footer = tagList(modalButton("Cancel"), actionButton("new_confirm", "Clear and start new", class = "btn-danger")))))
  observeEvent(input$new_confirm, { removeModal(); state(log_action(new_state(), "New dataset")); bump() })
  observeEvent(input$import, io$open_import())
  observeEvent(input$export, io$open_export())
  observeEvent(input$paste_block, io$open_paste())
  # ---- Examples dialog --------------------------------------------------------
  # Preview: a small table built with the dialog and shown directly under the
  # example (no server round trip), toggled by the Preview button.
  example_preview_html <- function(key) {
    d <- example_preview(key)
    tags$table(class = "lc-ex-pv-table", tags$thead(tags$tr(lapply(names(d), tags$th))),
               tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d[i, ], function(v) tags$td(as.character(v)))))))
  }
  example_item <- function(ex) div(class = "lc-ex-block", div(class = "lc-ex-item",
    div(class = "lc-ex-text",
        div(class = "lc-ex-title", ex$label, if (isTRUE(ex$synthetic)) span(class = "lc-badge", "Synthetic")),
        div(class = "lc-ex-desc", ex$description),
        if (nzchar(ex$detail %||% "")) div(class = "lc-ex-detail", ex$detail)),
    div(class = "lc-ex-actions",
        tags$button(type = "button", class = "btn btn-tool", id = paste0("preview-", ex$key), `aria-expanded` = "false",
                    onclick = sprintf("var e=document.getElementById('pv-%s'); var o=e.hidden; e.hidden=!o; this.setAttribute('aria-expanded', o); this.textContent = o ? 'Hide preview' : 'Preview';", ex$key),
                    "Preview"),
        tags$button(type = "button", class = "btn btn-primary btn-sm", id = paste0("load-", ex$key),
                    onclick = sprintf("Shiny.setInputValue('load_example', '%s', {priority: 'event'})", ex$key),
                    switch(ex$target, standard = "Load into Standard", advanced = "Load into Advanced", "Load into Data entry")))),
    div(id = paste0("pv-", ex$key), class = "lc-ex-pv", hidden = NA, example_preview_html(ex$key)))
  observeEvent(input$open_examples, {
    cat_ <- example_catalog()
    groups <- c("Standard Mode Examples", "Advanced Mode Examples", "Data Validation Example")
    showModal(modalDialog(title = "Examples", size = "xl", easyClose = TRUE,
      div(class = "lc-help", "The Standard and Advanced examples are simulated datasets for software validation and demonstration, ",
          "not experimental observations. Each was generated from the named model with a fixed seed; see examples/synthetic."),
      lapply(groups, function(g) tagList(h6(class = "lc-ex-group", g),
        lapply(Filter(function(e) e$group == g, cat_), example_item))),
      footer = modalButton("Close")))
  })

  observeEvent(input$open_guide, showModal(guide_dialog()))

  observeEvent(input$load_example, {
    ex <- find_example(input$load_example)
    state(load_example(input$load_example)); bump()
    removeModal()
    nav_select("top_nav", switch(ex$target, standard = "standard", advanced = "advanced", "data"))
    nav_select("main_tabs", "treatments")
  })

  # ---- Treatments sheet extras ----------------------------------------------------
  output$sheet_caption <- renderUI({
    st <- state()
    unit <- if (identical(st$meta$conc_unit, "Other")) st$meta$conc_unit_other else st$meta$conc_unit
    span(class = "lc-caption", sprintf("Concentrations in %s", unit))
  })
  output$zero_fix <- renderUI({
    m <- msgs()
    zero <- m$code == "control_in_treatments" & !is.na(m$concentration) & m$concentration == 0
    if (!any(zero)) return(NULL)
    actionButton("move_zero", sprintf("Move %d zero-concentration row(s) to controls\u2026", sum(zero)),
                 class = "btn-tool btn-tool-warn")
  })
  observeEvent(input$move_zero, showModal(modalDialog(
    title = "Move zero-concentration rows to controls",
    p("Concentration 0 is reserved for the control. These rows are moved unchanged to the control table."),
    footer = tagList(modalButton("Cancel"), actionButton("move_zero_go", "Move rows", class = "btn-primary")))))
  observeEvent(input$move_zero_go, {
    removeModal()
    state(move_zero_rows_to_controls(state())); bump()
  })

  output$control_status_line <- renderUI({
    cs <- ctrl_status()
    span(class = paste0("lc-control-status is-", cs$status), cs$label)
  })
  output$log_table <- DT::renderDT({
    lg <- state()$log; req(nrow(lg))
    DT::datatable(lg[rev(seq_len(nrow(lg))), ], rownames = FALSE, class = "compact",
                  options = list(dom = "tp", pageLength = 20))
  })

  # ---- Message navigation -----------------------------------------------------------
  observeEvent(goto(), {
    g <- goto()
    if (identical(g$table, "control")) {
      nav_select("main_tabs", "treatments")
      col <- strsplit(g$column %||% "", ",")[[1]][1]
      ctrl_grid$select(if (nzchar(g$row_id %||% "")) g$row_id else "C0001",
                       if (is.na(col) || !nzchar(col)) "total" else col)
      return()
    }
    nav_select("main_tabs", "treatments")
    row <- g$row_id %||% ""
    if (!nzchar(row) && !is.null(g$concentration) && !is.na(g$concentration)) {
      d <- derive_rows(state()$treatments, "treatment")
      hit <- d$row_id[!is.na(d$conc_num) & abs(d$conc_num - g$concentration) < 1e-12]
      row <- if (length(hit)) hit[1] else ""
    }
    if (!nzchar(row)) return()
    if (!row %in% treat_grid$view_ids()) treat_grid$set_filter("all")
    col <- strsplit(g$column %||% "", ",")[[1]][1]
    treat_grid$select(row, if (is.na(col)) "" else col)
  })
}

shinyApp(ui, server)
