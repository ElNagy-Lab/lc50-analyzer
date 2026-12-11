# ---------------------------------------------------------------------------
# Standard analysis module (Probit / Logit). Statistics live in
# analysis_engine.R; this file is interface only. Models are fitted only when
# the user presses Run analysis.
# ---------------------------------------------------------------------------

mod_analysis_sidebar_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("ready_note")),
    radioButtons(ns("models"), "Models", c("Probit and Logit (compare)" = "both",
                                           "Probit only" = "probit", "Logit only" = "logit")),
    div(class = "lc-two",
      selectInput(ns("conf_level"), "Confidence level", c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99), selected = 0.95),
      numericInput(ns("het_sig"), "het_sig", 0.15, min = 0.001, max = 0.5, step = 0.01)),
    radioButtons(ns("conf_type"), "Confidence limits",
                 c("Fiducial (Fieller)" = "fl", "Delta method" = "dm")),
    div(class = "lc-help", "Concentrations are log10-transformed; estimates are back-transformed to the original unit. ",
        "If the Pearson goodness-of-fit p-value is below het_sig, a heterogeneity factor widens the limits."),
    tags$hr(),
    tags$label(class = "control-label", "Exclude a concentration"),
    selectInput(ns("ex_conc"), NULL, choices = character(), selectize = FALSE),
    textInput(ns("ex_reason"), NULL, placeholder = "Reason (required)"),
    actionButton(ns("ex_add"), "Exclude", class = "btn-tool"),
    uiOutput(ns("ex_list")),
    tags$hr(),
    div(class = "d-flex gap-2",
        actionButton(ns("run"), "Run analysis", class = "btn-primary"),
        actionButton(ns("reset"), "Reset settings", class = "btn-tool"))
  )
}

mod_analysis_main_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("stale")),
    uiOutput(ns("cards")),
    uiOutput(ns("downloads")),
    navset_card_tab(id = ns("tabs"),
      nav_panel("Concentration\u2013response",
        div(class = "lc-plot-opts",
            checkboxInput(ns("show_points"), "Show points", FALSE),
            checkboxGroupInput(ns("lc_lines"), NULL, inline = TRUE,
                               choices = c("LC20 lines" = 20, "LC50 lines" = 50, "LC80 lines" = 80), selected = 50),
            plot_downloads(ns, "dr")),
        plotOutput(ns("plot_dr"), height = "520px")),
      nav_panel("Tables", results_only(ns,
        div(class = "lc-flag-legend", FLAG_LEGEND),
        table_block(ns("tA"), "Table A. Case processing summary"),
        table_block(ns("tB"), "Table B. Model summary",
          "Pearson X\u00b2 is the goodness-of-fit chi-square (observed vs model-expected counts). The likelihood-ratio chi-square compares the fitted model with an intercept-only model. BIC uses the number of concentrations as n."),
        table_block(ns("tC"), "Table C. Parameter estimates",
          paste("Model: link(P) = Intercept + Slope \u00d7 log10(concentration). The slope is the change in probit (or log-odds) units per 10-fold increase in concentration;",
                "LC50 = 10^(\u2212Intercept / Slope). Standard errors include the heterogeneity factor when it is applied (unadjusted values shown separately).")),
        table_block(ns("tD"), "Table D. Goodness of fit",
          "Pearson X\u00b2 compares observed and model-expected counts. It checks whether a model is compatible with the data; it is not a test of Probit vs Logit."),
        table_block(ns("tE"), "Table E. Observed and predicted mortality by concentration",
          "observed pct = total dead / total exposed at the concentration (rows with the same concentration combined)."),
        table_block(ns("tF"), "Table F. Lethal concentrations (LC10\u2013LC90)",
          "Green LC = within the tested range with both limits estimable; red = extrapolated or limits not estimable. The complete LC1\u2013LC99 table is in the LC estimates tab and in the downloads."))),
      nav_panel("Probit vs Logit", results_only(ns,
        uiOutput(ns("cmp_missing")),
        div(class = "lc-cmp-table", table_block(ns("cmp_table"), "Model comparison (same observations)", COMPARISON_FOOTNOTE)),
        uiOutput(ns("cmp_notes")))),
      nav_panel("LC estimates",
        div(class = "lc-plot-opts",
            radioButtons(ns("lc_view"), NULL, inline = TRUE, c("LC10\u2013LC90" = "focus", "LC1\u2013LC99" = "full")),
            plot_downloads(ns, "lc")),
        plotOutput(ns("plot_lc"), height = "460px"),
        DT::DTOutput(ns("lc_table"))),
      nav_panel("Exclusions & log", results_only(ns,
        table_block(ns("tLog"), "Exclusions, transformations and warnings"),
        table_block(ns("tRows"), "Row-level tracking (raw rows are never modified)"),
        table_block(ns("tSet"), "Settings used")))
    )
  )
}

# Fixed table placeholders (never rebuilt inside renderUI, which breaks
# DataTables when results are re-run).
table_block <- function(id, title, footnote = NULL) tagList(
  div(class = "lc-table-title", title), DT::DTOutput(id),
  if (!is.null(footnote)) div(class = "lc-footnote", footnote))

results_only <- function(ns, ...) tagList(
  conditionalPanel(sprintf("!output['%s']", ns("has_result")), div(class = "lc-note", "Run the analysis to see the results.")),
  conditionalPanel(sprintf("output['%s']", ns("has_result")), ...))

plot_downloads <- function(ns, key, tiff_label = "TIFF 300 dpi") span(class = "lc-dl",
  downloadButton(ns(paste0("png_", key)), "PNG", class = "btn-tool", icon = NULL),
  downloadButton(ns(paste0("tiff_", key)), tiff_label, class = "btn-tool", icon = NULL))

# SPSS-like table: numbers stay numeric (sortable), shown with fixed decimals.
spss_table <- function(df, title, footnote = NULL, digits = 4, page = FALSE, flags = NULL) {
  if (!NROW(df)) return(div(class = "lc-note", title, ": not available."))
  dt <- flagged_datatable(df, flags, digits, page,
                          caption = htmltools::tags$caption(style = "caption-side: top", htmltools::tags$b(title)))
  tagList(dt, if (!is.null(footnote)) div(class = "lc-footnote", footnote))
}

mod_analysis_server <- function(id, state, msgs, ready) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    exclusions <- reactiveVal(ANALYSIS_DEFAULTS$exclusions)
    result <- reactiveVal(NULL)
    run_key <- reactiveVal(NULL)

    settings <- reactive(list(models = input$models %||% "both",
                              conf_level = as.numeric(input$conf_level %||% 0.95),
                              conf_type = input$conf_type %||% "fl",
                              het_sig = input$het_sig %||% 0.15,
                              exclusions = exclusions()))
    data_key <- reactive({
      st <- state()
      list(non_blank(st$treatments, "treatment")[, c("concentration", "total", "dead")],
           non_blank(st$controls, "control")[, c("total", "dead")], st$meta$conc_unit, st$meta$conc_unit_other)
    })
    current_key <- reactive(list(data_key(), settings()))

    output$ready_note <- renderUI({
      r <- ready()
      if (r$analysis_allowed) return(NULL)
      div(class = "lc-warn-note", strong("Data not ready. "),
          "Resolve blocking errors and incomplete rows in Data entry (including the control) before running the analysis.")
    })

    observe({
      cs <- concentration_summary(state()$treatments)
      ch <- if (NROW(cs)) setNames(as.character(cs$concentration), fmt_num(cs$concentration)) else character()
      updateSelectInput(session, "ex_conc", choices = ch)
    })
    observeEvent(input$ex_add, {
      reason <- trimws(input$ex_reason %||% "")
      if (!nzchar(input$ex_conc %||% "")) return()
      if (!nzchar(reason)) { showNotification("Enter a reason for the exclusion.", type = "warning"); return() }
      ex <- exclusions()
      cc <- as.numeric(input$ex_conc)
      if (any(abs(ex$concentration - cc) < 1e-12)) return()
      exclusions(rbind(ex, data.frame(concentration = cc, reason = reason, stringsAsFactors = FALSE)))
      updateTextInput(session, "ex_reason", value = "")
    })
    output$ex_list <- renderUI({
      ex <- exclusions()
      if (!nrow(ex)) return(div(class = "lc-help", "No user exclusions."))
      tags$ul(class = "lc-ex-list", lapply(seq_len(nrow(ex)), function(i) tags$li(
        sprintf("%s: %s ", fmt_num(ex$concentration[i]), ex$reason[i]),
        tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;",
                                             ns("ex_remove"), i), "restore"))))
    })
    observeEvent(input$ex_remove, {
      ex <- exclusions(); i <- input$ex_remove
      if (i <= nrow(ex)) exclusions(ex[-i, , drop = FALSE])
    })
    observeEvent(input$reset, {
      updateRadioButtons(session, "models", selected = ANALYSIS_DEFAULTS$models)
      updateSelectInput(session, "conf_level", selected = ANALYSIS_DEFAULTS$conf_level)
      updateRadioButtons(session, "conf_type", selected = ANALYSIS_DEFAULTS$conf_type)
      updateNumericInput(session, "het_sig", value = ANALYSIS_DEFAULTS$het_sig)
      exclusions(ANALYSIS_DEFAULTS$exclusions)
    })

    observeEvent(input$run, {
      s <- settings()
      if (!is.finite(s$het_sig) || s$het_sig <= 0 || s$het_sig >= 1) {
        showNotification("het_sig must be between 0 and 1.", type = "error"); return()
      }
      res <- withProgress(message = "Fitting models\u2026", value = 0.3,
        tryCatch(run_standard_analysis(state(), s), error = function(e) e))
      if (inherits(res, "error")) { showNotification(conditionMessage(res), type = "error", duration = 8); return() }
      result(res); run_key(current_key())
      st <- state()
      state(log_action(st, "Standard analysis run", sprintf("%s; %g%% %s; het_sig %g; %d user exclusion(s)",
        s$models, 100 * s$conf_level, s$conf_type, s$het_sig, nrow(s$exclusions))))
    })

    output$stale <- renderUI({
      if (is.null(result()) || identical(run_key(), current_key())) return(NULL)
      div(class = "lc-warn-note", strong("Out of date: "),
          "the data or settings changed after this analysis was run. Press Run analysis to update the results.")
    })

    output$cards <- renderUI({
      res <- result()
      if (is.null(res)) return(div(class = "lc-empty-analysis",
        h5("No analysis yet"),
        p("Choose the settings on the left and press ", strong("Run analysis"), ". ",
          "The models use the validated data from Data entry (all concentrations, including 0% and 100%), with Abbott correction when the control requires it.")))
      rng <- res$prep$tested_range
      div(class = "lc-cards", lapply(res$fits, function(f) {
        l <- if (!is.null(f$lc)) f$lc[f$lc$p == 50, ] else NULL
        s <- f$summary
        cls <- switch(f$status, success = "ok", warnings = "warn", "bad")
        div(class = paste("lc-card", paste0("is-", cls)),
          div(class = "lc-card-head", span(class = "lc-card-model", f$name),
              span(class = "lc-card-status", FIT_STATUS_LABELS[[f$status]])),
          if (!is.null(l) && is.finite(l$lc)) tagList(
            div(class = "lc-card-lc50", "LC50 ", strong(fmt_num(l$lc)), " ", res$prep$unit),
            div(class = "lc-card-ci", sprintf("%g%% %s limits: %s \u2013 %s", 100 * l$conf_level,
                if (res$settings$conf_type == "fl") "fiducial" else "delta-method",
                ifelse(is.na(l$lower), "NA", fmt_num(l$lower)), ifelse(is.na(l$upper), "NA", fmt_num(l$upper)))),
            tags$dl(
              tags$dt("Converged"), tags$dd(class = if (isTRUE(s$converged)) "flag-good" else "flag-bad", if (isTRUE(s$converged)) "Yes" else "No"),
              tags$dt("Pearson GOF p"), tags$dd(class = if (is.na(s$pearson_p)) NULL else if (s$pearson_p >= FLAG_ALPHA) "flag-good" else "flag-bad",
                                                if (is.na(s$pearson_p)) "n/a (df = 0)" else formatC(s$pearson_p, digits = 3, format = "g")),
              tags$dt("Concentrations used"), tags$dd(s$n_concentrations),
              tags$dt("LC50 in tested range"), tags$dd(class = if (l$lc >= rng[1] && l$lc <= rng[2]) "flag-good" else "flag-bad",
                                                       if (l$lc >= rng[1] && l$lc <= rng[2]) "Yes" else "No (extrapolated)")))
          else div(class = "lc-card-ci", paste(f$messages, collapse = " ")))
      }),
      div(class = "lc-card lc-card-note",
          p(sprintf("%d concentrations (%s\u2013%s %s), %d exposed. Correction: %s.", nrow(res$prep$fit),
                    fmt_num(rng[1]), fmt_num(rng[2]), res$prep$unit, sum(res$prep$fit$n),
                    if (identical(res$prep$correction, "abbott")) sprintf("Abbott (control %.1f%%)", res$prep$control_mortality) else "none")),
          p(class = "lc-help", "A converged fit with a non-significant goodness-of-fit test is not by itself proof of a reliable model; check the diagnostics. ",
            "These estimates describe the tested organisms and conditions only.")))
    })

    output$downloads <- renderUI({
      if (is.null(result())) return(NULL)
      div(class = "lc-downloads",
          downloadButton(ns("dl_all"), "Download complete results (.zip)", class = "btn-primary"),
          downloadButton(ns("dl_xlsx"), "Workbook (.xlsx)", class = "btn-tool"),
          downloadButton(ns("dl_csv"), "LC1\u2013LC99 (.csv)", class = "btn-tool"),
          downloadButton(ns("dl_html"), "Report (.html)", class = "btn-tool"),
          downloadButton(ns("dl_figs"), "Figures (.zip, PNG + TIFF 300 dpi)", class = "btn-tool"))
    })
    stem <- function() { s <- gsub("[^A-Za-z0-9_-]+", "_", state()$meta$experiment_name %||% "")
                         s <- gsub("^_+|_+$", "", s); if (nzchar(s)) s else "lc50" }
    output$dl_all <- downloadHandler(function() paste0(stem(), "_analysis.zip"), function(file)
      withProgress(message = "Building results package\u2026", value = 0.5, write_analysis_package(req(result()), state(), file, plot_opts())))
    output$dl_xlsx <- downloadHandler(function() paste0(stem(), "_results.xlsx"), function(file)
      write_analysis_workbook(req(result()), state(), file))
    output$dl_csv <- downloadHandler(function() paste0(stem(), "_LC1_to_LC99.csv"), function(file)
      readr::write_csv(tbl_lc(req(result())), file, na = "NA"))
    output$dl_html <- downloadHandler(function() paste0(stem(), "_report.html"), function(file)
      withProgress(message = "Building report\u2026", value = 0.5, write_analysis_report(req(result()), file, plot_opts())))
    output$dl_figs <- downloadHandler(function() paste0(stem(), "_figures.zip"), function(file)
      withProgress(message = "Rendering figures\u2026", value = 0.5, write_figures_zip(req(result()), file, plot_opts())))

    has_fit <- reactive({ r <- result(); !is.null(r) && length(fitted_fits(r)) > 0 })
    plot_opts <- reactive(list(points = isTRUE(input$show_points), lc_lines = as.numeric(input$lc_lines %||% character())))
    p_dr <- reactive({ req(has_fit()); plot_dose_response(result(), plot_opts()) })
    p_lc <- reactive({ req(has_fit()); plot_lc_curve(result(), focus = identical(input$lc_view, "focus")) })
    output$plot_dr <- renderPlot(p_dr(), res = 96)
    output$plot_lc <- renderPlot(p_lc(), res = 96)

    plots <- list(dr = list(p_dr, 7.5, 5.2), lc = list(p_lc, 7, 5))
    for (k in names(plots)) local({
      key <- k; pl <- plots[[key]]
      output[[paste0("png_", key)]] <- downloadHandler(function() paste0(stem(), "_", key, ".png"),
        function(file) save_plot_file(pl[[1]](), file, "png", pl[[2]], pl[[3]], 300))
      output[[paste0("tiff_", key)]] <- downloadHandler(function() paste0(stem(), "_", key, ".tiff"),
        function(file) save_plot_file(pl[[1]](), file, "tiff", pl[[2]], pl[[3]], 300))
    })

    output$has_result <- reactive(!is.null(result()))
    outputOptions(output, "has_result", suspendWhenHidden = FALSE)
    # Each table is a direct renderDT() call so it re-runs whenever result()
    # changes. (Wrapping renderDT in a helper function made R evaluate the
    # table once and reuse it, so tables stayed on the first run.)
    output$tA <- DT::renderDT(server = FALSE, flagged_datatable(tbl_case_summary(req(result()))))
    output$tB <- DT::renderDT(server = FALSE, {
      b <- tbl_model_summary_long(req(result())); flagged_datatable(b, flags_model_summary_long(result(), b)) })
    output$tC <- DT::renderDT(server = FALSE, {
      pe <- tbl_parameters(req(result())); flagged_datatable(pe, flags_parameters(pe)) })
    output$tD <- DT::renderDT(server = FALSE, {
      gf <- tbl_gof(req(result())); flagged_datatable(gf, flags_gof(gf)) })
    output$tE <- DT::renderDT(server = FALSE, flagged_datatable(tbl_observed_predicted(req(result()))))
    output$tF <- DT::renderDT(server = FALSE, {
      lf <- tbl_lc(req(result()), focus = TRUE); flagged_datatable(lf, flags_lc(result(), lf)) })
    output$tLog <- DT::renderDT(server = FALSE, flagged_datatable(tbl_exclusions(req(result()))))
    output$tRows <- DT::renderDT(server = FALSE, flagged_datatable(req(result())$prep$rows, page = TRUE))
    output$tSet <- DT::renderDT(server = FALSE, flagged_datatable(tbl_settings(req(result()))))

    output$lc_table <- DT::renderDT(server = FALSE, {
      res <- req(result())
      d <- tbl_lc(res, focus = identical(input$lc_view, "focus"))
      flagged_datatable(d, flags_lc(res, d), page = TRUE, page_length = 20)
    })
    output$cmp_missing <- renderUI({
      res <- req(result())
      if (is.null(res$comparison)) div(class = "lc-note", "Select \u201cProbit and Logit\u201d and run the analysis to compare the models.")
    })
    output$cmp_notes <- renderUI({
      res <- req(result())
      if (!is.null(res$comparison)) tags$ul(class = "lc-cmp-notes", lapply(res$comparison$notes, tags$li))
    })
    output$cmp_table <- DT::renderDT(server = FALSE, {
      cmp <- req(tbl_comparison(req(result())))
      cmp$probit_best <- cmp$better == "probit"; cmp$logit_best <- cmp$better == "logit"
      cmp$better <- NULL
      DT::datatable(cmp, rownames = FALSE, class = "compact lc-spss",
                    colnames = c("Statistic", "Probit", "Logit", "df", "pb", "lb"),
                    options = list(dom = "t", ordering = FALSE, pageLength = 50,
                                   columnDefs = list(list(visible = FALSE, targets = 4:5)))) |>
        DT::formatSignif(c("probit", "logit"), digits = 5) |>
        DT::formatStyle("probit", valueColumns = "probit_best",
                        backgroundColor = DT::styleEqual(c(TRUE, FALSE), c(GREEN, "transparent")),
                        fontWeight = DT::styleEqual(c(TRUE, FALSE), c("bold", "normal"))) |>
        DT::formatStyle("logit", valueColumns = "logit_best",
                        backgroundColor = DT::styleEqual(c(TRUE, FALSE), c(GREEN, "transparent")),
                        fontWeight = DT::styleEqual(c(TRUE, FALSE), c("bold", "normal")))
    })
    result
  })
}
