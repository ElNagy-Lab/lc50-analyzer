# ---------------------------------------------------------------------------
# Advanced analysis module (drc). Statistics in advanced_engine.R; this file
# is interface only. Models are fitted only when the user presses Run.
# ---------------------------------------------------------------------------

mod_advanced_sidebar_ui <- function(id) {
  ns <- NS(id)
  model_choices <- setNames(ADV_MODELS$id, ADV_MODELS$label)
  tagList(
    uiOutput(ns("ready_note")),
    radioButtons(ns("strategy"), "Model-fitting strategy",
                 c("Automatic search (all models)" = "auto", "Compare selected models" = "compare",
                   "Single model" = "single")),
    conditionalPanel(sprintf("input['%s'] == 'compare'", ns("strategy")),
      checkboxGroupInput(ns("models"), "Candidate models", model_choices,
                         selected = c("LN.2", "LL.2", "LL.3", "LL.3u", "LL.4", "W1.2", "W2.2"))),
    conditionalPanel(sprintf("input['%s'] == 'single'", ns("strategy")),
      selectInput(ns("single"), "Model", model_choices, selected = "LL.2", selectize = FALSE)),
    div(class = "lc-two",
      selectInput(ns("conf_level"), "Confidence level", c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99), selected = 0.95),
      numericInput(ns("het_sig"), "het_sig", 0.15, min = 0.001, max = 0.5, step = 0.01)),
    div(class = "lc-help",
        "Models are fitted with drc to the same data as Standard mode (Abbott correction when the control requires it). ",
        "Each model needs more concentrations than parameters. See the Model guide tab."),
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

mod_advanced_main_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("stale")),
    uiOutput(ns("cards")),
    uiOutput(ns("downloads")),
    navset_card_tab(id = ns("tabs"),
      nav_panel("Concentration\u2013response",
        div(class = "lc-plot-opts",
            checkboxInput(ns("show_points"), "Show points", FALSE),
            checkboxInput(ns("overlay"), "Overlay all eligible models", FALSE),
            checkboxGroupInput(ns("lc_lines"), NULL, inline = TRUE,
                               choices = c("LC20 lines" = 20, "LC50 lines" = 50, "LC80 lines" = 80), selected = 50),
            plot_downloads(ns, "dr", "TIFF")),
        plotOutput(ns("plot_dr"), height = "520px")),
      nav_panel("Model comparison", results_only(ns,
        div(class = "lc-flag-legend", FLAG_LEGEND, " \u0394AIC is shown for eligible models only; green = within 2 units."),
        table_block(ns("tCmp"), "Model comparison (same observations)", ADV_SELECTION_RULES),
        div(class = "lc-plot-opts", plot_downloads(ns, "aic", "TIFF")), plotOutput(ns("plot_aic"), height = "420px"),
        div(class = "lc-plot-opts", plot_downloads(ns, "forest", "TIFF")), plotOutput(ns("plot_forest"), height = "420px"))),
      nav_panel("Tables", results_only(ns,
        div(class = "lc-flag-legend", FLAG_LEGEND),
        table_block(ns("tCase"), "Table 1. Case processing summary"),
        table_block(ns("tPar"), "Table 3. Parameter estimates (selected model)",
          "drc parameterisation: b slope (negative = mortality increases with concentration), c lower limit, d upper limit, e inflection point (ED50 relative to the fitted limits), f asymmetry. Fixed parameters are not listed."),
        table_block(ns("tGof"), "Table 4. Goodness of fit (all fitted models)",
          "Pearson X\u00b2 compares observed and model-expected counts; overdispersion = heterogeneity factor applied (p < het_sig)."),
        table_block(ns("tObs"), "Table 5. Observed and predicted mortality (selected model)"),
        table_block(ns("tLc"), "Table 6. Lethal concentrations LC10\u2013LC90 (selected model)",
          "Green LC = within the tested range with both limits estimable; red = extrapolated or limits not estimable."))),
      nav_panel("LC estimates", results_only(ns,
        div(class = "lc-plot-opts",
            radioButtons(ns("lc_view"), NULL, inline = TRUE, c("LC10\u2013LC90" = "focus", "LC1\u2013LC99" = "full")),
            selectInput(ns("lc_model"), NULL, choices = character(), width = "220px", selectize = FALSE),
            plot_downloads(ns, "lc", "TIFF")),
        plotOutput(ns("plot_lc"), height = "460px"),
        DT::DTOutput(ns("lc_table")))),
      nav_panel("Model guide",
        div(class = "lc-note", "Candidate models (drc 4.0). Limits are mortality proportions; \u201cfixed\u201d limits are not estimated. ",
            "A model is fitted only when the number of concentrations exceeds its number of free parameters."),
        DT::DTOutput(ns("tGuide"))),
      nav_panel("Log & warnings", results_only(ns,
        table_block(ns("tLog"), "Selection decision, warnings and model messages"),
        table_block(ns("tSet"), "Settings used")))
    )
  )
}

mod_advanced_server <- function(id, state, msgs, ready) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    exclusions <- reactiveVal(ADV_DEFAULTS$exclusions)
    result <- reactiveVal(NULL)
    run_key <- reactiveVal(NULL)

    settings <- reactive(list(strategy = input$strategy %||% "auto", models = input$models %||% character(),
                              single = input$single %||% "LL.2", conf_level = as.numeric(input$conf_level %||% 0.95),
                              het_sig = input$het_sig %||% 0.15, exclusions = exclusions()))
    data_key <- reactive({
      st <- state()
      list(non_blank(st$treatments, "treatment")[, c("concentration", "total", "dead")],
           non_blank(st$controls, "control")[, c("total", "dead")], st$meta$conc_unit, st$meta$conc_unit_other)
    })
    current_key <- reactive(list(data_key(), settings()))

    output$ready_note <- renderUI({
      if (ready()$analysis_allowed) return(NULL)
      div(class = "lc-warn-note", strong("Data not ready. "),
          "Resolve blocking errors and incomplete rows in Data entry (including the control) before running the analysis.")
    })

    # Exclusions (same behaviour as Standard mode)
    observe({
      cs <- concentration_summary(state()$treatments)
      updateSelectInput(session, "ex_conc", choices = if (NROW(cs)) setNames(as.character(cs$concentration), fmt_num(cs$concentration)) else character())
    })
    observeEvent(input$ex_add, {
      reason <- trimws(input$ex_reason %||% "")
      if (!nzchar(input$ex_conc %||% "")) return()
      if (!nzchar(reason)) { showNotification("Enter a reason for the exclusion.", type = "warning"); return() }
      ex <- exclusions(); cc <- as.numeric(input$ex_conc)
      if (any(abs(ex$concentration - cc) < 1e-12)) return()
      exclusions(rbind(ex, data.frame(concentration = cc, reason = reason, stringsAsFactors = FALSE)))
      updateTextInput(session, "ex_reason", value = "")
    })
    output$ex_list <- renderUI({
      ex <- exclusions()
      if (!nrow(ex)) return(div(class = "lc-help", "No user exclusions."))
      tags$ul(class = "lc-ex-list", lapply(seq_len(nrow(ex)), function(i) tags$li(
        sprintf("%s: %s ", fmt_num(ex$concentration[i]), ex$reason[i]),
        tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;", ns("ex_remove"), i), "restore"))))
    })
    observeEvent(input$ex_remove, { ex <- exclusions(); i <- input$ex_remove; if (i <= nrow(ex)) exclusions(ex[-i, , drop = FALSE]) })
    observeEvent(input$reset, {
      updateRadioButtons(session, "strategy", selected = "auto")
      updateCheckboxGroupInput(session, "models", selected = c("LN.2", "LL.2", "LL.3", "LL.3u", "LL.4", "W1.2", "W2.2"))
      updateSelectInput(session, "single", selected = "LL.2")
      updateSelectInput(session, "conf_level", selected = 0.95)
      updateNumericInput(session, "het_sig", value = 0.15)
      exclusions(ADV_DEFAULTS$exclusions)
    })

    observeEvent(input$run, {
      s <- settings()
      if (s$strategy == "compare" && !length(s$models)) { showNotification("Select at least one model.", type = "error"); return() }
      if (!is.finite(s$het_sig) || s$het_sig <= 0 || s$het_sig >= 1) { showNotification("het_sig must be between 0 and 1.", type = "error"); return() }
      res <- withProgress(message = "Fitting candidate models\u2026", value = 0.3,
        tryCatch(run_advanced_analysis(state(), s), error = function(e) e))
      if (inherits(res, "error")) { showNotification(conditionMessage(res), type = "error", duration = 8); return() }
      result(res); run_key(current_key())
      el <- Filter(function(f) !is.null(f$lc), res$fits)
      updateSelectInput(session, "lc_model", choices = setNames(names(el), vapply(el, `[[`, "", "label")),
                        selected = res$selection$selected %||% names(el)[1])
      st <- state()
      state(log_action(st, "Advanced analysis run", sprintf("%s; %d model(s); selected %s", s$strategy, length(res$fits),
                                                            res$selection$selected %||% "none")))
    })

    output$stale <- renderUI({
      if (is.null(result()) || identical(run_key(), current_key())) return(NULL)
      div(class = "lc-warn-note", strong("Out of date: "), "the data or settings changed after this analysis was run. Press Run analysis to update the results.")
    })

    output$cards <- renderUI({
      res <- result()
      if (is.null(res)) return(div(class = "lc-empty-analysis", h5("No analysis yet"),
        p("Choose a strategy on the left and press ", strong("Run analysis"), ". Candidate dose\u2013response models are fitted with drc, compared on the same observations, and one is selected by documented rules.")))
      sel <- selected_fit(res); rng <- res$prep$tested_range
      n_el <- sum(vapply(res$fits, `[[`, TRUE, "eligible"))
      dd <- function(ok, txt) tags$dd(class = if (is.na(ok)) NULL else if (ok) "flag-good" else "flag-bad", txt)
      sel_card <- if (is.null(sel)) div(class = "lc-card is-bad", div(class = "lc-card-head", span(class = "lc-card-model", "No model selected")),
                                        div(class = "lc-card-ci", "None of the fitted models was eligible. See Model comparison."))
        else {
          inr <- !sel$lc$extrapolated[sel$lc$p == 50]
          div(class = paste("lc-card", if (sel$status == "adequate") "is-ok" else "is-warn"),
            div(class = "lc-card-head", span(class = "lc-card-model", sel$label), span(class = "lc-card-status", ADV_STATUS[[sel$status]])),
            div(class = "lc-card-lc50", "LC50 ", strong(fmt_num(sel$lc50)), " ", res$prep$unit),
            div(class = "lc-card-ci", sprintf("%g%% delta-method limits: %s \u2013 %s", 100 * res$settings$conf_level,
                                              fmt_num(sel$lc50_lower), fmt_num(sel$lc50_upper))),
            tags$dl(tags$dt("Free parameters"), tags$dd(sel$npar),
                    tags$dt("Pearson GOF p"), dd(if (is.na(sel$pearson_p)) NA else sel$pearson_p >= FLAG_ALPHA,
                                                 if (is.na(sel$pearson_p)) "n/a" else formatC(sel$pearson_p, digits = 3, format = "g")),
                    tags$dt("Eligible models"), tags$dd(sprintf("%d of %d", n_el, length(res$fits))),
                    tags$dt("LC50 in tested range"), dd(inr, if (inr) "Yes" else "No (extrapolated)")))
        }
      div(class = "lc-cards",
          sel_card,
          div(class = "lc-card lc-card-note lc-decision",
              div(class = "lc-card-head", span(class = "lc-card-model", "Selection decision")),
              lapply(res$selection$explanation, tags$p),
              if (length(res$selection$warnings)) tags$ul(class = "lc-decision-warn", lapply(res$selection$warnings, tags$li)),
              p(class = "lc-help", "Automated interpretation of the statistics above; it does not establish that a model is scientifically correct.")))
    })

    output$downloads <- renderUI({
      if (is.null(result())) return(NULL)
      div(class = "lc-downloads",
          downloadButton(ns("dl_all"), "Download complete results (.zip)", class = "btn-primary"),
          downloadButton(ns("dl_xlsx"), "Workbook (.xlsx)", class = "btn-tool"),
          downloadButton(ns("dl_csv"), "LC1\u2013LC99 (.csv)", class = "btn-tool"),
          downloadButton(ns("dl_cmp"), "Model comparison (.csv)", class = "btn-tool"),
          downloadButton(ns("dl_html"), "Report (.html)", class = "btn-tool"),
          downloadButton(ns("dl_figs"), "Figures (.zip, PNG + TIFF)", class = "btn-tool"),
          span(class = "lc-dpi", selectInput(ns("dpi"), NULL, c("300 dpi" = 300, "600 dpi" = 600), width = "100px", selectize = FALSE)))
    })
    stem <- function() { s <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", state()$meta$experiment_name %||% "")); if (nzchar(s)) s else "lc50" }
    plot_opts <- reactive(list(points = isTRUE(input$show_points), overlay = isTRUE(input$overlay),
                               lc_lines = as.numeric(input$lc_lines %||% character())))
    dpi <- reactive(as.numeric(input$dpi %||% 300))
    output$dl_all <- downloadHandler(function() paste0(stem(), "_advanced_analysis.zip"), function(file)
      withProgress(message = "Building results package\u2026", value = 0.5, write_adv_package(req(result()), state(), file, plot_opts(), dpi())))
    output$dl_xlsx <- downloadHandler(function() paste0(stem(), "_advanced_results.xlsx"), function(file) write_adv_workbook(req(result()), state(), file))
    output$dl_csv <- downloadHandler(function() paste0(stem(), "_advanced_LC1_to_LC99.csv"), function(file) readr::write_csv(adv_tbl_lc(req(result())), file, na = "NA"))
    output$dl_cmp <- downloadHandler(function() paste0(stem(), "_model_comparison.csv"), function(file) readr::write_csv(adv_tbl_comparison(req(result())), file, na = "NA"))
    output$dl_html <- downloadHandler(function() paste0(stem(), "_advanced_report.html"), function(file)
      withProgress(message = "Building report\u2026", value = 0.5, write_adv_report(req(result()), file, plot_opts())))
    output$dl_figs <- downloadHandler(function() paste0(stem(), "_advanced_figures.zip"), function(file)
      withProgress(message = "Rendering figures\u2026", value = 0.5, write_adv_figures_zip(req(result()), file, plot_opts(), dpi())))

    p_dr <- reactive(plot_adv_response(req(result()), plot_opts()))
    p_aic <- reactive(plot_adv_aic(req(result())))
    p_forest <- reactive(plot_adv_forest(req(result())))
    p_lc <- reactive(plot_adv_lc(req(result()), focus = identical(input$lc_view, "focus"), which = req(input$lc_model)))
    output$plot_dr <- renderPlot(p_dr(), res = 96)
    output$plot_aic <- renderPlot(p_aic(), res = 96)
    output$plot_forest <- renderPlot(req(p_forest()), res = 96)
    output$plot_lc <- renderPlot(req(p_lc()), res = 96)
    plots <- list(dr = list(p_dr, 7.5, 5.2), aic = list(p_aic, 7, 5), forest = list(p_forest, 7.5, 5), lc = list(p_lc, 7, 5))
    for (k in names(plots)) local({
      key <- k; pl <- plots[[key]]
      output[[paste0("png_", key)]] <- downloadHandler(function() paste0(stem(), "_adv_", key, ".png"),
        function(file) save_plot_file(pl[[1]](), file, "png", pl[[2]], pl[[3]], dpi()))
      output[[paste0("tiff_", key)]] <- downloadHandler(function() paste0(stem(), "_adv_", key, ".tiff"),
        function(file) save_plot_file(pl[[1]](), file, "tiff", pl[[2]], pl[[3]], dpi()))
    })

    output$has_result <- reactive(!is.null(result()))
    outputOptions(output, "has_result", suspendWhenHidden = FALSE)
    # Direct renderDT calls so every table re-renders when result() changes.
    output$tCmp <- DT::renderDT(server = FALSE, { d <- adv_tbl_comparison(req(result())); flagged_datatable(d, adv_flags_comparison(result(), d)) })
    output$tCase <- DT::renderDT(server = FALSE, flagged_datatable(tbl_case_summary(req(result()))))
    output$tPar <- DT::renderDT(server = FALSE, { d <- adv_tbl_parameters(req(result())); req(nrow(d)); flagged_datatable(d, adv_flags_parameters(d)) })
    output$tGof <- DT::renderDT(server = FALSE, { d <- adv_tbl_gof(req(result())); req(nrow(d)); flagged_datatable(d, adv_flags_gof(d)) })
    output$tObs <- DT::renderDT(server = FALSE, { d <- adv_tbl_observed_predicted(req(result())); req(nrow(d)); flagged_datatable(d) })
    output$tLc <- DT::renderDT(server = FALSE, { d <- adv_tbl_lc(req(result()), TRUE); req(nrow(d)); flagged_datatable(d, adv_flags_lc(result(), d)) })
    output$lc_table <- DT::renderDT(server = FALSE, {
      d <- adv_tbl_lc(req(result()), identical(input$lc_view, "focus"), which = req(input$lc_model)); req(nrow(d))
      flagged_datatable(d, adv_flags_lc(result(), d), page = TRUE, page_length = 20) })
    output$tLog <- DT::renderDT(server = FALSE, flagged_datatable(adv_tbl_log(req(result())), page = TRUE))
    output$tSet <- DT::renderDT(server = FALSE, flagged_datatable(adv_tbl_settings(req(result()))))
    output$tGuide <- DT::renderDT(server = FALSE, flagged_datatable(adv_model_guide()))

    result
  })
}
