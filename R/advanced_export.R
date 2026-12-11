# ---------------------------------------------------------------------------
# Advanced-mode tables (with green/red flags), workbook, report and package.
# ---------------------------------------------------------------------------

adv_tbl_settings <- function(res) {
  s <- res$settings
  data.frame(setting = c("Strategy", "Candidate models", "Concentration transformation", "Confidence level",
                         "Confidence-limit method", "Heterogeneity threshold (het_sig)", "Selection rule",
                         "Concentration unit", "User exclusions", "Control rule", "Analysis time"),
             value = c(switch(s$strategy, auto = "Automatic search (all candidate models)",
                              compare = "Selected models, compared", single = "Single model"),
                       paste(vapply(res$fits, `[[`, "", "label"), collapse = ", "),
                       "Models use concentration on the log scale; results reported as Log Concentration (log10)",
                       sprintf("%g%%", 100 * s$conf_level), "Delta method on the log scale (drc ED, absolute mortality levels)",
                       format(s$het_sig),
                       "Eligible models only; among those with adequate fit and \u0394AIC \u2264 2, the fewest free parameters",
                       res$prep$unit,
                       if (NROW(s$exclusions)) paste(sprintf("%s (%s)", fmt_num(s$exclusions$concentration), s$exclusions$reason), collapse = "; ") else "None",
                       sprintf("\u2264 %g%% no correction; %g\u2013%g%% Abbott; > %g%% invalid",
                               CONTROL_RULE$no_correction_max, CONTROL_RULE$no_correction_max, CONTROL_RULE$max_accept, CONTROL_RULE$max_accept),
                       format(res$time, "%Y-%m-%d %H:%M:%S")), stringsAsFactors = FALSE)
}

adv_tbl_comparison <- function(res) {
  d <- res$comparison
  d$in_range <- ifelse(is.na(d$in_range), "", ifelse(d$in_range, "Yes", "No"))
  d$family <- NULL
  d
}
adv_flags_comparison <- function(res, d) {
  fl <- empty_flags(d)
  fl$status <- ifelse(d$status == ADV_STATUS[["adequate"]], "good", ifelse(d$status == ADV_STATUS[["poor_fit"]], "warn", "bad"))
  fl$gof_p <- ok_bad(d$gof_p >= FLAG_ALPHA)
  fl$in_range <- ifelse(d$in_range == "Yes", "good", ifelse(d$in_range == "No", "bad", ""))
  fl$selection <- ifelse(d$selection == "Selected", "good", "")
  fl$delta_aic <- ifelse(!is.na(d$delta_aic) & d$delta_aic <= 2, "good", "")
  fl
}

adv_tbl_parameters <- function(res) { f <- selected_fit(res); if (is.null(f)) data.frame() else f$params }
adv_flags_parameters <- function(d) {
  fl <- empty_flags(d); if (!nrow(d)) return(fl)
  b <- d$parameter == "b"
  fl$p_value[b] <- ok_bad(d$p_value[b] < FLAG_ALPHA)
  fl
}

adv_tbl_gof <- function(res) {
  f <- Filter(function(x) !is.null(x$aic), res$fits)
  if (!length(f)) return(data.frame())
  data.frame(model = vapply(f, `[[`, "", "label"), pearson_chisq = vapply(f, `[[`, 0, "pearson"),
             df = as.integer(vapply(f, `[[`, 0, "df")), p_value = vapply(f, `[[`, 0, "pearson_p"),
             deviance = vapply(f, `[[`, 0, "deviance"), heterogeneity_factor = vapply(f, `[[`, 0, "h"),
             overdispersion = vapply(f, function(x) if (is.na(x$pearson)) "not defined (fitted values outside 0\u2013100%)" else if (is.na(x$pearson_p)) "not testable"
                                     else if (x$het) "yes (h applied)" else "no", ""),
             stringsAsFactors = FALSE)
}
adv_flags_gof <- function(d) {
  fl <- empty_flags(d); if (!nrow(d)) return(fl)
  v <- ok_bad(d$p_value >= FLAG_ALPHA); fl$pearson_chisq <- v; fl$p_value <- v
  fl$overdispersion <- ifelse(d$overdispersion == "no", "good", ifelse(grepl("^yes", d$overdispersion), "bad", ""))
  fl
}

adv_tbl_observed_predicted <- function(res) {
  f <- selected_fit(res); if (is.null(f)) return(data.frame())
  d <- f$diag
  data.frame(concentration = d$concentration, total_exposed = d$n, total_dead = res$prep$fit$dead,
             observed_pct = 100 * res$prep$fit$p_obs, predicted_pct = d$predicted_pct,
             predicted_dead = d$expected_dead, stringsAsFactors = FALSE)
}

adv_tbl_lc <- function(res, focus = FALSE, which = NULL) {
  f <- if (is.null(which)) selected_fit(res) else res$fits[[which]]
  if (is.null(f) || is.null(f$lc)) return(data.frame())
  d <- f$lc
  if (focus) d <- d[d$p %in% FOCUS_P, ]
  d <- d[, c("model", "p", "lc", "lower", "upper")]; rownames(d) <- NULL; d
}
adv_flags_lc <- function(res, d) flags_lc(res, d)

adv_tbl_log <- function(res) {
  base <- tbl_exclusions(list(prep = res$prep, fits = list()))
  base <- base[base$item != "None", , drop = FALSE]
  m <- do.call(rbind, lapply(res$fits, function(f) if (length(f$messages))
    data.frame(source = f$label, concentration = NA, row_id = "", item = ADV_STATUS[[f$status]],
               detail = f$messages, stringsAsFactors = FALSE)))
  s <- data.frame(source = "Selection", concentration = NA, row_id = "", item = c(rep("Decision", length(res$selection$explanation)),
                  rep("Warning", length(res$selection$warnings))),
                  detail = c(res$selection$explanation, res$selection$warnings), stringsAsFactors = FALSE)
  rbind(s, base, m)
}

adv_model_guide <- function() {
  d <- ADV_MODELS[, c("label", "family", "npar", "lower", "upper", "min_conc", "note")]
  names(d) <- c("model", "family", "free_parameters", "lower_limit", "upper_limit", "min_concentrations", "notes")
  d$free_parameters <- as.integer(d$free_parameters); d$min_concentrations <- as.integer(d$min_concentrations)
  d
}

ADV_SELECTION_RULES <- paste(
  "Selection rules: (1) only eligible models are compared \u2013 converged, limits within 0\u2013100%, identifiable parameters,",
  "mortality increasing with concentration and a stable LC50 (SE below 100% of the estimate);",
  "(2) the best AIC is found among them; (3) among eligible models with acceptable fit (Pearson p \u2265 0.05) and",
  "\u0394AIC \u2264 2, the model with the fewest free parameters is chosen; (4) if none has acceptable fit, the best-AIC",
  "model is reported with a warning. AIC guidance: \u2264 2 similar, 2\u20134 limited separation, 4\u20137 weaker, > 10 considerably",
  "less support; these are guides, not tests.")

# ---------------------------------------------------------------------------
write_adv_workbook <- function(res, state, path) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#EEF1F4", border = "bottom", wrapText = TRUE)
  num <- openxlsx::createStyle(numFmt = "0.0000")
  add <- function(name, df, note = NULL, flags = NULL) {
    openxlsx::addWorksheet(wb, name); r <- 1
    if (!is.null(note)) { openxlsx::writeData(wb, name, note, startRow = 1); r <- 3 }
    if (NROW(df)) {
      openxlsx::writeData(wb, name, df, startRow = r, headerStyle = hs)
      nc <- which(vapply(df, function(x) is.numeric(x) && !is.integer(x), TRUE))
      if (length(nc)) openxlsx::addStyle(wb, name, num, rows = r + seq_len(nrow(df)), cols = nc, gridExpand = TRUE, stack = TRUE)
      if (!is.null(flags)) for (k in names(FLAG_COLOURS)) {
        st <- openxlsx::createStyle(fgFill = FLAG_COLOURS[[k]], textDecoration = if (k == "good") NULL else "bold")
        for (j in seq_along(df)) { rr <- which(flags[[j]] == k); if (length(rr)) openxlsx::addStyle(wb, name, st, rows = r + rr, cols = j, stack = TRUE) }
      }
      openxlsx::setColWidths(wb, name, cols = seq_along(df), widths = "auto")
      openxlsx::freezePane(wb, name, firstActiveRow = r + 1)
    }
  }
  pr <- res$prep
  add("Original_Data", non_blank(state$treatments, "treatment"), "Raw treatment rows exactly as entered (text).")
  add("Prepared_Data", pr$fit[, c("concentration", "log10_conc", "n", "dead", "alive", "observed_pct", "p_fit")],
      "Data used for fitting (one binomial observation per concentration). p_fit is the proportion fitted (Abbott-corrected when applied).")
  add("Model_Settings", adv_tbl_settings(res))
  add("Case_Summary", tbl_case_summary(res))
  cmp <- adv_tbl_comparison(res)
  add("Model_Comparison", cmp, paste(FLAG_LEGEND, "\u0394AIC is shown for eligible models only; green \u0394AIC = within 2 units."),
      adv_flags_comparison(res, cmp))
  pe <- do.call(rbind, lapply(Filter(function(f) !is.null(f$params), res$fits), `[[`, "params"))
  add("Model_Parameters", pe, "Parameters of every fitted model (drc parameterisation; b < 0 means mortality increases with concentration).",
      if (NROW(pe)) adv_flags_parameters(pe))
  gf <- adv_tbl_gof(res); add("Goodness_of_Fit", gf, FLAG_LEGEND, adv_flags_gof(gf))
  add("Observed_Predicted", adv_tbl_observed_predicted(res), sprintf("Selected model: %s.", selected_fit(res)$label %||% "none"))
  add("Residuals", do.call(rbind, lapply(Filter(function(f) !is.null(f$diag), res$fits), `[[`, "diag")),
      "Pearson residuals for every fitted model (one grouped binomial observation per concentration).")
  lc <- adv_tbl_lc(res)
  add("LC1_to_LC99", lc, sprintf("Selected model, concentrations in %s. Green LC = within the tested range with both limits estimable; red = extrapolated or limits not estimable.", pr$unit),
      if (NROW(lc)) adv_flags_lc(res, lc))
  add("Execution_Log", res$prep$log[, c("stage", "concentration", "action", "reason")],
      "Data preparation steps (raw data are never modified).")
  add("Warnings", adv_tbl_log(res))
  add("Session_Metadata", rbind(res$versions, data.frame(component = c("Analysis date", "Experiment", "Endpoint", "Exposure duration"),
      version = c(format(res$time, "%Y-%m-%d %H:%M:%S %Z"), pr$meta$experiment_name %||% "", pr$meta$endpoint %||% "",
                  paste(pr$meta$duration, pr$meta$duration_unit)))))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

write_adv_report <- function(res, path, opts = ADV_PLOT_DEFAULTS) {
  pr <- res$prep; H <- htmltools::tags; sel <- selected_fit(res)
  figs <- adv_figures(res, opts)
  img <- function(k) if (!is.null(figs[[k]])) H$img(src = plot_data_uri(figs[[k]][[1]], figs[[k]][[2]], figs[[k]][[3]]))
  cmp <- adv_tbl_comparison(res); pe <- adv_tbl_parameters(res); gf <- adv_tbl_gof(res); lf <- adv_tbl_lc(res, TRUE)
  page <- htmltools::tags$html(
    H$head(H$meta(charset = "utf-8"), H$title("LC50/LD50 advanced analysis report"),
           H$style(htmltools::HTML("body{font-family:system-ui,sans-serif;max-width:1100px;margin:2rem auto;color:#1C2733;line-height:1.45}
             h1{border-bottom:2px solid #1C2733}h2{margin-top:2rem;border-bottom:1px solid #D5DBE1}
             table.t{border-collapse:collapse;margin:.6rem 0 1.2rem;font-size:12.5px;font-variant-numeric:tabular-nums}
             table.t th{background:#EEF1F4;text-align:left;border-bottom:1px solid #8896a4;padding:4px 7px}
             table.t td{border-bottom:1px solid #E3E7EB;padding:3px 7px;vertical-align:top}
             .card{border:1px solid #D5DBE1;border-top:3px solid #2166AC;padding:.7rem 1rem;margin:.6rem 0}
             img{width:100%;max-width:900px;display:block;margin:1rem 0}.note{color:#5B6B7A;font-size:13px}"))),
    H$body(
      H$h1("LC50/LD50 analysis report \u2014 Advanced mode (drc)"),
      H$p(sprintf("%s \u2014 %s, exposure %s %s. Generated %s.", pr$meta$experiment_name %||% "Untitled experiment",
                  pr$meta$endpoint %||% "", pr$meta$duration %||% "", pr$meta$duration_unit %||% "", format(res$time, "%Y-%m-%d %H:%M"))),
      H$div(class = "card",
        H$b(if (is.null(sel)) "No model selected" else sprintf("Selected model: %s", sel$label)),
        if (!is.null(sel)) H$p(sprintf("LC50 = %s %s (%g%% CI %s\u2013%s)", fmt_num(sel$lc50), pr$unit, 100 * res$settings$conf_level,
                                       fmt_num(sel$lc50_lower), fmt_num(sel$lc50_upper))),
        H$p(H$em("Automated interpretation: "), paste(res$selection$explanation, collapse = " ")),
        if (length(res$selection$warnings)) H$ul(lapply(res$selection$warnings, H$li))),
      H$p(class = "note", "These results describe the fitted concentration\u2013response relationship for the tested organisms and conditions.",
          " Extrapolated estimates are uncertain; the results do not by themselves establish safety, classification or causality."),
      img("concentration_response"),
      H$h2("Settings"), html_table(adv_tbl_settings(res)),
      H$h2("Data preparation"), html_table(tbl_case_summary(res)), html_table(pr$log[, c("stage", "concentration", "action", "reason")]),
      H$h2("Methodology"), H$p(class = "note", ADV_SELECTION_RULES),
      H$p(class = "note", "Models were fitted with drc::drm (binomial likelihood; responses as proportions with weights = number exposed) to the same observations, so AIC and BIC are comparable. LC values use drc::ED with absolute mortality levels; confidence limits use the delta method on the log scale. If the Pearson goodness-of-fit p-value is below het_sig, the covariance matrix is scaled by the heterogeneity factor and t(df) is used."),
      H$h2("Model comparison"), H$p(class = "note", FLAG_LEGEND), html_table(cmp, flags = adv_flags_comparison(res, cmp)),
      img("model_comparison_aic"), img("lc50_forest"),
      H$h2("Parameter estimates (selected model)"), html_table(pe, flags = adv_flags_parameters(pe)),
      H$h2("Goodness of fit"), html_table(gf, flags = adv_flags_gof(gf)),
      H$h2("Observed and predicted mortality (selected model)"), html_table(adv_tbl_observed_predicted(res)),
      H$h2("Lethal concentrations (LC10\u2013LC90; full LC1\u2013LC99 in the workbook and CSV)"),
      html_table(lf, flags = if (NROW(lf)) adv_flags_lc(res, lf)), img("lc10_lc90"), img("lc1_lc99"),
      H$h2("Warnings and log"), html_table(adv_tbl_log(res)),
      H$h2("Software"), html_table(res$versions)))
  htmltools::save_html(page, path)
  invisible(path)
}

write_adv_figures_zip <- function(res, zipfile, opts = ADV_PLOT_DEFAULTS, dpi = 300) {
  dir <- file.path(tempfile("fig_"), "figures"); dir.create(dir, recursive = TRUE)
  figs <- adv_figures(res, opts)
  for (nm in names(figs)) {
    save_plot_file(figs[[nm]][[1]], file.path(dir, paste0(nm, ".png")), "png", figs[[nm]][[2]], figs[[nm]][[3]], dpi)
    save_plot_file(figs[[nm]][[1]], file.path(dir, paste0(nm, ".tiff")), "tiff", figs[[nm]][[2]], figs[[nm]][[3]], dpi)
  }
  zip::zip(zipfile, files = list.files(dirname(dir), recursive = TRUE), root = dirname(dir))
  invisible(zipfile)
}

write_adv_package <- function(res, state, zipfile, opts = ADV_PLOT_DEFAULTS, dpi = 300) {
  dir <- file.path(tempfile("adv_"), "lc50_advanced"); dir.create(dir, recursive = TRUE)
  stem <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", res$prep$meta$experiment_name %||% ""))
  if (!nzchar(stem)) stem <- "analysis"
  write_adv_workbook(res, state, file.path(dir, paste0(stem, "_advanced_results.xlsx")))
  readr::write_csv(adv_tbl_lc(res), file.path(dir, paste0(stem, "_advanced_LC1_to_LC99.csv")), na = "NA")
  readr::write_csv(adv_tbl_comparison(res), file.path(dir, paste0(stem, "_model_comparison.csv")), na = "NA")
  write_adv_report(res, file.path(dir, paste0(stem, "_advanced_report.html")), opts)
  fz <- tempfile(fileext = ".zip"); write_adv_figures_zip(res, fz, opts, dpi); zip::unzip(fz, exdir = dir)
  zip::zip(zipfile, files = list.files(dirname(dir), recursive = TRUE), root = dirname(dir))
  invisible(zipfile)
}
