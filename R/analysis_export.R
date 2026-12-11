# ---------------------------------------------------------------------------
# Result tables (shared by the interface and the exports) and the complete
# downloadable analysis package.
# ---------------------------------------------------------------------------

fits_ok <- function(res) Filter(function(f) !is.null(f$summary), res$fits)

tbl_case_summary <- function(res) {
  pr <- res$prep; fd <- pr$fit
  used_rows <- sum(pr$rows$status == "used")
  data.frame(
    item = c("Original treatment rows", "Total exposed (used)", "Total deaths (used)",
             "Overall observed mortality (used, %)", "Control: exposed / dead", "Control mortality (%)", "Correction applied",
             sprintf("Tested concentration range (%s)", pr$unit)),
    value = c(pr$n_raw_rows, sum(fd$n), sum(fd$dead), round(100 * sum(fd$dead) / sum(fd$n), 4),
              sprintf("%g / %g", sum(pr$control$n), sum(pr$control$dead)), round(pr$control_mortality, 4),
              if (identical(pr$correction, "abbott")) "Abbott" else "None",
              sprintf("%s \u2013 %s", fmt_num(pr$tested_range[1]), fmt_num(pr$tested_range[2]))),
    stringsAsFactors = FALSE)
}

tbl_settings <- function(res) {
  s <- res$settings
  data.frame(setting = c("Models", "Concentration transformation", "Back-transformation",
                         "Confidence level", "Confidence-limit method", "Heterogeneity threshold (het_sig)",
                         "Lethal percentages", "Concentration unit",
                         "User exclusions", "Control rule", "Analysis time"),
             value = c(switch(s$models, both = "Probit and Logit", probit = "Probit", logit = "Logit"),
                       "log10(concentration)", "LC = 10^(log10 estimate)", sprintf("%g%%", 100 * s$conf_level),
                       if (s$conf_type == "fl") "Fiducial (Fieller; Finney 1971, eq. 4.35)" else "Delta method on the log10 scale",
                       format(s$het_sig),
                       "1 to 99", res$prep$unit,
                       if (NROW(s$exclusions)) paste(sprintf("%s (%s)", fmt_num(s$exclusions$concentration), s$exclusions$reason), collapse = "; ") else "None",
                       sprintf("\u2264 %g%% no correction; %g\u2013%g%% Abbott; > %g%% invalid",
                               CONTROL_RULE$no_correction_max, CONTROL_RULE$no_correction_max, CONTROL_RULE$max_accept, CONTROL_RULE$max_accept),
                       format(res$time, "%Y-%m-%d %H:%M:%S")),
             stringsAsFactors = FALSE)
}

tbl_model_summary <- function(res) {
  f <- fits_ok(res)
  if (!length(f)) return(data.frame())
  s <- do.call(rbind, lapply(f, `[[`, "summary"))
  s$status <- vapply(f, function(x) FIT_STATUS_LABELS[[x$status]], "")
  s
}

# Statistics as rows, models as columns (easier to read than one wide row).
tbl_model_summary_long <- function(res) {
  s <- tbl_model_summary(res)
  if (!nrow(s)) return(data.frame())
  labs <- c(status = "Estimation status", converged = "Converged", log_likelihood = "Log-likelihood", deviance = "Residual deviance",
            df_residual = "Residual df", null_deviance = "Null deviance", df_null = "Null df",
            lr_chisq = "Likelihood-ratio chi-square (slope)", lr_df = "LR df", lr_p = "LR p-value",
            aic = "AIC", bic = "BIC (n = concentrations)", pearson_chisq = "Pearson goodness-of-fit chi-square",
            pearson_df = "Pearson df", pearson_p = "Pearson p-value", heterogeneity_factor = "Heterogeneity factor h",
            heterogeneity_applied = "Heterogeneity factor applied", critical_value = "Critical value (z or t)",
            g = "g (Finney)", approximate_likelihood = "Likelihood approximate (Abbott)")
  out <- data.frame(statistic = unname(labs), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(s))) out[[s$model[i]]] <- vapply(names(labs), function(k) {
    v <- s[[k]][i]
    if (is.logical(v)) (if (v) "Yes" else "No") else if (is.numeric(v)) formatC(v, digits = 6, format = "g") else as.character(v)
  }, "")
  out
}

tbl_parameters <- function(res) {
  f <- fits_ok(res)
  if (!length(f)) return(data.frame())
  do.call(rbind, lapply(f, function(x) cbind(model = x$name, x$coefs)))
}

tbl_gof <- function(res) {
  s <- tbl_model_summary(res)
  if (!nrow(s)) return(data.frame())
  data.frame(model = s$model, test = "Pearson goodness-of-fit chi-square",
             chi_square = s$pearson_chisq, df = s$pearson_df, p_value = s$pearson_p,
             stringsAsFactors = FALSE)
}

tbl_observed_predicted <- function(res) {
  fd <- res$prep$fit
  out <- data.frame(concentration = fd$concentration, total_exposed = fd$n, total_dead = fd$dead,
                    total_alive = fd$alive, observed_pct = 100 * fd$p_obs, stringsAsFactors = FALSE)
  for (f in fits_ok(res)) out[[paste0(tolower(f$name), "_predicted_pct")]] <- f$diag$predicted_pct
  out
}

tbl_lc <- function(res, focus = FALSE) {
  f <- fits_ok(res)
  if (!length(f)) return(data.frame())
  d <- do.call(rbind, lapply(f, `[[`, "lc"))
  if (focus) d <- d[d$p %in% FOCUS_P, ]
  d <- d[, c("model", "p", "lc", "lower", "upper")]
  rownames(d) <- NULL
  d
}

tbl_exclusions <- function(res) {
  pr <- res$prep
  a <- if (nrow(pr$log)) data.frame(source = pr$log$stage, concentration = pr$log$concentration,
                                    row_id = "", item = pr$log$action, detail = pr$log$reason,
                                    stringsAsFactors = FALSE) else NULL
  ex <- pr$rows[pr$rows$status != "used", , drop = FALSE]
  b <- if (nrow(ex)) data.frame(source = "Row", concentration = ex$concentration, row_id = ex$row_id,
                                item = "Excluded", detail = ex$reason, stringsAsFactors = FALSE) else NULL
  m <- do.call(rbind, lapply(res$fits, function(f) if (length(f$messages))
    data.frame(source = paste(f$name, "model"), concentration = NA, row_id = "", item = "Warning",
               detail = f$messages, stringsAsFactors = FALSE)))
  out <- rbind(a, b, m)
  if (is.null(out)) data.frame(source = "", concentration = NA, row_id = "", item = "None",
                               detail = "No exclusions, transformations or warnings", stringsAsFactors = FALSE) else out
}


# ---------------------------------------------------------------------------
# Result flags: key results are shaded green when acceptable and red when
# they need attention (amber = completed with warnings). Each flag function
# returns a data frame with the same shape as the table ("" = no shading).
# ---------------------------------------------------------------------------
FLAG_COLOURS <- c(good = "#D3EFD9", bad = "#F8D7D5", warn = "#FCEBC7")
FLAG_ALPHA <- 0.05
FLAG_LEGEND <- paste(
  "Green = acceptable, red = needs attention, amber = completed with warnings.",
  "Criteria: Pearson goodness-of-fit p \u2265 0.05 (also applied to its X\u00b2); slope p < 0.05;",
  "likelihood-ratio p < 0.05; converged; no heterogeneity factor needed; g < 0.4;",
  "LC within the tested concentration range with both confidence limits estimable.")

empty_flags <- function(df) as.data.frame(lapply(df, function(x) rep("", length(x))), stringsAsFactors = FALSE,
                                          col.names = names(df), check.names = FALSE)
ok_bad <- function(cond) ifelse(is.na(cond), "", ifelse(cond, "good", "bad"))

flags_model_summary_long <- function(res, df) {
  fl <- empty_flags(df)
  if (!nrow(df)) return(fl)
  s <- tbl_model_summary(res)
  for (j in seq_len(nrow(s))) {
    col <- s$model[j]
    f <- res$fits[[tolower(col)]]
    set <- function(stat, v) fl[[col]][df$statistic == stat] <<- v
    set("Estimation status", switch(f$status, success = "good", warnings = "warn", "bad"))
    set("Converged", ok_bad(s$converged[j]))
    set("LR p-value", ok_bad(s$lr_p[j] < FLAG_ALPHA))
    set("Pearson goodness-of-fit chi-square", ok_bad(s$pearson_p[j] >= FLAG_ALPHA))
    set("Pearson p-value", ok_bad(s$pearson_p[j] >= FLAG_ALPHA))
    set("Heterogeneity factor applied", ok_bad(!s$heterogeneity_applied[j]))
    set("g (Finney)", ok_bad(s$g[j] < 0.4))
  }
  fl
}

flags_parameters <- function(df) {
  fl <- empty_flags(df)
  if (!nrow(df)) return(fl)
  slope <- grepl("^Slope", df$parameter)
  fl$p_value[slope] <- ok_bad(df$p_value[slope] < FLAG_ALPHA)
  fl
}

flags_gof <- function(df) {
  fl <- empty_flags(df)
  if (!nrow(df)) return(fl)
  v <- ok_bad(df$p_value >= FLAG_ALPHA)
  fl$chi_square <- v; fl$p_value <- v
  fl
}

flags_lc <- function(res, df) {
  fl <- empty_flags(df)
  if (!nrow(df)) return(fl)
  rng <- res$prep$tested_range
  fl$lc <- ifelse(is.finite(df$lc) & df$lc >= rng[1] & df$lc <= rng[2] & is.finite(df$lower) & is.finite(df$upper),
                  "good", "bad")
  fl
}

# Comparison table for display: values plus which cell is the better one.
tbl_comparison <- function(res) {
  cmp <- res$comparison
  if (is.null(cmp) || is.null(cmp$table)) return(NULL)
  cmp$table
}
COMPARISON_FOOTNOTE <- paste(
  "Green = the better value of the two models for that fit statistic (higher log-likelihood and Pearson p;",
  "lower deviance, Pearson X\u00b2, AIC and heterogeneity factor). LC50, its limits and the slope are estimates, not fit",
  "statistics, so they are not shaded. A better value on one statistic does not prove a model is correct.")
GREEN <- "#D3EFD9"

# ---------------------------------------------------------------------------
# Excel workbook (openxlsx). Numbers stay numeric; display formats only.
# ---------------------------------------------------------------------------
write_analysis_workbook <- function(res, state, path) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#EEF1F4", border = "bottom", wrapText = TRUE)
  num <- openxlsx::createStyle(numFmt = "0.0000")
  add <- function(name, df, note = NULL, flags = NULL) {
    openxlsx::addWorksheet(wb, name)
    r <- 1
    if (!is.null(note)) { openxlsx::writeData(wb, name, note, startRow = 1); r <- 3 }
    if (NROW(df)) {
      openxlsx::writeData(wb, name, df, startRow = r, headerStyle = hs)
      numcols <- which(vapply(df, function(x) is.numeric(x) && !is.integer(x), TRUE))
      if (length(numcols)) openxlsx::addStyle(wb, name, num, rows = r + seq_len(nrow(df)), cols = numcols,
                                              gridExpand = TRUE, stack = TRUE)
      if (!is.null(flags)) for (k in names(FLAG_COLOURS)) {
        st <- openxlsx::createStyle(fgFill = FLAG_COLOURS[[k]], textDecoration = if (k == "good") NULL else "bold")
        for (j in seq_along(df)) {
          rr <- which(flags[[j]] == k)
          if (length(rr)) openxlsx::addStyle(wb, name, st, rows = r + rr, cols = j, stack = TRUE)
        }
      }
      openxlsx::setColWidths(wb, name, cols = seq_along(df), widths = "auto")
      openxlsx::freezePane(wb, name, firstActiveRow = r + 1)
    }
    r
  }
  pr <- res$prep
  add("Original_Data", non_blank(state$treatments, "treatment"),
      "Raw treatment rows exactly as entered (text). The control is in Case_Summary.")
  prep_df <- pr$fit[, c("concentration", "log10_conc", "n", "dead", "alive", "observed_pct", "p_fit")]
  add("Prepared_Data", prep_df, "Data used for fitting: one binomial observation per concentration (rows with the same concentration summed). p_fit is the proportion actually fitted.")
  if (identical(pr$correction, "abbott"))
    add("Abbott_Correction", data.frame(concentration = pr$fit$concentration, observed_pct = pr$fit$observed_pct,
                                        control_pct = pr$control_mortality, corrected_pct = pr$fit$corrected_pct,
                                        fitted_pct = 100 * pr$fit$p_fit),
        "Corrected (%) = 100 x (Treatment - Control) / (100 - Control). Applied once; raw values are kept in Original_Data.")
  add("Case_Summary", tbl_case_summary(res))
  add("Model_Settings", tbl_settings(res))
  long <- tbl_model_summary_long(res)
  for (l in c("probit", "logit")) {
    nm <- paste0(LINKS[[l]], "_Summary")
    f <- res$fits[[l]]
    if (is.null(f)) add(nm, NULL, sprintf("%s was not selected for this analysis.", LINKS[[l]]))
    else if (is.null(f$summary)) add(nm, data.frame(status = FIT_STATUS_LABELS[[f$status]], reason = f$messages),
                                     sprintf("%s could not be fitted.", LINKS[[l]]))
    else {
      one <- data.frame(statistic = long$statistic, value = long[[LINKS[[l]]]])
      fl <- flags_model_summary_long(res, long)
      add(nm, rbind(one, data.frame(statistic = "Messages", value = paste(f$messages, collapse = " | "))), FLAG_LEGEND,
          flags = rbind(data.frame(statistic = "", value = fl[[LINKS[[l]]]]), data.frame(statistic = "", value = "")))
    }
  }
  cmp <- tbl_comparison(res)
  if (is.null(cmp)) add("Model_Comparison", NULL, if (is.null(res$comparison)) "Comparison requires both models to be selected and fitted."
                        else res$comparison$notes)
  else {
    r <- add("Model_Comparison", cmp[, c("statistic", "probit", "logit", "df")], COMPARISON_FOOTNOTE)
    green <- openxlsx::createStyle(fgFill = GREEN, textDecoration = "bold")
    for (i in which(cmp$better != "")) openxlsx::addStyle(wb, "Model_Comparison", green, rows = r + i,
                                                          cols = if (cmp$better[i] == "probit") 2 else 3, stack = TRUE)
    openxlsx::writeData(wb, "Model_Comparison", data.frame(notes = res$comparison$notes), startRow = r + nrow(cmp) + 2)
  }
  pe <- tbl_parameters(res)
  add("Parameter_Estimates", pe, FLAG_LEGEND, flags_parameters(pe))
  gf <- tbl_gof(res)
  add("Goodness_of_Fit", gf, paste("Pearson X2 assesses compatibility of a model with the data; it is not a test of Probit vs Logit.", FLAG_LEGEND),
      flags_gof(gf))
  add("Observed_Predicted", tbl_observed_predicted(res))
  lct <- tbl_lc(res)
  add("LC1_to_LC99", lct, sprintf("Concentrations in %s. NA = not estimable (see Exclusions_Warnings). Green LC = within the tested range with both limits estimable; red = extrapolated or limits not estimable.", pr$unit),
      flags_lc(res, lct))
  add("Exclusions_Warnings", tbl_exclusions(res))
  add("Session_Metadata", rbind(res$versions,
    data.frame(component = c("Analysis date", "Experiment", "Endpoint", "Exposure duration"),
               version = c(format(res$time, "%Y-%m-%d %H:%M:%S %Z"), pr$meta$experiment_name %||% "",
                           pr$meta$endpoint %||% "", paste(pr$meta$duration, pr$meta$duration_unit)))))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

# ---------------------------------------------------------------------------
# Self-contained HTML report (figures embedded as 300-dpi PNG).
# ---------------------------------------------------------------------------
fmt_cell <- function(x, digits = 4) if (is.numeric(x)) ifelse(is.na(x), "NA",
  formatC(signif(x, digits + 2), digits = digits, format = "fg", flag = "#")) else as.character(x)

html_table <- function(df, digits = 4, caption = NULL, flags = NULL) {
  if (!NROW(df)) return(htmltools::p(htmltools::em("Not available.")))
  style <- function(i, j) {
    if (is.null(flags)) return(NULL)
    k <- flags[[j]][i]
    if (!nzchar(k)) NULL else sprintf("background:%s;%s", FLAG_COLOURS[[k]], if (k == "good") "" else "font-weight:600")
  }
  htmltools::tags$table(class = "t",
    if (!is.null(caption)) htmltools::tags$caption(caption),
    htmltools::tags$thead(htmltools::tags$tr(lapply(names(df), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i)
      htmltools::tags$tr(lapply(seq_along(df), function(j) htmltools::tags$td(style = style(i, j), fmt_cell(df[[j]][i], digits)))))))
}

html_comparison <- function(cmp) {
  H <- htmltools::tags
  cell <- function(v, best) H$td(style = if (best) sprintf("background:%s;font-weight:600", GREEN), fmt_cell(v))
  H$table(class = "t",
    H$thead(H$tr(H$th("Statistic"), H$th("Probit"), H$th("Logit"), H$th("df"))),
    H$tbody(lapply(seq_len(nrow(cmp)), function(i) H$tr(H$td(cmp$statistic[i]),
      cell(cmp$probit[i], cmp$better[i] == "probit"), cell(cmp$logit[i], cmp$better[i] == "logit"),
      H$td(fmt_cell(cmp$df[i]))))))
}

plot_data_uri <- function(p, width = 7, height = 5) {
  f <- tempfile(fileext = ".png"); on.exit(unlink(f))
  save_plot_file(p, f, "png", width, height, dpi = 300)
  paste0("data:image/png;base64,", base64enc::base64encode(f))
}

write_analysis_report <- function(res, path, opts = DEFAULT_PLOT_OPTS) {
  pr <- res$prep; H <- htmltools::tags
  cards <- lapply(res$fits, function(x) {
    l <- if (!is.null(x$lc)) x$lc[x$lc$p == 50, ] else NULL
    H$div(class = "card", H$b(x$name), H$br(), FIT_STATUS_LABELS[[x$status]],
          if (!is.null(l)) H$p(sprintf("LC50 = %s %s (%g%% CI %s\u2013%s)", fmt_num(l$lc), pr$unit,
                                       100 * l$conf_level, fmt_num(l$lower), fmt_num(l$upper))))
  })
  figs <- analysis_figures(res, opts)
  cmp <- tbl_comparison(res)
  page <- htmltools::tags$html(
    H$head(H$meta(charset = "utf-8"), H$title("LC50/LD50 analysis report"),
           H$style(htmltools::HTML("body{font-family:system-ui,sans-serif;max-width:1050px;margin:2rem auto;color:#1C2733;line-height:1.45}
             h1{border-bottom:2px solid #1C2733}h2{margin-top:2rem;border-bottom:1px solid #D5DBE1}
             table.t{border-collapse:collapse;margin:.6rem 0 1.2rem;font-size:13px;font-variant-numeric:tabular-nums}
             table.t th{background:#EEF1F4;text-align:left;border-bottom:1px solid #8896a4;padding:4px 8px}
             table.t td{border-bottom:1px solid #E3E7EB;padding:3px 8px}caption{text-align:left;font-weight:600;padding:4px 0}
             .card{display:inline-block;border:1px solid #D5DBE1;padding:.6rem 1rem;margin:0 .6rem .6rem 0;vertical-align:top}
             img{width:100%;max-width:900px;display:block;margin:1rem 0}.note{color:#5B6B7A;font-size:13px}"))),
    H$body(
      H$h1("LC50/LD50 analysis report"),
      H$p(sprintf("%s \u2014 %s, exposure %s %s. Generated %s.", pr$meta$experiment_name %||% "Untitled experiment",
                  pr$meta$endpoint %||% "", pr$meta$duration %||% "", pr$meta$duration_unit %||% "",
                  format(res$time, "%Y-%m-%d %H:%M"))),
      H$div(cards),
      H$p(class = "note", "These results describe the fitted concentration\u2013response relationship for the tested organisms and conditions.",
          " They do not by themselves establish biological safety, toxicity classification or causality."),
      if (length(figs)) H$img(src = plot_data_uri(figs$concentration_response[[1]], figs$concentration_response[[2]],
                                                  figs$concentration_response[[3]])),
      H$h2("Settings"), html_table(tbl_settings(res)),
      H$h2("A. Case processing summary"), html_table(tbl_case_summary(res)),
      H$p(class = "note", FLAG_LEGEND),
      H$h2("B. Model summary"), {
        b <- tbl_model_summary_long(res); html_table(b, flags = flags_model_summary_long(res, b)) },
      H$h2("C. Parameter estimates"), { pe <- tbl_parameters(res); html_table(pe, flags = flags_parameters(pe)) },
      H$h2("D. Goodness of fit"),
      H$p(class = "note", "Pearson X\u00b2 tests compatibility between a model and the data; it is not a test of which model is better."),
      { gf <- tbl_gof(res); html_table(gf, flags = flags_gof(gf)) },
      H$h2("E. Observed and predicted mortality by concentration"), html_table(tbl_observed_predicted(res)),
      if (!is.null(cmp)) tagList_safe(H$h2("Probit vs Logit"), html_comparison(cmp),
                                      H$p(class = "note", COMPARISON_FOOTNOTE),
                                      H$ul(lapply(res$comparison$notes, H$li))),
      H$h2("F. Lethal concentrations (LC10\u2013LC90; full LC1\u2013LC99 in the workbook and CSV)"),
      { lf <- tbl_lc(res, focus = TRUE); html_table(lf, flags = flags_lc(res, lf)) },
      if (length(figs)) tagList_safe(H$img(src = plot_data_uri(figs$lc10_lc90[[1]], 7, 5)),
                                     H$img(src = plot_data_uri(figs$lc1_lc99[[1]], 7, 5))),
      H$h2("Exclusions, transformations and warnings"), html_table(tbl_exclusions(res))))
  htmltools::save_html(page, path)
  invisible(path)
}

tagList_safe <- function(...) htmltools::tagList(Filter(Negate(is.null), list(...)))

# ---------------------------------------------------------------------------
# Complete package (zip): workbook, LC CSV, report, figures, JSON.
# ---------------------------------------------------------------------------
write_analysis_package <- function(res, state, zipfile, opts = DEFAULT_PLOT_OPTS) {
  dir <- file.path(tempfile("lc50_"), "lc50_analysis"); dir.create(dir, recursive = TRUE)
  stem <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", res$prep$meta$experiment_name %||% ""))
  if (!nzchar(stem)) stem <- "analysis"
  write_analysis_workbook(res, state, file.path(dir, paste0(stem, "_results.xlsx")))
  readr::write_csv(tbl_lc(res), file.path(dir, paste0(stem, "_LC1_to_LC99.csv")), na = "NA")
  write_analysis_report(res, file.path(dir, paste0(stem, "_report.html")), opts)
  figs <- analysis_figures(res, opts)
  if (length(figs)) {
    fd <- file.path(dir, "figures"); dir.create(fd)
    for (nm in names(figs)) {
      save_plot_file(figs[[nm]][[1]], file.path(fd, paste0(nm, ".png")), "png", figs[[nm]][[2]], figs[[nm]][[3]], 300)
      save_plot_file(figs[[nm]][[1]], file.path(fd, paste0(nm, ".tiff")), "tiff", figs[[nm]][[2]], figs[[nm]][[3]], 300)
    }
  }
  jsonlite::write_json(list(settings = res$settings[c("models", "conf_level", "conf_type", "het_sig")],
                            exclusions = res$settings$exclusions, unit = res$prep$unit,
                            correction = res$prep$correction, control_mortality = res$prep$control_mortality,
                            prepared_data = res$prep$fit, transformations = res$prep$log),
                       file.path(dir, paste0(stem, "_prepared_data.json")), auto_unbox = TRUE, digits = NA, pretty = TRUE)
  writeLines(c("LC50/LD50 analysis package", "",
               "*_results.xlsx         complete results workbook (one sheet per table)",
               "*_LC1_to_LC99.csv      lethal concentrations with confidence limits",
               "*_report.html          full report with figures (open in a browser)",
               "*_prepared_data.json   data used for fitting and the settings (machine-readable)",
               "figures/               PNG and TIFF figures at 300 dpi"),
             file.path(dir, "README.txt"))
  zip::zip(zipfile, files = list.files(dirname(dir), recursive = TRUE), root = dirname(dir))
  invisible(zipfile)
}
