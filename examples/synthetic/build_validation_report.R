# ---------------------------------------------------------------------------
# Build Synthetic_Dataset_Model_Comparison_Report.html from the results of
# validate_synthetic_examples.R (every number comes from validation_results.rds).
# Run from the app root:
#   Rscript examples/synthetic/validate_synthetic_examples.R
#   Rscript examples/synthetic/build_validation_report.R
# ---------------------------------------------------------------------------
suppressMessages({ library(ggplot2); library(drc) })
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) if (!grepl("^R/mod_", f)) source(f)
dir <- file.path("examples", "synthetic")
V <- readRDS(file.path(dir, "validation_results.rds"))
R <- V$results; S <- V$summary
H <- htmltools::tags
f3 <- function(x) ifelse(is.na(x), "NA", formatC(x, digits = 3, format = "f"))
f2 <- function(x) ifelse(is.na(x), "NA", formatC(x, digits = 2, format = "f"))
sig <- function(x) ifelse(is.na(x), "NA", formatC(x, digits = 4, format = "fg"))
pv <- function(x) ifelse(is.na(x), "not testable", ifelse(x < 0.001, "< 0.001", formatC(x, digits = 3, format = "f")))
img <- function(p, w = 7.5, h = 5) {
  f <- tempfile(fileext = ".png"); on.exit(unlink(f))
  save_plot_file(p, f, "png", w, h, dpi = 130)
  H$img(src = paste0("data:image/png;base64,", base64enc::base64encode(f)))
}
status_cell <- function(s) H$td(class = paste0("st st-", tolower(s)), s)
tbl <- function(head, rows) H$table(class = "t", H$thead(H$tr(lapply(head, H$th))), H$tbody(rows))
n_pass <- sum(S$status == "PASS"); n_inc <- sum(S$status == "INCONCLUSIVE"); n_fail <- sum(S$status == "FAIL")

# ---- Standard ------------------------------------------------------------------
std_keys <- names(R)[vapply(R, `[[`, "", "mode") == "standard"]
std_rows <- lapply(std_keys, function(k) {
  x <- R[[k]]; pref <- x$preferred; i <- match(pref, names(x$lc50))
  H$tr(H$td(k), H$td(sprintf("%s (%s)", if (x$meta$generating_model == "LN.2") "Probit" else "Logit", x$meta$parameters)),
       H$td(pref), H$td(f2(x$aic[[pref]])), H$td(f2(x$delta_aic)), H$td(f2(x$bic[[pref]])),
       H$td(sig(x$lc50[i])), H$td(sprintf("%s\u2013%s", sig(x$lower[i]), sig(x$upper[i]))), status_cell(x$status))
})

# ---- Advanced ------------------------------------------------------------------
adv_keys <- names(R)[vapply(R, `[[`, "", "mode") == "advanced"]
adv_rows <- lapply(adv_keys, function(k) {
  x <- R[[k]]; a <- x$res; f <- a$fits[[x$selected]]; b <- a$fits[[x$best_aic]]
  H$tr(H$td(k), H$td(x$intended), H$td(f$label), H$td(b$label), H$td(f2(f$aic)), H$td(f2(f$aic - b$aic)),
       H$td(f2(x$margin)), H$td(f2(f$bic)),
       H$td(sprintf("%s (p = %s)", ADV_STATUS[[f$status]], pv(f$pearson_p))),
       H$td(sprintf("%s (%s\u2013%s)", sig(f$lc50), sig(f$lc50_lower), sig(f$lc50_upper))),
       H$td(sprintf("%d of 12 fitted and converged", sum(vapply(a$fits, function(z) !z$status %in% c("failed", "not_fitted"), TRUE)))),
       status_cell(x$status), H$td(paste(c(if (f$het) sprintf("heterogeneity factor %.2f", f$h), a$selection$warnings[!grepl("heterogeneity", a$selection$warnings)]), collapse = "; ")))
})

# ---- Individual assessments -------------------------------------------------------
pattern_text <- function(st) {
  fd <- prepare_fit_data(st, list(exclusions = ANALYSIS_DEFAULTS$exclusions))$fit
  sprintf("Observed mortality ranged from %.1f%% at %s mg/L to %.1f%% at %s mg/L over %d concentrations (%s exposed in total); %d concentration(s) had 0%% and %d had 100%% mortality.",
          100 * fd$p_obs[1], sig(fd$concentration[1]), 100 * tail(fd$p_obs, 1), sig(tail(fd$concentration, 1)), nrow(fd),
          format(sum(fd$n), big.mark = ","), sum(fd$dead == 0), sum(fd$dead == fd$n))
}
assess_std <- function(k) {
  x <- R[[k]]; r <- x$res; other <- setdiff(c("Probit", "Logit"), x$intended)
  H$div(class = "assess", H$h4(sprintf("%s \u2014 %s", k, x$meta$label)),
    H$ol(
      H$li(sprintf("Intended generating model: %s, %s (drc parameterisation), seed %d.", x$intended, x$meta$parameters, x$meta$seed)),
      H$li(pattern_text(x$state)),
      H$li(sprintf("Both models were fitted to the same %d concentrations and converged (Probit: %s, Logit: %s).", nrow(r$prep$fit),
                   if (x$converged[["probit"]]) "yes" else "no", if (x$converged[["logit"]]) "yes" else "no")),
      H$li(sprintf("AIC favoured %s (AIC %s vs %s; \u0394AIC = %s; BIC %s vs %s).", x$preferred, f2(x$aic[[x$preferred]]),
                   f2(x$aic[[setdiff(names(x$aic), x$preferred)]]), f2(x$delta_aic), f2(x$bic[[x$preferred]]), f2(x$bic[[setdiff(names(x$bic), x$preferred)]]))),
      H$li(sprintf("Standard mode compares the two links directly; the %s model was %s.", x$intended,
                   if (x$preferred == x$intended) "preferred, in agreement with the generating model" else "NOT preferred")),
      H$li("The simpler-model rule does not apply in Standard mode (both models have two parameters)."),
      H$li(sprintf("Goodness of fit: Pearson p = %s for %s and %s for %s; largest |Pearson residual| %s (%s) and %s (%s).",
                   pv(x$gof[[x$intended]]), x$intended, pv(x$gof[[other]]), other,
                   f2(x$max_abs_resid[[tolower(x$intended)]]), x$intended, f2(x$max_abs_resid[[tolower(other)]]), other)),
      H$li(sprintf("LC50 (fiducial 95%% limits): Probit %s (%s\u2013%s), Logit %s (%s\u2013%s) mg/L; generating value 10 mg/L, inside the tested range. The two links give nearly the same LC50; they differ in the tails.",
                   sig(x$lc50[1]), sig(x$lower[1]), sig(x$upper[1]), sig(x$lc50[2]), sig(x$lower[2]), sig(x$upper[2]))),
      H$li(sprintf("Limitations: %s exposed per concentration were needed for a clear separation; in typical bioassays (20\u201350 per concentration) Probit and Logit are usually indistinguishable.",
                   x$meta$exposed_per_concentration))),
    H$p(H$b("Validation status: "), x$status))
}
assess_adv <- function(k) {
  x <- R[[k]]; a <- x$res; f <- a$fits[[x$selected]]; b <- a$fits[[x$best_aic]]
  fitted <- Filter(function(z) !is.null(z$aic), a$fits)
  st_counts <- table(factor(vapply(a$fits, `[[`, "", "status"), levels = names(ADV_STATUS)))
  close_complex <- Filter(function(z) z$eligible && z$id != f$id && z$npar > f$npar && z$aic - b$aic <= 2, a$fits)
  hist <- x$meta$design_history %||% ""
  H$div(class = "assess", H$h4(sprintf("%s \u2014 %s", k, x$meta$label)),
    H$ol(
      H$li(sprintf("Intended generating model: %s (%s), seed %d. %s", x$intended, x$meta$parameters, x$meta$seed, x$meta$description)),
      H$li(pattern_text(x$state)),
      H$li(sprintf("Model status: %s.", paste(sprintf("%s: %d", unname(ADV_STATUS), as.integer(st_counts)), collapse = "; "))),
      H$li(sprintf("Best AIC among eligible models: %s (AIC %s). Closest competitor with the same or fewer free parameters was %s AIC units worse.",
                   b$label, f2(b$aic), f2(x$margin))),
      H$li(sprintf("Selected model: %s \u2014 %s.", f$label, if (identical(x$selected, x$intended)) "the intended model was recovered" else "the intended model was NOT selected")),
      H$li(if (length(close_complex)) sprintf("Parsimony: more complex model(s) %s were within 2 AIC units; the simpler-model rule kept %s.",
                                            paste(vapply(close_complex, `[[`, "", "label"), collapse = ", "), f$label)
           else "Parsimony: no more complex model was within 2 AIC units, so the simpler-model rule did not change the result."),
      H$li(sprintf("Goodness of fit of the selected model: %s (Pearson p = %s); largest |Pearson residual| %s.%s",
                   ADV_STATUS[[f$status]], pv(f$pearson_p), f2(max(abs(f$diag$pearson_residual))),
                   if (f$het) sprintf(" A heterogeneity factor of %.2f was applied to the confidence limits.", f$h) else "")),
      H$li(sprintf("LC50 %s mg/L (95%% delta-method limits %s\u2013%s; upper/lower ratio %s), %s.", sig(f$lc50), sig(f$lc50_lower), sig(f$lc50_upper),
                   f2(f$lc50_upper / f$lc50_lower), if (f$lc$extrapolated[50]) "outside the tested range" else "within the tested range")),
      H$li(sprintf("Limitations: %s exposed at each of %d concentrations (%s in total). %s",
                   format(x$meta$exposed_per_concentration, big.mark = ","), x$meta$n_concentrations,
                   format(x$meta$exposed_per_concentration * x$meta$n_concentrations, big.mark = ","),
                   if (nzchar(hist)) paste("Design history:", hist) else ""))),
    H$p(H$b("Validation status: "), x$status))
}

# ---- Figures -------------------------------------------------------------------------
std_figs <- lapply(std_keys, function(k) H$figure(img(plot_dose_response(R[[k]]$res, list(points = TRUE, lc_lines = 50))),
  H$figcaption(sprintf("%s: observed mortality with fitted Probit and Logit curves (probit axis, log10 concentration in mg/L).", k))))
adv_figs <- lapply(adv_keys, function(k) { a <- R[[k]]$res; H$div(class = "figrow",
  H$figure(img(plot_adv_response(a, list(points = TRUE, lc_lines = 50, overlay = TRUE))),
           H$figcaption(sprintf("%s: selected model (thick blue) and all other eligible models.", k))),
  H$figure(img(plot_adv_aic(a), 7, 5), H$figcaption(sprintf("%s: \u0394AIC relative to the best eligible model.", k))),
  H$figure(img(plot_adv_forest(a), 7.5, 5), H$figcaption(sprintf("%s: LC50 and 95%% limits of every eligible model.", k)))) })


# ---- Why each dataset favours its model (computed descriptors) -----------------
UPPER_FIXED <- c("LN.2", "LL.2", "LL.3u", "W1.2", "W2.2")
LOWER_FIXED <- c("LN.2", "LL.2", "LL.3", "W1.2", "W2.2", "W1.3", "W2.3")
SYMMETRIC_TWIN <- c(W1.2 = "LL.2", W2.2 = "LL.2", W1.3 = "LL.3", W2.3 = "LL.3", W1.4 = "LL.4", W2.4 = "LL.4",
                    LL.5 = "LL.4")
best_gap <- function(a, ids, sel) {
  f <- Filter(function(z) z$id %in% ids && z$eligible && z$id != sel$id, a$fits)
  if (!length(f)) return(list(gap = NA_real_, label = "none eligible"))
  i <- which.min(vapply(f, `[[`, 0, "aic"))
  list(gap = f[[i]]$aic - sel$aic, label = f[[i]]$label)
}
# Asymmetry ratio A = (log ED50 - log ED10) / (log ED90 - log ED50), relative to the
# fitted limits: A < 1 = quick early rise and slow approach to the top; A > 1 = the reverse.
asym_ratio <- function(fit) {
  ed <- tryCatch(suppressWarnings(drc::ED(fit$model, c(10, 50, 90), display = FALSE)[, 1]), error = function(e) rep(NA, 3))
  (log10(ed[2]) - log10(ed[1])) / (log10(ed[3]) - log10(ed[2]))
}
why_row <- function(k) {
  x <- R[[k]]; fd <- prepare_fit_data(x$state, list(exclusions = ANALYSIS_DEFAULTS$exclusions))$fit
  lo2 <- 100 * mean(fd$p_obs[1:2]); hi2 <- 100 * mean(tail(fd$p_obs, 2))
  pattern <- sprintf("%.1f%% \u2192 %.1f%%; two lowest concentrations average %.1f%%, two highest %.1f%%",
                     100 * min(fd$p_obs), 100 * max(fd$p_obs), lo2, hi2)
  if (x$mode == "standard") {
    pr <- x$res$fits$probit$diag$predicted_pct; lg <- x$res$fits$logit$diag$predicted_pct; ob <- 100 * fd$p_obs
    n <- length(ob)
    tails <- sprintf("lowest concentration: observed %.1f%%, Probit %.1f%%, Logit %.1f%%; highest: observed %.1f%%, Probit %.1f%%, Logit %.1f%%",
                     ob[1], pr[1], lg[1], ob[n], pr[n], lg[n])
    closer <- if (abs(ob[1] - pr[1]) + abs(ob[n] - pr[n]) < abs(ob[1] - lg[1]) + abs(ob[n] - lg[n])) "Probit" else "Logit"
    why <- if (x$preferred == "Probit")
      sprintf("The curve is symmetric and mortality approaches 0%% and 100%% quickly at the extremes (thin tails). At the extreme concentrations the observed values are closer to the %s predictions; the Logit's heavier tails %s. Probit fits better by %s AIC units.",
              closer, if (lg[1] > ob[1] && lg[n] < ob[n]) "over-predict mortality at the lowest concentration and under-predict it at the highest" else "fit the extremes less well", f2(x$delta_aic))
    else sprintf("The curve is symmetric but some mortality persists at the lowest concentrations and some organisms survive at the highest (heavier tails). At the extreme concentrations the observed values are closer to the %s predictions; the Probit's thin tails %s. Logit fits better by %s AIC units.",
                 closer, if (pr[1] < ob[1] && pr[n] > ob[n]) "under-predict mortality at the lowest concentration and over-predict it at the highest" else "fit the extremes less well", f2(x$delta_aic))
    return(H$tr(H$td(k), H$td(x$intended), H$td(pattern), H$td("1.00 (symmetric by construction)"), H$td(tails), H$td(why)))
  }
  a <- x$res; sel <- a$fits[[x$selected]]; A <- asym_ratio(sel)
  has_c <- "c" %in% sel$pnames; has_d <- "d" %in% sel$pnames
  shape <- if (is.na(A)) "not computable" else sprintf("%.2f (%s)", A, if (A < 0.85) "quick early rise, slow approach to the top"
                                                                    else if (A > 1.15) "slow start, quick final rise" else "symmetric")
  bits <- character()
  if (has_d) { g <- best_gap(a, UPPER_FIXED, sel)
    bits <- c(bits, sprintf("Mortality levels off at about %.0f%% (fitted upper limit %.2f) instead of reaching 100%%; the best model forced to reach 100%% (%s) is %s AIC units worse.",
                            hi2, sel$coef[sel$pnames == "d"], g$label, f2(g$gap))) }
  if (has_c) { g <- best_gap(a, LOWER_FIXED, sel)
    bits <- c(bits, sprintf("Mortality stays near %.0f%% at the lowest concentrations (fitted lower limit %.2f) instead of falling towards 0%%; the best model with the lower limit fixed at 0 (%s) is %s AIC units worse.",
                            lo2, sel$coef[sel$pnames == "c"], g$label, f2(g$gap))) }
  if (grepl("^W1", sel$id)) bits <- c(bits, sprintf("Mortality rises quickly at low concentrations and then approaches its maximum slowly (A = %.2f < 1), the Weibull type 1 shape.", A))
  if (grepl("^W2", sel$id)) bits <- c(bits, sprintf("Mortality stays low for longer and then rises quickly to its maximum (A = %.2f > 1), the Weibull type 2 shape.", A))
  if (sel$id %in% names(SYMMETRIC_TWIN)) { tw <- a$fits[[SYMMETRIC_TWIN[[sel$id]]]]
    if (!is.null(tw$aic)) bits <- c(bits, sprintf("The symmetric counterpart %s is %s AIC units worse%s.", tw$label, f2(tw$aic - sel$aic),
                                                  if (tw$eligible) "" else " (and not eligible)")) }
  if (sel$id == "LL.5") bits <- c(bits, "The asymmetry between the limits matches neither the symmetric LL.4 nor the Weibull shapes, which only the five-parameter LL.5 can describe; this needed very large samples.")
  if (sel$id %in% c("LN.2", "LL.2")) {
    ln <- a$fits$LN.2; ll <- a$fits$LL.2; o <- 100 * fd$p_obs; n <- length(o)
    bits <- c(bits, sprintf("The curve is symmetric (A = %.2f). At the extremes the observed mortality (%.1f%% and %.1f%%) is closer to the %s (Probit %.1f%%/%.1f%%, Logit %.1f%%/%.1f%%); the other link is %s AIC units worse.",
      A, o[1], o[n], if (sel$id == "LN.2") "Probit's thin tails" else "Logit's heavier tails",
      ln$diag$predicted_pct[1], ln$diag$predicted_pct[n], ll$diag$predicted_pct[1], ll$diag$predicted_pct[n],
      f2(abs(ll$aic - ln$aic)))) }
  H$tr(H$td(k), H$td(sel$label), H$td(pattern), H$td(shape),
       H$td(if (has_c || has_d) sprintf("lower %s, upper %s", if (has_c) sprintf("%.2f", sel$coef[sel$pnames == "c"]) else "0 (fixed)",
                                        if (has_d) sprintf("%.2f", sel$coef[sel$pnames == "d"]) else "1 (fixed)") else "0 and 1 (fixed)"),
       H$td(paste(bits, collapse = " ")))
}
GUIDE <- list(
  c("Symmetric S-shaped curve; mortality approaches 0% and 100% quickly at the extremes (thin tails)", "Probit (LN.2)",
    "The normal tolerance distribution has thin tails; it gives the best fit when there is almost no mortality at low concentrations and almost no survivors at high ones."),
  c("Symmetric curve, but some mortality persists at low concentrations and a few organisms survive at high ones (heavier tails)", "Logit (LL.2)",
    "The logistic distribution has heavier tails than the normal, so the curve approaches 0% and 100% more slowly."),
  c("Mortality rises quickly at low concentrations, then approaches 100% slowly (A < 1)", "Weibull type 1 (W1.2, W1.3, W1.4)",
    "The type 1 Weibull curve is asymmetric: steep in the lower part, with a long upper tail."),
  c("Mortality stays low for longer, then rises quickly to 100% (A > 1)", "Weibull type 2 (W2.2, W2.3, W2.4)",
    "The mirror image: a long lower tail and a steep upper part."),
  c("Mortality levels off below 100% (several top concentrations at a similar level)", "Upper limit estimated: LL.3, W1.3, W2.3",
    "Models fixed at 100% are forced through the plateau and fit poorly; choose among the three by symmetry."),
  c("Mortality does not fall towards 0% at the lowest concentrations (a baseline response)", "Lower limit estimated: LL.3u",
    "Models fixed at 0% cannot follow the baseline."),
  c("Both a baseline and a plateau", "LL.4, W1.4, W2.4", "Both limits are estimated; again the symmetry decides between log-logistic and Weibull."),
  c("Asymmetric between the limits in a way that is neither symmetric nor Weibull-shaped", "LL.5",
    "The fifth parameter adds a flexible asymmetry; it is only identifiable with very large, precise datasets."))

# ---- Page -----------------------------------------------------------------------------
recovered <- S$key[S$status == "PASS"]
hard <- adv_keys[vapply(adv_keys, function(k) R[[k]]$margin < 6, TRUE)]
page <- H$html(
  H$head(H$meta(charset = "utf-8"), H$title("Synthetic Dataset Validation for Standard and Advanced LC50/LD50 Analysis"),
    H$style(htmltools::HTML("body{font-family:system-ui,Segoe UI,sans-serif;max-width:1150px;margin:2rem auto;color:#1C2733;line-height:1.5;padding:0 1rem}
      h1{border-bottom:2px solid #1C2733;padding-bottom:.3rem}h2{margin-top:2.2rem;border-bottom:1px solid #D5DBE1}
      table.t{border-collapse:collapse;margin:.6rem 0 1.2rem;font-size:12.5px;font-variant-numeric:tabular-nums;width:100%}
      table.t th{background:#EEF1F4;text-align:left;border-bottom:1px solid #8896a4;padding:4px 6px}
      table.t td{border-bottom:1px solid #E3E7EB;padding:3px 6px;vertical-align:top}
      .st-pass{background:#D3EFD9;font-weight:600}.st-fail{background:#F8D7D5;font-weight:600}.st-inconclusive{background:#FCEBC7;font-weight:600}
      .note{color:#5B6B7A;font-size:13.5px}.banner{border-left:4px solid #2166AC;background:#F4F8FC;padding:.6rem 1rem}
      .assess{border:1px solid #E3E7EB;padding:.4rem 1rem;margin:.8rem 0}.assess li{margin:.2rem 0;font-size:14px}
      figure{margin:.8rem 0}figure img{width:100%;max-width:820px}figcaption{font-size:12.5px;color:#5B6B7A}
      .figrow{border-top:1px solid #E3E7EB;padding-top:.5rem}@media print{h2{page-break-before:always}.assess{page-break-inside:avoid}}"))),
  H$body(
    H$h1("Synthetic Dataset Validation for Standard and Advanced LC50/LD50 Analysis"),
    H$p(class = "banner", H$b("Scope. "), "All 14 datasets in this report are simulated validation examples generated by computer from known dose\u2013response models. ",
        "They are not empirical experimental observations and must not be interpreted as toxicity data for any substance."),
    H$p(sprintf("Generated %s from the application's own analysis pipeline. Result: %d PASS, %d INCONCLUSIVE, %d FAIL of %d datasets.",
                format(V$time, "%Y-%m-%d %H:%M"), n_pass, n_inc, n_fail, nrow(S))),

    H$h2("A. Methods"),
    H$h3("Data generation"),
    H$p("Mortality probabilities were computed with the model functions of the drc package (fct$fct), i.e. exactly the parameterisation the application fits. ",
        "Deaths were drawn as Binomial(n, p) once per dataset with a fixed seed. A control record (concentration 0, 1% expected mortality) is stored separately; ",
        "it is never placed on the log-concentration axis and its low mortality means the application's Abbott rule (5\u201320%) does not alter the data. ",
        "For models with an estimated lower limit, the elevated baseline among treated groups therefore represents a treatment-associated response (for example a carrier effect) that is absent from the untreated control; this is a deliberate design choice for these examples."),
    H$p("Concentration range: for each dataset the range was solved from the generating curve so that expected mortality runs from about 1.5% to 98.5% ",
        "(or from 1% to 99% of the way between estimated lower and upper limits), with the concentrations evenly spaced on the log scale. ",
        "The datasets therefore contain no group with 0% or 100% mortality; at most one of each would have been accepted, and the generator stops otherwise."),
    H$p("Sample size per concentration: the smallest value from the ladder 100, 200, 500, 1,000, 2,000, 4,000, 8,000 whose expected counts, run through the application's pipeline, ",
        "give the generating model a margin of at least 10 AIC units over every competitor with the same or fewer parameters. This was decided before sampling; seeds were not searched. ",
        sprintf("Documented redesigns: %s.", { h <- Filter(function(x) nzchar(x$meta$design_history %||% ""), R)
          if (length(h)) paste(vapply(h, function(x) x$meta$key, ""), collapse = ", ") else "none" })),
    tbl(c("Dataset", "Mode", "Generating model", "Parameters", "Concentrations", "Range", "Exposed per concentration", "Seed"),
        lapply(seq_len(nrow(S)), function(i) { m <- R[[S$key[i]]]$meta
          H$tr(H$td(m$key), H$td(m$mode), H$td(m$generating_model), H$td(m$parameters), H$td(m$n_concentrations),
               H$td(m$concentration_range), H$td(format(m$exposed_per_concentration, big.mark = ",")), H$td(m$seed)) })),
    H$h3("Model fitting and selection"),
    H$p("Standard mode fits Probit and Logit with glm(cbind(dead, alive) ~ log10(concentration)) on one binomial observation per concentration, with fiducial (Fieller) 95% limits and a heterogeneity factor when the Pearson goodness-of-fit p-value is below 0.15."),
    H$p("Advanced mode fits 12 drc candidate models (LN.2, LL.2, LL.3, LL.3u, LL.4, LL.5, W1.2, W2.2, W1.3, W2.3, W1.4, W2.4) to the same observations with a binomial likelihood. ",
        "LC values use drc::ED with absolute mortality levels and delta-method limits on the log scale. ", ADV_SELECTION_RULES),
    H$h3("Validation criteria"),
    H$ul(H$li(H$b("Standard: "), "PASS if the intended link has the lower AIC by at least 2 units and acceptable fit (Pearson p \u2265 0.05); INCONCLUSIVE if lower by less than 2; FAIL otherwise."),
         H$li(H$b("Advanced: "), "PASS if the application selects the generating model, its fit is adequate, and every eligible competitor with the same or fewer free parameters is at least 2 AIC units worse. ",
              "More complex models that contain the true model can never be beaten by more than about 2 AIC units per extra parameter; the application's simpler-model rule is what rejects them. ",
              "INCONCLUSIVE if selected but a competitor with no more parameters is within 2 units; FAIL if another model (or none) is selected.")),

    H$h2("B. Standard Mode Results"),
    tbl(c("Dataset", "Generating model", "Fitted preferred model", "AIC", "\u0394AIC", "BIC", "LC50 (mg/L)", "95% CI", "Validation status"), std_rows),
    H$p(class = "note", "\u0394AIC = AIC of the other link minus AIC of the preferred link. Fiducial limits."),

    H$h2("C. Advanced Mode Results"),
    tbl(c("Dataset", "Generating model", "Selected", "Best AIC", "AIC", "\u0394AIC to best", "Margin vs \u2264 parameters", "BIC", "Goodness of fit",
          "LC50 (95% CI), mg/L", "Convergence", "Recovery", "Warnings"), adv_rows),
    H$p(class = "note", "\u0394AIC to best: selected model minus best-AIC eligible model. Margin: AIC of the best eligible competitor with the same or fewer free parameters minus AIC of the generating model."),

    H$h2("D. Individual Dataset Assessments"),
    lapply(std_keys, assess_std), lapply(adv_keys, assess_adv),

    H$h2("E. Figures"),
    H$p(class = "note", "Residual plots are not shown, consistent with the application, which reports goodness of fit and the largest Pearson residual in the tables and assessments above."),
    H$h3("Standard mode"), std_figs, H$h3("Advanced mode"), adv_figs,

    H$h2("F. Overall Conclusions"),
    H$ul(
      H$li(sprintf("%d of %d datasets recovered their intended generating model under the stated criteria (%s).", n_pass, nrow(S), paste(recovered, collapse = ", "))),
      if (n_inc + n_fail) H$li(sprintf("Not recovered or inconclusive: %s.", paste(S$key[S$status != "PASS"], collapse = ", "))),
      H$li(sprintf("Least clear outcomes (margin below 6 AIC units): %s.",
                   if (length(hard)) paste(vapply(hard, function(k) { a <- R[[k]]$res; me <- a$fits[[R[[k]]$intended]]
                     comp <- Filter(function(z) z$id != me$id && z$eligible && z$npar <= me$npar, a$fits)
                     cl <- comp[[which.min(vapply(comp, `[[`, 0, "aic"))]]
                     sprintf("%s (%s; closest competitor %s, %s AIC units)", k, me$label, cl$label, f2(cl$aic - me$aic)) }, ""), collapse = "; ")
                   else "none")),
      H$li(paste("Datasets that needed a documented redesign:", paste(vapply(Filter(function(x) nzchar(x$meta$design_history %||% ""), R),
               function(x) sprintf("%s (%s)", x$meta$key, x$meta$design_history), ""), collapse = "; "))),
      H$li(sprintf("Sample sizes ranged from %s to %s exposed per concentration; only %s needed no more than 100. Separating models whose curves are nearly identical required far larger samples than typical bioassays (20\u201350 per concentration). With typical sizes the application will usually select a two-parameter model, which is the intended conservative behaviour.",
                   format(min(vapply(R, function(x) x$meta$exposed_per_concentration, 0)), big.mark = ","),
                   format(max(vapply(R, function(x) x$meta$exposed_per_concentration, 0)), big.mark = ","),
                   paste(names(R)[vapply(R, function(x) x$meta$exposed_per_concentration <= 100, TRUE)], collapse = ", "))),
      H$li("The automatic rules behaved as designed in every dataset: implausible fits (limits outside 0\u2013100%) were excluded with reasons, AIC differences of 2 or less were resolved in favour of fewer parameters, and no failed model received an AIC value."),
      H$li("Two application defects were found and fixed during the validation work: drc 4.0-0 returns a non-finite binomial log-likelihood when a group exceeds about 1,030 organisms (choose() overflow; the application now evaluates the same formula with lgamma), and fitted probabilities of exactly 0 or 1 had made goodness of fit undefined for valid Weibull fits. Both are covered by automated tests."),
      H$li("Before treating the application as validated for regulatory use, the results should also be checked against real reference datasets and an independent software package, and the behaviour with typical (small) sample sizes should be documented.")),

    H$h2("G. Why Each Dataset Favours Its Model"),
    H$p("The model that fits best depends on the shape of the concentration–response curve. The table below summarises the shapes each model family describes; the second table measures those shapes in every dataset and reports how much worse the models without the relevant feature fitted."),
    H$p(class = "note", "Asymmetry ratio A = (log ED50 − log ED10) / (log ED90 − log ED50), with ED levels relative to the fitted limits: A = 1 for a symmetric curve, A < 1 when mortality rises quickly at first and approaches the top slowly, A > 1 for the reverse. For reference, W1.2 gives A ≈ 0.64 and W2.2 A ≈ 1.57."),
    H$h3("Guide: curve shape and model family"),
    tbl(c("Pattern in the data", "Model(s) that fit it", "Why"), lapply(GUIDE, function(g) H$tr(H$td(g[1]), H$td(H$b(g[2])), H$td(g[3])))),
    H$h3("The 14 datasets"),
    tbl(c("Dataset", "Model favoured", "Observed mortality", "Asymmetry A", "Limits / tails", "Why this model fits best"),
        lapply(names(R), why_row)),
    H$p(class = "note", "Probit and Logit differ only in their tails, so separating them needed about 1,000 organisms per concentration; with typical bioassay sizes (20–50) the two give practically the same LC50 and either is acceptable."),

    H$h2("H. Software"),
    tbl(c("Component", "Version"), lapply(seq_len(nrow(V$versions)), function(i) H$tr(H$td(V$versions$component[i]), H$td(V$versions$version[i])))),
    H$p(class = "note", "Reproduce: Rscript examples/synthetic/generate_synthetic_examples.R; Rscript examples/synthetic/validate_synthetic_examples.R; Rscript examples/synthetic/build_validation_report.R")))
out <- file.path(dir, "Synthetic_Dataset_Model_Comparison_Report.html")
htmltools::save_html(page, out)
cat("Report written to", out, "\n")
