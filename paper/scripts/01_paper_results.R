# Paper results: verification against independent implementations, published
# benchmark values and real published datasets; timing. Run from the app root:
#   Rscript paper/scripts/01_paper_results.R
suppressMessages({ library(ggplot2); library(drc); library(MASS) })
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE)))
  if (!grepl("^R/(mod_|grid_widget|ui_)", f)) source(f)
source("tests/testthat/helper.R")
for (d in c("paper/results", "paper/data", "paper/figures")) dir.create(d, showWarnings = FALSE, recursive = TRUE)
OUT <- normalizePath(file.path("paper", "results"))
DAT <- normalizePath(file.path("paper", "data"))
set.seed(1)

# ---------------------------------------------------------------- datasets ---
# Each: treatments (conc, n, dead) and one control (n, dead). Datasets without a
# reported control get a zero-mortality control row, entered only because the app
# requires one; with 0% control mortality no correction is applied, so the row has
# no influence on any estimate (verified below by refitting without it).
bliss <- list(id = "Bliss_beetles", label = "Bliss (1935) flour beetles, CS2",
  source = "Bliss (1935); data as tabulated in Dobson & Barnett (2018)", unit = "mg/L",
  conc = 10^c(1.6907, 1.7242, 1.7552, 1.7842, 1.8113, 1.8369, 1.8610, 1.8839),
  n = c(59, 60, 62, 56, 63, 59, 62, 60), dead = c(6, 13, 18, 28, 52, 53, 61, 60),
  ctrl = c(60, 0), ctrl_reported = FALSE)
deg <- with(drc::deguelin, list(id = "Deguelin_aphids", label = "Deguelin on M. sanborni (Morgan 1992)",
  source = "drc::deguelin; Morgan (1992) Table 3.9", unit = "mg/L",
  conc = dose, n = n, dead = r, ctrl = c(50, 0), ctrl_reported = FALSE))
sel <- lapply(1:4, function(k) {
  d <- drc::selenium[drc::selenium$type == k, ]
  list(id = paste0("Selenium_type", k), label = sprintf("Selenium form %d (Jeske et al. 2009)", k),
       source = "drc::selenium; Jeske et al. (2009)", unit = "µg/L",
       conc = d$conc[d$conc > 0], n = d$total[d$conc > 0], dead = d$dead[d$conc > 0],
       ctrl = c(d$total[d$conc == 0], d$dead[d$conc == 0]), ctrl_reported = TRUE)
})
lam <- lapply(c("May", "June", "August", "September"), function(m) {
  d <- as.data.frame(ecotox::lamprey_tox); d <- d[d$month == m, ]
  t <- d[d$nominal_dose > 0, ]; c0 <- d[d$nominal_dose == 0, ]
  list(id = paste0("Lamprey_", m), label = sprintf("TFM on larval sea lamprey, %s (Hlina et al.)", m),
       source = "ecotox::lamprey_tox; Hlina et al. (2021)", unit = "mg/L",
       conc = t$dose, n = t$total, dead = t$response,
       ctrl = c(sum(c0$total), sum(c0$response)), ctrl_reported = TRUE)
})
DATASETS <- c(list(bliss), sel, lam, list(deg))
names(DATASETS) <- vapply(DATASETS, `[[`, "", "id")

as_state <- function(ds) state_with(tr_df(ds$conc, ds$n, ds$dead), ct_df(ds$ctrl[1], ds$ctrl[2]))
for (ds in DATASETS) {
  write.csv(data.frame(Record_Type = c("control", rep("treatment", length(ds$conc))),
                       Concentration = c(0, ds$conc), Exposed = c(ds$ctrl[1], ds$n),
                       Dead = c(ds$ctrl[2], ds$dead)),
            file.path(DAT, paste0(ds$id, ".csv")), row.names = FALSE)
}

# Data summary (Table 2 of the paper)
data_tab <- do.call(rbind, lapply(DATASETS, function(ds) data.frame(
  dataset = ds$id, description = ds$label, source = ds$source, unit = ds$unit,
  n_conc = length(unique(ds$conc)), n_rows = length(ds$conc), n_exposed = sum(ds$n),
  mortality_range = sprintf("%.0f-%.0f%%", 100 * min(ds$dead / ds$n), 100 * max(ds$dead / ds$n)),
  control = if (ds$ctrl_reported) sprintf("%d/%d (%.1f%%)", ds$ctrl[2], ds$ctrl[1], 100 * ds$ctrl[2] / ds$ctrl[1])
            else "not reported (0/n entered)",
  stringsAsFactors = FALSE)))
write.csv(data_tab, file.path(OUT, "T2_datasets.csv"), row.names = FALSE)

# ------------------------------------------------ 1. Standard verification ---
rel <- function(a, b) abs(a - b) / abs(b)
STD <- list(); ADV <- list()
verif <- list()
for (ds in DATASETS) {
  for (ct in c("fl", "dm")) {
    r <- run_standard_analysis(as_state(ds), modifyList(ANALYSIS_DEFAULTS, list(conf_type = ct)))
    if (ct == "fl") STD[[ds$id]] <- r
    fd <- r$prep$fit
    for (l in c("probit", "logit")) {
      f <- r$fits[[l]]; if (is.null(f$summary)) next
      lc50 <- f$lc[f$lc$p == 50, ]
      h <- f$summary$heterogeneity_factor; het <- f$summary$heterogeneity_applied
      # (a) MASS: glm + dose.p (Venables & Ripley)
      m <- glm(cbind(dead, alive) ~ log10_conc, binomial(l), data = fd)
      dp <- MASS::dose.p(m, p = 0.5)
      # (b) drc: LN.2 / LL.2 with absolute ED (Ritz et al. 2015)
      dm <- drm(dead / n ~ concentration, weights = n, data = fd, type = "binomial",
                fct = if (l == "probit") LN.2() else LL.2())
      ed <- ED(dm, 0.5, type = "absolute", display = FALSE)[1, 1]
      row <- data.frame(dataset = ds$id, model = f$name, ci = ct,
        b0 = f$b[1], b1 = f$b[2], lc50 = lc50$lc, lower = lc50$lower, upper = lc50$upper,
        het_applied = het, h = h, g = f$summary$g,
        lc50_MASS = 10^dp[1], relerr_MASS = rel(lc50$lc, 10^dp[1]),
        lc50_drc = ed, relerr_drc = rel(lc50$lc, ed), stringsAsFactors = FALSE)
      # (c) limits: delta method vs MASS SE (scaled by h and t(df) when heterogeneity applies);
      #     fiducial vs ecotox (logit; ecotox 1.4.4 LC_probit is not usable, see text)
      if (ct == "dm") {
        se <- attr(dp, "SE")[1] * if (het) sqrt(h) else 1
        crit <- if (het) qt(0.975, m$df.residual) else qnorm(0.975)
        ref <- 10^(dp[1] + c(-1, 1) * crit * se)
        row$ref_lower <- ref[1]; row$ref_upper <- ref[2]; row$ref_source <- "MASS::dose.p SE"
      } else if (f$summary$g < 1) {
        # ecotox 1.4.4: LC_probit errors when conf_type is supplied, so the default (fiducial) is used
        e <- suppressWarnings(if (l == "logit")
          ecotox::LC_logit(cbind(dead, alive) ~ log10(concentration), p = 50, data = fd, het_sig = 0.15, conf_level = 0.95)
          else ecotox::LC_probit((dead / n) ~ log10(concentration), p = 50, weights = n, data = fd, het_sig = 0.15, conf_level = 0.95))
        row$ref_lower <- e$LCL; row$ref_upper <- e$UCL; row$ref_source <- paste0("ecotox::LC_", l)
      } else { row$ref_lower <- NA; row$ref_upper <- NA; row$ref_source <- "" }
      row$relerr_limits <- max(rel(row$lower, row$ref_lower), rel(row$upper, row$ref_upper))
      verif[[length(verif) + 1]] <- row
    }
  }
}
verif <- do.call(rbind, verif); rownames(verif) <- NULL
write.csv(verif, file.path(OUT, "T3_verification_standard.csv"), row.names = FALSE)

# Advanced engine: LN.2 / LL.2 vs Standard engine (same likelihood) and vs drc ED absolute
adv_check <- list()
for (ds in DATASETS) {
  a <- run_advanced_analysis(as_state(ds), ADV_DEFAULTS); ADV[[ds$id]] <- a
  for (id in c("LN.2", "LL.2")) {
    fa <- a$fits[[id]]; fs <- STD[[ds$id]]$fits[[if (id == "LN.2") "probit" else "logit"]]
    adv_check[[length(adv_check) + 1]] <- data.frame(dataset = ds$id, model = id,
      lc50_adv = fa$lc50, lc50_std = fs$lc[fs$lc$p == 50, "lc"], relerr = rel(fa$lc50, fs$lc[fs$lc$p == 50, "lc"]),
      loglik_adv = fa$loglik, loglik_std = fs$summary$log_likelihood,
      abs_diff_loglik = abs(fa$loglik - fs$summary$log_likelihood))
  }
}
adv_check <- do.call(rbind, adv_check)
write.csv(adv_check, file.path(OUT, "T3b_verification_advanced_vs_standard.csv"), row.names = FALSE)

# Control row influence (datasets without a reported control): refit without it
noctrl <- do.call(rbind, lapply(DATASETS[!vapply(DATASETS, `[[`, NA, "ctrl_reported")], function(ds) {
  r <- STD[[ds$id]]
  d <- data.frame(x = log10(ds$conc), y = ds$dead, n = ds$n)
  m <- glm(cbind(y, n - y) ~ x, binomial("probit"), data = d)
  data.frame(dataset = ds$id, lc50_app = r$fits$probit$lc[r$fits$probit$lc$p == 50, "lc"],
             lc50_without_control = 10^(-coef(m)[1] / coef(m)[2]))
}))
write.csv(noctrl, file.path(OUT, "T3c_control_row_influence.csv"), row.names = FALSE)

# ------------------------------------- 2. Published benchmark: Bliss beetles ---
# Published maximum-likelihood values (Dobson & Barnett 2018, beetle mortality example;
# x = log10 dose). Complementary log-log on log dose = drc W2.2 (orientation reversed).
rb <- STD$Bliss_beetles; ab <- ADV$Bliss_beetles
bench <- data.frame(
  quantity = c("Logit b0", "Logit b1", "Logit deviance", "Probit b0", "Probit b1", "Probit deviance",
               "Cloglog (W2.2) deviance"),
  published = c(-60.72, 34.27, 11.23, -34.94, 19.73, 10.12, 3.45),
  app = c(rb$fits$logit$b, rb$fits$logit$summary$deviance, rb$fits$probit$b,
          rb$fits$probit$summary$deviance, ab$fits$W2.2$deviance))
bench$app_rounded <- round(bench$app, 2)
bench$agrees_to_2dp <- bench$app_rounded == bench$published
write.csv(bench, file.path(OUT, "T4_bliss_benchmark.csv"), row.names = FALSE)

# -------------------------------------------------- 3. Case-study summaries ---
std_tab <- do.call(rbind, lapply(names(STD), function(k) {
  r <- STD[[k]]
  do.call(rbind, lapply(c("probit", "logit"), function(l) {
    f <- r$fits[[l]]; s <- f$summary; x <- f$lc[f$lc$p == 50, ]
    data.frame(dataset = k, model = f$name, status = f$status, slope = f$b[2],
      lc50 = x$lc, lower = x$lower, upper = x$upper, pearson_chisq = s$pearson_chisq, df = s$pearson_df,
      gof_p = s$pearson_p, h = s$heterogeneity_factor, het_applied = s$heterogeneity_applied,
      g = s$g, aic = s$aic, control_correction = r$prep$correction, control_mortality = r$prep$control_mortality)
  }))
}))
write.csv(std_tab, file.path(OUT, "T5_standard_case_studies.csv"), row.names = FALSE)

adv_tab <- do.call(rbind, lapply(names(ADV), function(k) {
  a <- ADV[[k]]; s <- a$selection; f <- if (is.na(s$selected)) NULL else a$fits[[s$selected]]
  st <- vapply(a$fits, `[[`, "", "status")
  data.frame(dataset = k, selected = s$selected, best_aic = s$best_aic, best_bic = s$best_bic,
    n_adequate = sum(st == "adequate"), n_poor = sum(st == "poor_fit"), n_implausible = sum(st == "implausible"),
    n_failed = sum(st %in% c("failed", "not_fitted")),
    lc50 = f$lc50 %||% NA, lower = f$lc50_lower %||% NA, upper = f$lc50_upper %||% NA,
    gof_p = f$pearson_p %||% NA, explanation = paste(s$explanation, collapse = " "),
    warnings = paste(s$warnings, collapse = " "))
}))
write.csv(adv_tab, file.path(OUT, "T6_advanced_case_studies.csv"), row.names = FALSE)
for (k in names(ADV)) write.csv(ADV[[k]]$comparison, file.path(OUT, sprintf("S_adv_comparison_%s.csv", k)), row.names = FALSE)

# ------------------------------------------------------------- 4. Timing ---
tm <- do.call(rbind, lapply(DATASETS, function(ds) {
  st <- as_state(ds)
  ts <- replicate(5, system.time(run_standard_analysis(st, ANALYSIS_DEFAULTS))[["elapsed"]])
  ta <- replicate(3, system.time(suppressWarnings(run_advanced_analysis(st, ADV_DEFAULTS)))[["elapsed"]])
  data.frame(dataset = ds$id, n_rows = length(ds$conc), standard_median_s = median(ts), advanced_median_s = median(ta))
}))
write.csv(tm, file.path(OUT, "T7_timing.csv"), row.names = FALSE)

saveRDS(list(STD = STD, ADV = ADV, DATASETS = DATASETS), file.path(OUT, "paper_results.rds"))
writeLines(capture.output(sessionInfo()), file.path(OUT, "sessionInfo.txt"))
cat("max rel. error LC50 vs MASS:", signif(max(verif$relerr_MASS), 3),
    " vs drc:", signif(max(verif$relerr_drc), 3),
    " limits:", signif(max(verif$relerr_limits, na.rm = TRUE), 3), "\n")
cat("Advanced vs Standard LC50 max rel:", signif(max(adv_check$relerr), 3),
    " loglik max abs:", signif(max(adv_check$abs_diff_loglik), 3), "\n")
print(bench); print(adv_tab[, 1:12]); print(tm)
