S <- function(...) { s <- ANALYSIS_DEFAULTS; a <- list(...); s[names(a)] <- a; s }
run <- function(conc, n, dead, ct = ct_df(50, 0), ...) run_standard_analysis(state_with(tr_df(conc, n, dead), ct), S(...))
lc_at <- function(f, p) f$lc[f$lc$p == p, ]

# Expected deaths under a known probit model (rounded, large n): LC50 = 5, slope 3.
known <- function(link = "probit", lc50 = 5, slope = 3, n = 2000) {
  conc <- c(1, 2, 3.5, 5, 7, 10, 20)
  F <- if (link == "probit") pnorm else plogis
  list(conc = conc, n = n, dead = round(n * F(slope * (log10(conc) - log10(lc50)))))
}

test_that("LC50 recovers the true value from simulated data", {
  for (l in c("probit", "logit")) {
    k <- known(l)
    r <- run(k$conc, k$n, k$dead, models = l)
    expect_lt(abs(lc_at(r$fits[[l]], 50)$lc / 5 - 1), 0.01)
    expect_lt(abs(r$fits[[l]]$b[2] / 3 - 1), 0.03)
  }
})

test_that("LC estimates match MASS::dose.p (independent implementation)", {
  k <- list(conc = c(0.5, 1, 2, 4, 8, 16), n = 20, dead = c(1, 3, 6, 11, 16, 19))
  for (l in c("probit", "logit")) {
    r <- run(k$conc, k$n, k$dead, models = l, conf_type = "dm")
    m <- glm(cbind(dead, alive) ~ log10_conc, binomial(l), data = r$prep$fit)
    for (p in c(10, 50, 90)) {
      dp <- MASS::dose.p(m, p = p / 100)
      f <- lc_at(r$fits[[l]], p)
      expect_equal(f$log10_lc, unname(dp[1]), tolerance = 1e-8)
      # Delta-method limits = estimate +/- z * SE(log10 LC) when no heterogeneity factor is used
      expect_false(r$fits[[l]]$summary$heterogeneity_applied)
      z <- qnorm(0.975)
      expect_equal(log10(c(f$lower, f$upper)), unname(dp[1]) + c(-1, 1) * z * attr(dp, "SE")[1], tolerance = 1e-8)
    }
  }
})

test_that("fiducial limits match ecotox, with and without heterogeneity", {
  skip_if_not_installed("ecotox")
  cases <- list(list(conc = c(0.5, 1, 2, 4, 8, 16), n = 20, dead = c(1, 3, 6, 11, 16, 19)),
                list(conc = c(0.5, 1, 2, 4, 8, 16, 32, 64), n = 50, dead = c(2, 12, 10, 28, 30, 40, 48, 49)))
  for (k in cases) for (l in c("probit", "logit")) {
    r <- run(k$conc, k$n, k$dead, models = l)
    fd <- r$prep$fit
    fn <- if (l == "probit") ecotox::LC_probit else ecotox::LC_logit
    e <- suppressWarnings(fn(cbind(dead, alive) ~ log10(concentration), data = fd, p = c(10, 50, 90)))
    mine <- r$fits[[l]]$lc[r$fits[[l]]$lc$p %in% c(10, 50, 90), ]
    expect_lt(r$fits[[l]]$summary$g, 1)
    expect_equal(mine$lc, e$dose, tolerance = 1e-8)
    expect_equal(mine$lower, e$LCL, tolerance = 1e-8)
    expect_equal(mine$upper, e$UCL, tolerance = 1e-8)
  }
  r <- run(cases[[2]]$conc, cases[[2]]$n, cases[[2]]$dead, models = "probit")
  expect_true(r$fits$probit$summary$heterogeneity_applied)
  expect_gt(r$fits$probit$summary$heterogeneity_factor, 1)
})

test_that("when g >= 1 this module returns NA where ecotox returns impossible limits", {
  skip_if_not_installed("ecotox")
  k <- list(conc = c(0.5, 1, 2, 4, 8, 16), n = 50, dead = c(2, 20, 8, 40, 24, 49))
  r <- run(k$conc, k$n, k$dead, models = "probit")
  expect_gte(r$fits$probit$summary$g, 1)
  e <- suppressWarnings(ecotox::LC_probit(cbind(dead, alive) ~ log10(concentration), data = r$prep$fit, p = c(10, 50, 90)))
  expect_false(all(e$LCL < e$dose & e$dose < e$UCL))        # ecotox output does not bracket the estimate
  expect_true(all(is.na(r$fits$probit$lc$lower)))
})

test_that("LC1 to LC99 are complete, ordered, and limits bracket the estimate", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  for (f in r$fits) {
    expect_equal(f$lc$p, 1:99)
    expect_false(is.unsorted(f$lc$lc))
    ok <- !is.na(f$lc$lower)
    expect_true(all(f$lc$lower[ok] < f$lc$lc[ok] & f$lc$lc[ok] < f$lc$upper[ok]))
  }
  expect_equal(names(tbl_lc(r)), c("model", "p", "lc", "lower", "upper"))
})

test_that("single 0% and 100% concentrations are used directly", {
  r <- run(c(1, 2, 4, 8, 16), 20, c(0, 4, 10, 15, 20))
  expect_equal(nrow(r$prep$fit), 5)
  expect_true(all(c(0, 20) %in% r$prep$fit$dead))
  expect_equal(r$fits$probit$status, "success")
})

test_that("all concentrations are used, including several 0% and 100% concentrations", {
  r <- run(c(0.25, 0.5, 1, 2, 4, 8, 16), 20, c(0, 0, 1, 5, 12, 20, 20))
  expect_equal(r$prep$fit$concentration, c(0.25, 0.5, 1, 2, 4, 8, 16))
  expect_true(all(r$prep$rows$status == "used"))
  expect_false(any(grepl("ndpoint", r$prep$log$stage)))
  expect_true(r$fits$probit$b[2] > 0)
})

test_that("non-monotonic data are fitted and the poor fit is visible", {
  r <- run(c(1, 2, 4, 8, 16), 20, c(3, 0, 9, 14, 19))
  expect_equal(nrow(r$prep$fit), 5)
  expect_true(r$fits$probit$b[2] > 0)
  expect_lt(r$fits$probit$summary$pearson_p, 0.15)          # poor fit is visible
  expect_true(r$fits$probit$summary$heterogeneity_applied)
})

test_that("two concentrations: fit with zero residual df and no GOF test", {
  r <- run(c(2, 8), 20, c(5, 15))
  f <- r$fits$probit
  expect_equal(f$summary$df_residual, 0)
  expect_true(is.na(f$summary$pearson_p))
  expect_true(any(grepl("degrees of freedom are 0", f$messages)))
})

test_that("complete separation fails explicitly instead of returning numbers", {
  r <- run(c(1, 2, 4, 8), 20, c(0, 0, 20, 20))     # 0%, 0%, 100%, 100%
  expect_equal(r$fits$probit$status, "failed")
  expect_true(any(grepl("separation", r$fits$probit$messages)))
  expect_null(r$fits$probit$lc)
  expect_equal(nrow(tbl_lc(r)), 0)
})

test_that("negative slope is reported as a failed estimation", {
  r <- run(c(1, 2, 4, 8), 20, c(15, 10, 6, 2))
  expect_equal(r$fits$probit$status, "failed")
  expect_true(all(is.na(r$fits$probit$lc$lc)))
  expect_true(all(r$fits$probit$lc$status == "not estimable (non-positive slope)"))
})

test_that("LC50 outside the tested range is flagged as extrapolation", {
  r <- run(c(1, 2, 4, 8), 30, c(1, 2, 4, 7), models = "probit")
  l50 <- lc_at(r$fits$probit, 50)
  expect_gt(l50$lc, 8)
  expect_true(l50$extrapolated)
  expect_match(l50$status, "extrapolation")
  expect_equal(r$fits$probit$status, "warnings")
})

test_that("fiducial limits are NA (not invented) when g >= 1", {
  r <- run(c(1, 2, 4), 10, c(4, 5, 6), models = "probit")
  f <- r$fits$probit
  expect_gte(f$summary$g, 1)
  expect_true(all(is.na(f$lc$lower)))
  expect_match(f$lc$status[50], "undefined")
  expect_equal(f$status, "unreliable")
})

test_that("Abbott correction is applied once, from raw counts, with a documented limitation", {
  tr <- tr_df(c(0.5, 1, 2, 4, 8), 30, c(4, 9, 17, 25, 29)); ct <- ct_df(30, 3)   # control 10%
  st <- state_with(tr, ct)
  r <- run_standard_analysis(st, S(models = "probit"))
  pc <- (c(4, 9, 17, 25, 29) / 30 - 0.1) / 0.9
  expect_equal(r$prep$fit$p_fit, pc)
  m <- suppressWarnings(glm(pc ~ log10(c(0.5, 1, 2, 4, 8)), binomial("probit"), weights = rep(30, 5)))
  expect_equal(r$fits$probit$b, unname(coef(m)), tolerance = 1e-8)
  expect_identical(st$treatments, tr)                                # raw data untouched
  expect_true(r$fits$probit$summary$approximate_likelihood)
  expect_true(any(grepl("approximate", r$fits$probit$messages)))
  expect_true(any(r$prep$log$stage == "Abbott correction"))
})

test_that("negative Abbott-corrected values are set to 0 for fitting and logged", {
  r <- run_standard_analysis(state_with(tr_df(c(0.5, 1, 2, 4, 8), 30, c(2, 9, 17, 25, 29)), ct_df(30, 3)),
                             S(models = "probit"))
  expect_lt(r$prep$fit$corrected_pct[1], 0)
  expect_equal(r$prep$fit$p_fit[1], 0)
  expect_true(any(grepl("Set to 0", r$prep$log$action)))
})

test_that("user exclusions are applied and audited", {
  ex <- data.frame(concentration = 8, reason = "Container leaked", stringsAsFactors = FALSE)
  r <- run(c(1, 2, 4, 8, 16), 20, c(1, 5, 10, 15, 19), exclusions = ex)
  expect_false(8 %in% r$prep$fit$concentration)
  expect_true(any(r$prep$log$reason == "Container leaked"))
  expect_equal(r$prep$rows$reason[r$prep$rows$concentration == 8], "Container leaked")
})

test_that("both models use identical observations and the comparison declares no winner", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  expect_equal(r$fits$probit$diag$concentration, r$fits$logit$diag$concentration)
  txt <- paste(r$comparison$notes, collapse = " ")
  expect_match(txt, "same 6 concentrations")
  expect_match(txt, "not a test of which link")
  expect_false(grepl("better model is|winner", txt, ignore.case = TRUE))
})

test_that("analysis refuses data that are not ready or have an invalid control", {
  expect_error(run_standard_analysis(state_with(tr_df(c(1, 2, 4), 20, c(1, 30, 9))), S()), "not ready")
  expect_error(run_standard_analysis(state_with(tr_df(c(1, 2, 4), 20, c(1, 5, 9)), ct_df(20, 6)), S()), "not ready|control")
})

test_that("complete results package contains every required component", {
  st <- state_with(tr_df(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19)), ct_df(20, 2))
  r <- run_standard_analysis(st, S())
  z <- tempfile(fileext = ".zip")
  write_analysis_package(r, st, z)
  files <- zip::zip_list(z)$filename
  expect_true(any(grepl("results\\.xlsx$", files)))
  expect_true(any(grepl("LC1_to_LC99\\.csv$", files)))
  expect_true(any(grepl("report\\.html$", files)))
  expect_true(any(grepl("prepared_data\\.json$", files)))
  expect_true(any(grepl("figures/concentration_response\\.tiff$", files)))
  d <- tempfile(); zip::unzip(z, exdir = d)
  wb <- list.files(d, "results\\.xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(all(c("Original_Data", "Prepared_Data", "Abbott_Correction", "Case_Summary", "Model_Settings",
                    "Probit_Summary", "Logit_Summary", "Model_Comparison", "Parameter_Estimates",
                    "Goodness_of_Fit", "Observed_Predicted", "LC1_to_LC99",
                    "Exclusions_Warnings", "Session_Metadata") %in% openxlsx::getSheetNames(wb)))
  lc <- openxlsx::read.xlsx(wb, "LC1_to_LC99", startRow = 3)
  expect_equal(nrow(lc), 198)
  expect_true(is.numeric(lc$lc))                                     # numbers stay numeric
  csv <- readr::read_csv(list.files(d, "LC1_to_LC99\\.csv$", recursive = TRUE, full.names = TRUE), show_col_types = FALSE)
  expect_equal(csv$lc[csv$model == "Probit" & csv$p == 50], lc_at(r$fits$probit, 50)$lc, tolerance = 1e-10)
})

test_that("comparison marks the better value only for fit statistics", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  t <- r$comparison$table
  s <- tbl_model_summary(r)
  expect_true(all(t$better[t$statistic %in% c("LC50", "LC50 lower limit", "LC50 upper limit", "Slope")] == ""))
  expect_equal(t$better[t$statistic == "AIC"], if (s$aic[1] < s$aic[2]) "probit" else "logit")
  expect_equal(t$better[t$statistic == "Log-likelihood"], t$better[t$statistic == "AIC"])   # same df
  expect_equal(t$better[t$statistic == "Pearson GOF p-value"], if (s$pearson_p[1] > s$pearson_p[2]) "probit" else "logit")
  expect_equal(t$better[t$statistic == "Heterogeneity factor"], "")                         # both 1: tie
})

test_that("trimmed tables contain only the requested items", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  a <- tbl_case_summary(r)$item
  expect_false(any(c("Rows used (eligible)", "Rows excluded", "Concentration levels used in the models",
                     "Rows combined per concentration (max)") %in% a))
  expect_false(any(c("Endpoint filtering", "Response specification") %in% tbl_settings(r)$setting))
  b <- tbl_model_summary_long(r)$statistic
  expect_false(any(c("Concentrations (binomial observations)", "Organisms exposed") %in% b))
  expect_equal(unique(tbl_gof(r)$test), "Pearson goodness-of-fit chi-square")
  e <- names(tbl_observed_predicted(r))
  expect_false(any(c("rows", "unit", "mean_row_pct", "sd_row_pct", "corrected_pct") %in% e))
})

test_that("figures are written as PNG and TIFF in their own zip", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  z <- tempfile(fileext = ".zip"); write_figures_zip(r, z)
  f <- zip::zip_list(z)$filename
  expect_setequal(basename(f[grepl("\\.(png|tiff)$", f)]),
                  c(paste0(c("concentration_response", "lc1_lc99", "lc10_lc90"), ".png"),
                    paste0(c("concentration_response", "lc1_lc99", "lc10_lc90"), ".tiff")))
})

test_that("the report has no diagnostics or verification section and embeds 300-dpi figures", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  f <- tempfile(fileext = ".html"); write_analysis_report(r, f)
  h <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_false(grepl("Verification and software", h))
  expect_false(grepl("Pearson residual|Residual diagnostics|expected counts and residuals|Q\\u2013Q", h))
  expect_true(grepl("background:#D3EFD9", h))
  expect_equal(lengths(regmatches(h, gregexpr("data:image/png;base64", h))), 3)
})

test_that("key results are flagged green when acceptable and red when not", {
  good <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19), models = "probit")
  b <- tbl_model_summary_long(good); fb <- flags_model_summary_long(good, b)
  expect_equal(fb$Probit[b$statistic == "Pearson p-value"], "good")
  expect_equal(fb$Probit[b$statistic == "Converged"], "good")
  expect_equal(fb$Probit[b$statistic == "Heterogeneity factor applied"], "good")
  pe <- tbl_parameters(good)
  expect_equal(flags_parameters(pe)$p_value, c("", "good"))             # slope only
  gf <- tbl_gof(good); expect_equal(flags_gof(gf)$p_value, "good")
  lc <- tbl_lc(good); fl <- flags_lc(good, lc)
  expect_equal(fl$lc[lc$p == 50], "good")
  expect_equal(fl$lc[lc$p == 1], "bad")                                 # LC1 below tested range

  poor <- run(c(0.5, 1, 2, 4, 8, 16, 32, 64), 50, c(2, 12, 10, 28, 30, 40, 48, 49), models = "probit")
  b <- tbl_model_summary_long(poor); fb <- flags_model_summary_long(poor, b)
  expect_equal(fb$Probit[b$statistic == "Heterogeneity factor applied"], "bad")
  expect_equal(fb$Probit[b$statistic == "Pearson p-value"], if (poor$fits$probit$summary$pearson_p >= 0.05) "good" else "bad")
  flat <- run(c(1, 2, 4), 10, c(4, 5, 6), models = "probit")             # slope not significant
  expect_equal(flags_parameters(tbl_parameters(flat))$p_value[2], "bad")
  expect_true(all(flags_lc(flat, tbl_lc(flat))$lc == "bad"))           # limits not estimable
})

test_that("flags reach the report and the workbook", {
  st <- state_with(tr_df(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19)), ct_df(20, 0))
  r <- run_standard_analysis(st, S())
  f <- tempfile(fileext = ".html"); write_analysis_report(r, f)
  h <- paste(readLines(f, warn = FALSE), collapse = "")
  expect_true(grepl("background:#D3EFD9", h))
  bad <- run(c(1, 2, 4, 8), 30, c(1, 2, 4, 7), models = "probit")      # LC50 extrapolated
  f2 <- tempfile(fileext = ".html"); write_analysis_report(bad, f2)
  expect_true(grepl("background:#F8D7D5", paste(readLines(f2, warn = FALSE), collapse = "")))
  w <- tempfile(fileext = ".xlsx"); write_analysis_workbook(r, st, w)
  wb <- openxlsx::loadWorkbook(w)
  fills <- vapply(wb$styleObjects, function(x) x$style$fill$fillFg[[1]] %||% "", "")
  expect_true(any(grepl("D3EFD9", fills)) && any(grepl("F8D7D5", fills)))
})

test_that("plot options: points and LC20/LC50/LC80 lines", {
  r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  layers <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
  p1 <- plot_dose_response(r, list(points = TRUE, lc_lines = c(20, 50, 80)))
  p0 <- plot_dose_response(r, list(points = FALSE, lc_lines = numeric()))
  expect_true("GeomPoint" %in% layers(p1)); expect_false("GeomPoint" %in% layers(p0))
  expect_false("GeomVline" %in% layers(p0))
  vl <- p1$layers[[which(layers(p1) == "GeomVline")]]$data
  expect_equal(nrow(vl), 6)                                            # 3 levels x 2 models
  expect_equal(p1$labels$x, "Log Concentration (log\u2081\u2080 mg/L)")
  expect_equal(sort(unique(vl$p)), c(20, 50, 80))
})

test_that("every results table has exactly one header per data column", {
  suppressMessages(library(shiny))
  for (m in c("both", "probit")) {
    r <- run(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19), models = m)
    tabs <- list(tbl_case_summary(r), tbl_settings(r), tbl_observed_predicted(r), tbl_exclusions(r), r$prep$rows)
    flagged <- list(list(tbl_model_summary_long(r), flags_model_summary_long(r, tbl_model_summary_long(r))),
                    list(tbl_parameters(r), flags_parameters(tbl_parameters(r))),
                    list(tbl_gof(r), flags_gof(tbl_gof(r))),
                    list(tbl_lc(r, TRUE), flags_lc(r, tbl_lc(r, TRUE))))
    widgets <- c(lapply(tabs, flagged_datatable), lapply(flagged, function(x) flagged_datatable(x[[1]], x[[2]])))
    for (w in widgets) {
      html <- as.character(w$x$container)
      expect_equal(lengths(regmatches(html, gregexpr("<th>", html))), ncol(w$x$data))
    }
  }
})

test_that("LC status is computed per percentile, not copied from LC1", {
  r <- run(10^c(1.6907, 1.7242, 1.7552, 1.7842, 1.8113, 1.8369, 1.8610, 1.8839),
           c(59, 60, 62, 56, 63, 59, 62, 60), c(6, 13, 18, 28, 52, 53, 61, 60), models = "logit")
  lc <- r$fits$logit$lc
  expect_identical(lc$status[lc$p == 50], "within tested range")
  expect_identical(lc$status[lc$p == 1], "extrapolation (extreme percentile; very uncertain)")
  expect_equal(lc$extrapolated, grepl("^extrapolation", lc$status))
})
