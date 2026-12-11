AS <- function(...) { s <- ADV_DEFAULTS; a <- list(...); s[names(a)] <- a; s }
arun <- function(conc, n, dead, ct = ct_df(50, 0), ...) suppressWarnings(run_advanced_analysis(state_with(tr_df(conc, n, dead), ct), AS(...)))
st_of <- function(r, id) r$fits[[id]]$status

test_that("LL.2 and LN.2 reproduce the Standard-mode Logit and Probit exactly", {
  conc <- c(0.5, 1, 2, 4, 8, 16); dead <- c(1, 3, 6, 11, 16, 19)
  a <- arun(conc, 20, dead, strategy = "compare", models = c("LL.2", "LN.2"))
  s <- run_standard_analysis(state_with(tr_df(conc, 20, dead), ct_df(50, 0)), ANALYSIS_DEFAULTS)
  expect_equal(a$fits$LL.2$lc50, s$fits$logit$lc$lc[50], tolerance = 1e-6)
  expect_equal(a$fits$LN.2$lc50, s$fits$probit$lc$lc[50], tolerance = 1e-6)
  expect_equal(a$fits$LL.2$loglik, s$fits$logit$summary$log_likelihood, tolerance = 1e-6)   # same likelihood constant
  expect_equal(a$fits$LN.2$aic, s$fits$probit$summary$aic, tolerance = 1e-5)
})

test_that("clean sigmoid: a simple adequate model is selected and the explanation matches", {
  a <- arun(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  sel <- selected_fit(a)
  expect_equal(sel$npar, 2)
  expect_equal(sel$status, "adequate")
  expect_match(a$selection$explanation[1], sel$label, fixed = TRUE)
  expect_true(a$comparison$selection[a$comparison$model == sel$label] == "Selected")
})

test_that("AIC/BIC use the same observations and the documented formulas", {
  a <- arun(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  fitted <- Filter(function(f) !is.null(f$aic), a$fits)
  expect_true(all(vapply(fitted, function(f) nrow(f$diag), 0) == 6))
  for (f in fitted) {
    expect_equal(f$aic, -2 * f$loglik + 2 * f$npar)
    expect_equal(f$bic, -2 * f$loglik + f$npar * log(6))
  }
})

test_that("0% and 100% observations are retained; zero never reaches log10()", {
  a <- arun(c(0.5, 1, 2, 4, 8, 16), 20, c(0, 0, 4, 12, 20, 20), ct = ct_df(20, 1))
  expect_equal(a$prep$fit$concentration, c(0.5, 1, 2, 4, 8, 16))
  expect_true(all(c(0, 20) %in% a$prep$fit$dead))
  expect_false(0 %in% a$prep$fit$concentration)
  expect_true(all(is.finite(a$prep$fit$log10_conc)))
  expect_false(is.na(a$selection$selected))
})

test_that("a zero-concentration control is reported separately, not modelled", {
  a <- arun(c(1, 2, 4, 8, 16), 20, c(2, 5, 10, 15, 19), ct = ct_df(20, 1))
  expect_equal(a$prep$control$n, 20)
  expect_false(any(a$prep$fit$concentration == 0))
})

test_that("few concentrations: complex models are not fitted (no fabricated results)", {
  a <- arun(c(1, 2, 4), 20, c(2, 10, 18))
  expect_equal(st_of(a, "LL.4"), "not_fitted"); expect_equal(st_of(a, "LL.5"), "not_fitted")
  expect_equal(st_of(a, "LL.3"), "not_fitted")
  expect_null(a$fits$LL.4$aic); expect_null(a$fits$LL.4$lc)
  expect_true(is.na(a$comparison$aic[a$comparison$model == "LL.4"]))
  expect_equal(selected_fit(a)$npar, 2)
})

test_that("overdispersion: heterogeneity factor widens the limits", {
  a <- arun(c(0.5, 1, 2, 4, 8, 16, 32, 64), 50, c(2, 12, 10, 28, 30, 40, 48, 49), strategy = "single", single = "LL.2")
  f <- a$fits$LL.2
  expect_true(f$het); expect_gt(f$h, 1)
  ed0 <- drc::ED(f$model, 0.5, type = "absolute", display = FALSE)
  expect_gt(f$lc$se[50], ed0[2])
  expect_true(any(grepl("heterogeneity", a$selection$warnings)))
})

test_that("plausibility: fitted limits outside 0-100% make a model ineligible, with the reason", {
  a <- arun(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  bad <- Filter(function(f) f$status == "implausible", a$fits)
  expect_gt(length(bad), 0)
  for (f in bad) expect_true(length(f$problems) > 0)
  expect_true(all(a$comparison$reason[a$comparison$selection == "Not eligible"] != ""))
})

test_that("a more flexible model is chosen when the data need it (plateau below 100%)", {
  a <- arun(c(1, 2, 4, 8, 16, 32, 64), 50, c(1, 6, 16, 26, 31, 32, 33))
  sel <- selected_fit(a)
  expect_gte(sel$npar, 3)
  expect_true(a$fits$LL.2$status %in% c("poor_fit", "implausible") || a$fits$LL.2$aic - sel$aic > 2)
  expect_lt(sel$coef[sel$pnames == "d"], 0.8)
})

test_that("simplest-model preference only when justified: explanation consistent with the numbers", {
  for (dat in list(list(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19)),
                   list(c(1, 2, 4, 8, 16, 32, 64), 50, c(1, 6, 16, 26, 31, 32, 33)))) {
    a <- arun(dat[[1]], dat[[2]], dat[[3]])
    sel <- selected_fit(a); best <- a$fits[[a$selection$best_aic]]
    if (sel$id != best$id) {
      expect_lte(sel$aic - best$aic, 2)
      expect_lt(sel$npar, best$npar)
      expect_equal(sel$status, "adequate")
      expect_match(a$selection$explanation[1], "instead of")
    }
    simpler_ok <- Filter(function(f) f$eligible && f$status == "adequate" && f$npar < sel$npar && f$aic - best$aic <= 2, a$fits)
    expect_length(simpler_ok, 0)          # no simpler adequate model within 2 AIC was skipped
  }
})

test_that("LC50 outside the tested range is flagged and explained", {
  a <- arun(c(1, 2, 4, 8), 30, c(1, 2, 4, 7), strategy = "single", single = "LL.2")
  f <- a$fits$LL.2
  expect_gt(f$lc50, 8)
  expect_true(f$lc$extrapolated[50])
  expect_match(paste(a$selection$explanation, collapse = " "), "outside the tested")
})

test_that("LC1 and LC99 are extrapolated with very wide limits, never invented", {
  a <- arun(c(2, 4, 8), 20, c(4, 10, 16), strategy = "single", single = "LL.2")
  lc <- a$fits$LL.2$lc
  expect_true(lc$extrapolated[1] && lc$extrapolated[99])
  expect_gt(lc$upper[99] / lc$lower[99], 3)
  expect_true(all(is.na(lc$lower[!is.finite(lc$lc)])))
})

test_that("levels a model cannot reach are NA with a status, not numbers", {
  a <- arun(c(1, 2, 4, 8, 16, 32, 64), 50, c(1, 6, 16, 26, 31, 32, 33), strategy = "single", single = "LL.3")
  lc <- a$fits$LL.3$lc
  d <- a$fits$LL.3$coef[a$fits$LL.3$pnames == "d"]
  expect_true(all(is.na(lc$lc[lc$p / 100 > d])))
  expect_true(all(lc$status[lc$p / 100 > d] == "not reachable by this model"))
})

test_that("failed or unusable models do not crash the analysis", {
  a <- arun(c(1, 2, 4, 8, 16), 20, c(18, 15, 10, 5, 2))            # mortality decreases
  expect_true(all(!vapply(a$fits, `[[`, TRUE, "eligible")))
  expect_true(is.na(a$selection$selected))
  expect_match(a$selection$explanation, "No model could be selected")
  expect_equal(nrow(a$comparison), nrow(ADV_MODELS))
  a2 <- arun(c(1, 2, 4, 8), 20, c(0, 0, 20, 20))                    # complete separation
  expect_equal(nrow(a2$comparison), nrow(ADV_MODELS))
})

test_that("invalid counts are refused before fitting; original data unchanged", {
  expect_error(run_advanced_analysis(state_with(tr_df(c(1, 2, 4), 20, c(1, 30, 9))), ADV_DEFAULTS), "not ready")
  st <- state_with(tr_df(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19)), ct_df(50, 0))
  before <- st
  suppressWarnings(run_advanced_analysis(st, ADV_DEFAULTS))
  expect_identical(st, before)
})

test_that("exports match the on-screen tables", {
  st <- state_with(tr_df(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19)), ct_df(50, 0))
  a <- suppressWarnings(run_advanced_analysis(st, ADV_DEFAULTS))
  w <- tempfile(fileext = ".xlsx"); write_adv_workbook(a, st, w)
  expect_setequal(openxlsx::getSheetNames(w), c("Original_Data", "Prepared_Data", "Model_Settings", "Case_Summary",
    "Model_Comparison", "Model_Parameters", "Goodness_of_Fit", "Observed_Predicted", "Residuals", "LC1_to_LC99",
    "Execution_Log", "Warnings", "Session_Metadata"))
  x <- openxlsx::read.xlsx(w, "Model_Comparison", startRow = 3)
  scr <- adv_tbl_comparison(a)
  expect_equal(x$model, scr$model)
  expect_equal(x$lc50, scr$lc50, tolerance = 1e-10)
  expect_equal(x$selection, scr$selection)
  lc <- openxlsx::read.xlsx(w, "LC1_to_LC99", startRow = 3)
  expect_equal(lc$lc, adv_tbl_lc(a)$lc, tolerance = 1e-10)
  z <- tempfile(fileext = ".zip"); write_adv_package(a, st, z)
  f <- zip::zip_list(z)$filename
  expect_true(any(grepl("model_comparison\\.csv$", f)) && any(grepl("advanced_report\\.html$", f)) &&
              any(grepl("figures/lc50_forest\\.tiff$", f)))
})

test_that("every advanced results table has one header per data column", {
  suppressMessages(library(shiny))
  a <- arun(c(0.5, 1, 2, 4, 8, 16), 20, c(1, 3, 6, 11, 16, 19))
  ws <- list(flagged_datatable(adv_tbl_comparison(a), adv_flags_comparison(a, adv_tbl_comparison(a))),
             flagged_datatable(adv_tbl_parameters(a), adv_flags_parameters(adv_tbl_parameters(a))),
             flagged_datatable(adv_tbl_gof(a), adv_flags_gof(adv_tbl_gof(a))),
             flagged_datatable(adv_tbl_observed_predicted(a)), flagged_datatable(adv_tbl_log(a)),
             flagged_datatable(adv_tbl_settings(a)), flagged_datatable(adv_model_guide()))
  for (w in ws) { h <- as.character(w$x$container); expect_equal(lengths(regmatches(h, gregexpr("<th>", h))), ncol(w$x$data)) }
})

test_that("goodness of fit is NA (never negative or shaded green) when fitted values leave 0-100%", {
  a <- arun(c(0.25, 0.5, 1, 2, 4, 8, 16), 30, c(1, 4, 13, 22, 28, 30, 30))
  for (f in Filter(function(x) !is.null(x$aic), a$fits)) {
    if (is.finite(f$pearson)) expect_gte(f$pearson, 0)
    bad_p <- any(f$diag$predicted_pct >= 100 | f$diag$predicted_pct <= 0)
    if (bad_p) { expect_true(is.na(f$pearson)); expect_true(is.na(f$pearson_p)) }
  }
  d <- adv_tbl_comparison(a); fl <- adv_flags_comparison(a, d)
  expect_true(all(fl$gof_p[is.na(d$gof_p)] == ""))
})

test_that("log-likelihood stays finite for large groups (drc 4.0-0 choose() overflow) and equals drc otherwise", {
  conc <- c(0.5, 1, 2, 4, 8, 16); p <- c(0.05, 0.15, 0.3, 0.55, 0.8, 0.95)
  big <- arun(conc, 2000, round(2000 * p), ct = ct_df(2000, 10))
  expect_true(all(vapply(Filter(function(f) !is.null(f$aic), big$fits), function(f) is.finite(f$loglik), TRUE)))
  expect_false(is.na(big$selection$selected))
  small <- arun(conc, 20, c(1, 3, 6, 11, 16, 19), strategy = "single", single = "LL.2")
  expect_equal(small$fits$LL.2$loglik, as.numeric(logLik(small$fits$LL.2$model)), tolerance = 1e-10)
})

test_that("fitted probabilities of exactly 0 or 1 keep a defined goodness of fit", {
  conc <- signif(10^seq(-0.5, 2.5, length.out = 16), 3)
  p <- 1 - exp(-exp(1.5 * (log(conc) - log(10))))           # W2.2, reaches 1 numerically
  a <- arun(conc, 100, round(100 * p), strategy = "single", single = "W2.2")
  f <- a$fits$W2.2
  expect_true(any(f$diag$predicted_pct >= 100 - 1e-9))
  expect_true(is.finite(f$pearson) && is.finite(f$pearson_p))
  expect_equal(f$status, "adequate")
})
