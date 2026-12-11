# ---------------------------------------------------------------------------
# Validate the 14 synthetic datasets with the application's REAL pipeline:
# CSV -> read_source() -> guess_mapping() -> apply_mapping() -> app state ->
# run_standard_analysis() / run_advanced_analysis().
# Run from the app root:  Rscript examples/synthetic/validate_synthetic_examples.R
# Exits with status 1 if any dataset FAILS (results are still written).
#
# Criteria
#  Standard (Probit vs Logit, same observations):
#    PASS          intended link has the lower AIC by >= 2 and acceptable fit (Pearson p >= 0.05)
#    INCONCLUSIVE  intended link has the lower AIC but by < 2
#    FAIL          otherwise
#  Advanced (all 12 drc candidates):
#    PASS          the app SELECTS the generating model, its fit is adequate, and every
#                  eligible competitor with the same or fewer free parameters is >= 2 AIC worse
#                  (more complex models that contain it are handled by the parsimony rule)
#    INCONCLUSIVE  selected, but a competitor with <= parameters is within 2 AIC
#    FAIL          a different model (or none) is selected
# ---------------------------------------------------------------------------
suppressMessages({ library(ggplot2); library(drc) })
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) if (!grepl("^R/mod_", f)) source(f)
dir <- file.path("examples", "synthetic")
manifest <- utils::read.csv(file.path(dir, "synthetic_manifest.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")

load_csv_state <- function(path) {
  st <- new_state(); st$meta$conc_unit <- "mg/L"
  src <- read_source(path)
  imp <- apply_mapping(src$data, guess_mapping(names(src$data)), src$text_typed, st)
  st$treatments <- imp$treatments; st$controls <- imp$controls; st$next_id <- imp$next_id
  st
}

margin_le <- function(a, id) {
  me <- a$fits[[id]]
  if (is.null(me) || is.null(me$aic) || !me$eligible) return(NA_real_)
  comp <- Filter(function(x) x$id != id && x$eligible && x$npar <= me$npar, a$fits)
  if (!length(comp)) return(Inf)
  min(vapply(comp, `[[`, 0, "aic")) - me$aic
}

results <- list()
for (i in seq_len(nrow(manifest))) {
  m <- manifest[i, ]
  st <- load_csv_state(file.path(dir, m$file))
  rd <- readiness(st, validate_dataset(st))
  if (!rd$analysis_allowed) stop(sprintf("%s: data are not ready for analysis (%s)", m$key, rd$label))
  if (m$mode == "standard") {
    r <- run_standard_analysis(st, ANALYSIS_DEFAULTS)
    s <- tbl_model_summary(r)
    intended <- if (m$generating_model == "LN.2") "Probit" else "Logit"
    other <- setdiff(c("Probit", "Logit"), intended)
    aic <- setNames(s$aic, s$model); bic <- setNames(s$bic, s$model); gof <- setNames(s$pearson_p, s$model)
    preferred <- names(which.min(aic)); delta <- aic[[other]] - aic[[intended]]
    status <- if (preferred == intended && delta >= 2 && gof[[intended]] >= 0.05) "PASS"
              else if (preferred == intended) "INCONCLUSIVE" else "FAIL"
    lc <- lapply(r$fits, function(f) f$lc[f$lc$p == 50, ])
    results[[m$key]] <- list(meta = m, mode = "standard", res = r, state = st, status = status, intended = intended,
      preferred = preferred, delta_aic = delta, aic = aic, bic = bic, gof = gof,
      lc50 = vapply(lc, `[[`, 0, "lc"), lower = vapply(lc, `[[`, 0, "lower"), upper = vapply(lc, `[[`, 0, "upper"),
      max_abs_resid = vapply(r$fits, function(f) max(abs(f$diag$pearson_residual)), 0),
      converged = vapply(r$fits, function(f) isTRUE(f$summary$converged), TRUE))
  } else {
    a <- suppressWarnings(run_advanced_analysis(st, ADV_DEFAULTS))
    id <- m$generating_model; sel <- a$selection$selected
    mg <- margin_le(a, id)
    status <- if (identical(sel, id) && a$fits[[id]]$status == "adequate" && is.finite(mg) && mg >= 2) "PASS"
              else if (identical(sel, id)) "INCONCLUSIVE" else "FAIL"
    results[[m$key]] <- list(meta = m, mode = "advanced", res = a, state = st, status = status, intended = id,
      selected = sel, best_aic = a$selection$best_aic, margin = mg,
      max_abs_resid = vapply(Filter(function(f) !is.null(f$diag), a$fits), function(f) max(abs(f$diag$pearson_residual)), 0))
  }
  cat(sprintf("%-7s %-9s generating %-6s -> %-12s %s\n", m$key, m$mode, m$generating_model,
              if (m$mode == "standard") paste("preferred", results[[m$key]]$preferred) else paste("selected", sel %||% "none"),
              results[[m$key]]$status))
}
summary <- data.frame(key = names(results), mode = vapply(results, `[[`, "", "mode"),
                      generating_model = vapply(results, function(x) x$meta$generating_model, ""),
                      status = vapply(results, `[[`, "", "status"), stringsAsFactors = FALSE)
saveRDS(list(results = results, summary = summary, time = Sys.time(),
             versions = rbind(analysis_versions(), data.frame(component = "drc", version = as.character(utils::packageVersion("drc"))))),
        file.path(dir, "validation_results.rds"))
utils::write.csv(summary, file.path(dir, "validation_summary.csv"), row.names = FALSE)
cat(sprintf("\nPASS %d | INCONCLUSIVE %d | FAIL %d (of %d)\n", sum(summary$status == "PASS"),
            sum(summary$status == "INCONCLUSIVE"), sum(summary$status == "FAIL"), nrow(summary)))
if (any(summary$status == "FAIL")) {
  message("VALIDATION FAILED for: ", paste(summary$key[summary$status == "FAIL"], collapse = ", "))
  quit(status = 1)
}
