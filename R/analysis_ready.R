# ---------------------------------------------------------------------------
# Analysis-ready dataset: the contract with the future Probit / Logit / drc
# modules. It is a new object built from raw data; raw tables are untouched.
#
# Structure:
#   ready            TRUE only when no blocking errors / incomplete rows
#   meta             metadata incl. unit and endpoint
#   observations     one row per usable treatment record (original counts)
#   controls         one row per usable control record (original counts)
#   reference_control  control type used as reference (or NA)
#   control_mortality  pooled reference control mortality (%)
#   correction       list(method, why, applied, table)  - table is display only
#   transformations  character vector describing every transformation
#   validation       messages at build time
# ---------------------------------------------------------------------------

build_analysis_dataset <- function(state, msgs = validate_dataset(state)) {
  rd <- readiness(state, msgs)
  d <- derive_rows(state$treatments, "treatment")
  ok <- usable_rows(d, "treatment")
  obs <- data.frame(row_id = d$row_id[ok], concentration = d$conc_num[ok],
                    n = d$total_num[ok], dead = d$dead_num[ok], stringsAsFactors = FALSE)
  dc <- derive_rows(state$controls, "control")
  okc <- usable_rows(dc, "control")
  ctrl <- data.frame(n = dc$total_num[okc], dead = dc$dead_num[okc], stringsAsFactors = FALSE)
  cs <- concentration_summary(state$treatments)
  csum <- control_summary(state$controls)
  cstat <- control_status(CONTROL_RULE, csum)
  rc <- resolve_correction(CONTROL_RULE, cstat)
  tx <- c(sprintf("Data mode: %s; %d usable treatment record(s) of %d entered.",
                  state$mode, sum(ok), sum(!d$blank)))
  tx <- c(tx, sprintf("Correction: %s. %s", rc$method, rc$why))
  analysis <- list(
    ready = rd$analysis_allowed,
    status = rd$label,
    meta = state$meta,
    mode = state$mode,
    observations = obs,
    controls = ctrl,
    reference_control = cstat$reference,
    control_mortality = cstat$mortality,
    control_status = cstat$status,
    correction = list(applied = FALSE, method = "none"),
    correction_table = correction_table(cs, cstat, rc$method),
    transformations = tx,
    validation = msgs,
    note = CORRECTION_USE_NOTE
  )
  apply_correction_flag(analysis, rc$method, if (rc$method == "abbott") cstat$mortality else NA_real_)
}

# Strict accessor for analysis modules: refuses data that is not ready.
get_analysis_input <- function(analysis) {
  if (!isTRUE(analysis$ready))
    stop("Dataset is not ready for analysis: resolve blocking errors and incomplete rows first.")
  if (!identical(analysis$control_status, "ok") && !identical(analysis$control_status, "correctable"))
    stop("Valid control data are required (control mortality must be 20% or less).")
  obs <- analysis$observations
  analysis$observations
}
