# ---------------------------------------------------------------------------
# Single control with a fixed acceptance rule (CONTROL_RULE):
#   <= 5%        no correction
#   > 5%..20%    Abbott correction applied automatically
#   > 20%        data invalid (blocking)
# Corrected values are always computed from raw counts in a separate table;
# raw observations are never modified.
# ---------------------------------------------------------------------------

# Abbott's formula on percentages. Never truncates negatives. Returns NA (with
# a reason) when control mortality is 100% (division by zero).
abbott <- function(treatment_pct, control_pct) {
  stopifnot(length(control_pct) == 1)
  if (is.na(control_pct)) return(list(value = rep(NA_real_, length(treatment_pct)),
                                      reason = "control mortality unavailable"))
  if (control_pct >= 100) return(list(value = rep(NA_real_, length(treatment_pct)),
                                      reason = "control mortality is 100%; correction undefined"))
  list(value = 100 * (treatment_pct - control_pct) / (100 - control_pct),
       reason = NA_character_)
}

# status: "missing" | "ok" | "correctable" | "exceeds"
control_status <- function(rule = CONTROL_RULE, csum) {
  if (!NROW(csum)) return(list(status = "missing", reference = "control", mortality = NA_real_,
                               label = "Control data missing"))
  m <- csum$pooled_mortality[1]
  st <- if (m > rule$max_accept) "exceeds" else if (m > rule$no_correction_max) "correctable" else "ok"
  lab <- switch(st,
    ok = sprintf("Control mortality %.1f%% (\u2264 %g%%): no correction needed", m, rule$no_correction_max),
    correctable = sprintf("Control mortality %.1f%% (between %g%% and %g%%): Abbott correction will be applied",
                          m, rule$no_correction_max, rule$max_accept),
    exceeds = sprintf("Control mortality %.1f%% exceeds %g%%: the test is invalid", m, rule$max_accept))
  list(status = st, reference = "control", mortality = m, label = lab)
}

# The correction method follows directly from the control status.
resolve_correction <- function(rule = CONTROL_RULE, cstat) {
  switch(cstat$status,
    correctable = list(method = "abbott", why = sprintf(
      "Control mortality is between %g%% and %g%%, so Abbott correction is applied.",
      rule$no_correction_max, rule$max_accept)),
    ok = list(method = "none", why = sprintf(
      "Control mortality is %g%% or less, so no correction is needed.", rule$no_correction_max)),
    exceeds = list(method = "none", why = sprintf(
      "Control mortality is above %g%%: the data are invalid and cannot be analysed.", rule$max_accept)),
    list(method = "none", why = "Enter the control data first."))
}

# Side-by-side table of raw and corrected mortality per concentration.
correction_table <- function(cs, cstat, method) {
  if (!NROW(cs)) return(data.frame())
  out <- data.frame(
    concentration = cs$concentration,
    total_exposed = cs$total_exposed,
    total_dead = cs$total_dead,
    raw_mortality = cs$pooled_mortality,
    control_mortality = if (method == "abbott") cstat$mortality else NA_real_,
    corrected_mortality = NA_real_,
    note = "",
    stringsAsFactors = FALSE
  )
  if (method != "abbott") {
    out$note <- "No correction applied"
    return(out)
  }
  res <- abbott(out$raw_mortality, cstat$mortality)
  out$corrected_mortality <- res$value
  if (!is.na(res$reason)) out$note <- res$reason
  neg <- !is.na(out$corrected_mortality) & out$corrected_mortality < 0
  out$note[neg] <- "Negative: treatment mortality below control (kept as is, not truncated)"
  out
}

# Marks an analysis object as corrected. Refuses to correct twice.
apply_correction_flag <- function(analysis, method, control_mortality) {
  if (isTRUE(analysis$correction$applied))
    stop("Correction has already been applied to this analysis dataset; refusing to apply it twice.")
  analysis$correction <- list(applied = method != "none", method = method,
                              control_mortality = control_mortality)
  analysis
}

CORRECTION_USE_NOTE <- paste(
  "Corrected percentages are shown for reporting and review only.",
  "The analysis engine receives the original treatment and control counts,",
  "so background (control) mortality can be modelled explicitly, for example",
  "as a lower asymptote in drc or an Abbott-type likelihood in probit/logit.",
  "Corrected proportions are never treated as unmodified binomial counts."
)

# Read-only control summary table.
control_summary_table <- function(csum, cstat, rule = CONTROL_RULE) {
  if (!NROW(csum)) return(NULL)
  data.frame(
    Records = csum$n_records,
    `Total exposed` = csum$total_exposed,
    `Total dead` = csum$total_dead,
    `Pooled mortality (%)` = round(csum$pooled_mortality, 1),
    `Replicate mortality` = csum$replicate_mortalities,
    Result = switch(cstat$status,
      ok = sprintf("\u2264 %g%%: no correction", rule$no_correction_max),
      correctable = sprintf("%g\u2013%g%%: Abbott correction applied", rule$no_correction_max, rule$max_accept),
      exceeds = sprintf("> %g%%: test invalid", rule$max_accept), ""),
    check.names = FALSE, stringsAsFactors = FALSE)
}
