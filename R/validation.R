# ---------------------------------------------------------------------------
# Validation engine. Produces one data frame of messages:
#   severity  error | incomplete | warning | info
#   code      machine-readable rule id (used for grouping)
#   table     treatment | control | dataset
#   row_id    stable row identifier (or "" for dataset-level messages)
#   column    raw column key (or "")
#   concentration  numeric concentration when known
#   message   short, specific explanation
# Warnings never modify data.
# ---------------------------------------------------------------------------

new_msgs <- function() data.frame(severity = character(), code = character(),
                                  table = character(), row_id = character(),
                                  column = character(), concentration = numeric(),
                                  message = character(), stringsAsFactors = FALSE)

msg <- function(severity, code, table, message, row_id = "", column = "",
                concentration = NA_real_) {
  n <- max(length(row_id), length(message), 1)
  concentration <- as.numeric(concentration)
  if (length(concentration) != n) concentration <- rep(concentration[1], n)
  data.frame(severity = rep(severity, n), code = rep(code, n),
             table = rep(table, n), row_id = rep(row_id, length.out = n),
             column = rep(column, length.out = n),
             concentration = concentration,
             message = rep(message, length.out = n), stringsAsFactors = FALSE)
}

conc_list <- function(x) paste(fmt_num(sort(unique(x))), collapse = ", ")

# --- Row-level checks (shared by treatments and controls) ----------------
validate_count_cells <- function(d, table, strict) {
  out <- list()
  label <- function(i) if (table == "treatment") sprintf("Row %s (conc %s)", d$row_id[i],
                                                         ifelse(is_blank(d$concentration[i]), "?", d$concentration[i]))
                       else sprintf("Control row %d", as.integer(sub("^C", "", d$row_id[i])))
  live <- which(!d$blank)
  req_cols <- c(if (table == "treatment") "concentration", "total", "dead")
  for (i in live) {
    missing <- req_cols[vapply(req_cols, function(cl) is_blank(d[[cl]][i]), TRUE)]
    if (length(missing)) {
      sev <- if (strict) "error" else "incomplete"
      out[[length(out) + 1]] <- msg(sev, "missing_required", table,
        sprintf("%s: missing %s", label(i),
                paste(COL_LABELS[missing], collapse = ", ")),
        d$row_id[i], paste(missing, collapse = ","), d$conc_num[i])
    }
    # Header row pasted into data?
    vals <- tolower(trimws(c(d$concentration[i] %||% "", d$total[i], d$dead[i])))
    if (sum(vals %in% HEADER_WORDS) >= 2) {
      out[[length(out) + 1]] <- msg("error", "header_row", table,
        sprintf("%s looks like a pasted header row; delete it or check column alignment", label(i)),
        d$row_id[i], "", NA)
      next
    }
    # Total exposed
    if (!is_blank(d$total[i])) {
      t <- d$total_num[i]
      problem <- if (is.na(t)) sprintf("Total Exposed \"%s\" %s", d$total[i], explain_nonnumeric(d$total[i]))
        else if (!is_whole(t)) "Total Exposed must be a whole number"
        else if (t <= 0) "Total Exposed must be greater than zero"
        else NA
      if (!is.na(problem)) out[[length(out) + 1]] <- msg("error", "total_invalid", table,
        sprintf("%s: %s", label(i), problem), d$row_id[i], "total", d$conc_num[i])
    }
    # Dead
    if (!is_blank(d$dead[i])) {
      k <- d$dead_num[i]; t <- d$total_num[i]
      problem <- if (is.na(k)) sprintf("Dead \"%s\" %s", d$dead[i], explain_nonnumeric(d$dead[i]))
        else if (!is_whole(k)) "Dead must be a whole number"
        else if (k < 0) "Dead cannot be negative"
        else if (!is.na(t) && k > t) sprintf("Dead (%s) exceeds Total Exposed (%s)", fmt_num(k), fmt_num(t))
        else NA
      if (!is.na(problem)) out[[length(out) + 1]] <- msg("error", "dead_invalid", table,
        sprintf("%s: %s", label(i), problem), d$row_id[i], "dead", d$conc_num[i])
    }
    # Defensive: derived mortality must be within [0, 100]
    if (!is.na(d$mortality[i]) && (d$mortality[i] < 0 || d$mortality[i] > 100))
      out[[length(out) + 1]] <- msg("error", "impossible_mortality", table,
        sprintf("%s: derived mortality %.1f%% is impossible", label(i), d$mortality[i]),
        d$row_id[i], "dead", d$conc_num[i])
  }
  if (length(out)) do.call(rbind, out) else new_msgs()
}

validate_treatment_rows <- function(tr, meta, mode, strict, text_flags = character()) {
  d <- derive_rows(tr, "treatment")
  out <- list(validate_count_cells(d, "treatment", strict))
  live <- which(!d$blank)
  unit <- if (identical(meta$conc_unit, "Other")) meta$conc_unit_other else meta$conc_unit
  for (i in live) {
    raw <- d$concentration[i]
    if (!is_blank(raw)) {
      c0 <- d$conc_num[i]
      if (is.na(c0)) {
        if (tolower(trimws(raw)) %in% c("control", "ctrl", "untreated", "solvent", "c"))
          out[[length(out) + 1]] <- msg("error", "control_in_treatments", "treatment",
            sprintf("Row %s: \"%s\" is a control; enter it in the control table, not as a treatment", d$row_id[i], raw),
            d$row_id[i], "concentration")
        else
          out[[length(out) + 1]] <- msg("error", "conc_nonnumeric", "treatment",
            sprintf("Row %s: concentration \"%s\" %s", d$row_id[i], raw, explain_nonnumeric(raw)),
            d$row_id[i], "concentration")
      } else if (c0 < 0) {
        out[[length(out) + 1]] <- msg("error", "conc_negative", "treatment",
          sprintf("Row %s: concentration %s is negative", d$row_id[i], raw),
          d$row_id[i], "concentration", c0)
      } else if (c0 == 0) {
        out[[length(out) + 1]] <- msg("error", "control_in_treatments", "treatment",
          sprintf("Row %s: concentration 0 is reserved for the control; move it to the control table", d$row_id[i]),
          d$row_id[i], "concentration", c0)
      }
    }
    ru <- trimws(d$unit[i] %||% "")
    if (nzchar(ru) && !identical(ru, unit))
      out[[length(out) + 1]] <- msg("error", "unit_mismatch", "treatment",
        sprintf("Row %s: unit \"%s\" differs from the experiment unit \"%s\"; units are never converted automatically",
                d$row_id[i], ru, unit), d$row_id[i], "unit", d$conc_num[i])
  }
  # Replicate-specific checks
  if (mode == "replicate" && length(live)) {
    dl <- d[live, , drop = FALSE]
    miss_rep <- is_blank(dl$replicate_id)
    if (any(miss_rep))
      out[[length(out) + 1]] <- msg("warning", "replicate_id_missing", "treatment",
        sprintf("Row %s: replicate ID is missing", dl$row_id[miss_rep]),
        dl$row_id[miss_rep], "replicate_id", dl$conc_num[miss_rep])
    has <- !miss_rep & !is.na(dl$conc_num)
    if (any(has)) {
      key <- paste(dl$conc_num[has], tolower(trimws(dl$replicate_id[has])), sep = "\r")
      dup_keys <- unique(key[duplicated(key)])
      for (k in dup_keys) {
        idx <- which(has)[key == k]
        sig <- paste(dl$total_num[idx], dl$dead_num[idx], trimws(dl$exp_unit[idx]))
        exact <- length(unique(sig)) == 1
        txt <- sprintf("Replicate ID \"%s\" at concentration %s appears in rows %s",
                       dl$replicate_id[idx[1]], fmt_num(dl$conc_num[idx[1]]),
                       paste(dl$row_id[idx], collapse = ", "))
        if (exact)
          out[[length(out) + 1]] <- msg("error", "replicate_exact_duplicate", "treatment",
            paste0(txt, " with identical counts; this looks like a double entry and would be counted twice"),
            dl$row_id[idx], "replicate_id", dl$conc_num[idx])
        else
          out[[length(out) + 1]] <- msg("warning", "replicate_id_reused", "treatment",
            paste0(txt, " with different counts; give each replicate a distinct ID"),
            dl$row_id[idx], "replicate_id", dl$conc_num[idx])
      }
    }
  }
  # Numbers imported as text
  tf <- intersect(text_flags, d$row_id[live])
  if (length(tf))
    out[[length(out) + 1]] <- msg("info", "imported_as_text", "treatment",
      sprintf("Row %s: numbers were stored as text in the source file; confirm them", tf), tf, "")
  do.call(rbind, out)
}

# --- Concentration-series quality checks -------------------------------------
validate_series <- function(tr, mode, qc = QC_DEFAULTS) {
  out <- list()
  d <- derive_rows(tr, "treatment")
  ok <- usable_rows(d, "treatment")
  cs <- concentration_summary(tr, qc)
  if (!NROW(cs)) return(new_msgs())
  conc <- cs$concentration
  m <- cs$pooled_mortality
  W <- function(code, text, conc = NA, sev = "warning")
    out[[length(out) + 1]] <<- msg(sev, code, "dataset", text, "", "", conc)

  nc <- length(conc)
  if (nc < 2) W("insufficient_conc", sprintf(
    "Only %d positive concentration; at least two are needed to estimate a slope and LC50", nc))
  else if (nc < qc$min_distinct_conc) W("few_conc", sprintf(
    "Only %d distinct positive concentrations; %d or more are recommended", nc, qc$min_distinct_conc))

  if (all(m == 0)) W("all_zero", "All treatment concentrations show 0% mortality; an LC50 cannot be estimated reliably (it lies above the tested range)")
  else if (all(m == 100)) W("all_full", "All treatment concentrations show 100% mortality; an LC50 cannot be estimated reliably (it lies below the tested range)")
  else {
    if (all(m < 50)) W("below_50", "All observed mortalities are below 50%; the LC50 likely lies above the tested range (extrapolation)")
    if (all(m > 50)) W("above_50", "All observed mortalities are above 50%; the LC50 likely lies below the tested range (extrapolation)")
    inter <- m > 0 & m < 100
    if (!any(inter)) W("no_intermediate", "No intermediate responses (only 0% and 100%); the slope cannot be estimated and LC50 confidence limits will be unreliable")
    else if (sum(inter) < qc$min_intermediate_design)
      W("design_intermediate", sprintf(
        "Design guideline: %d concentration(s) with intermediate mortality (%s). Several informative concentrations around the LC50 improve precision; this is a recommendation, not a validity rule.",
        sum(inter), conc_list(conc[inter])), conc[inter], sev = "info")
    # Runs of endpoint responses
    lead0 <- which(cumprod(m == 0) == 1)
    if (length(lead0) >= 2) W("zero_run_low", sprintf(
      "0%% mortality at %d low concentrations (%s); all are used in the analysis",
      length(lead0), conc_list(conc[lead0])), conc[lead0], sev = "info")
    trail <- rev(seq_along(m))[seq_len(sum(cumprod(rev(m == 100))))]
    if (length(trail) >= 2) W("full_run_high", sprintf(
      "100%% mortality at %d high concentrations (%s); all are used in the analysis", length(trail), conc_list(conc[trail])), conc[trail], sev = "info")
  }
  # Non-monotonic pattern
  if (nc >= 2) {
    drops <- which(diff(m) < 0)
    for (j in drops) {
      dd <- m[j] - m[j + 1]
      W(if (dd >= qc$nonmono_drop_pp) "non_monotonic" else "non_monotonic_minor",
        sprintf("Mortality decreases from %.1f%% at %s to %.1f%% at %s", m[j], fmt_num(conc[j]),
                m[j + 1], fmt_num(conc[j + 1])),
        conc[c(j, j + 1)], sev = if (dd >= qc$nonmono_drop_pp) "warning" else "info")
    }
    ratio <- conc[-1] / conc[-nc]
    wide <- which(ratio > qc$max_adjacent_ratio)
    for (j in wide) W("wide_spacing", sprintf(
      "Concentrations %s and %s are %.0f-fold apart; the transition region may be poorly covered",
      fmt_num(conc[j]), fmt_num(conc[j + 1]), ratio[j]), conc[c(j, j + 1)])
  }
  small <- cs$total_exposed < qc$small_n_per_conc
  if (any(small)) W("small_n", sprintf(
    "Concentration %s has only %d exposed individuals in total", fmt_num(conc[small]),
    cs$total_exposed[small]), conc[small])

  # Per-concentration information
  for (j in which(m == 0 | m == 100)) W("endpoint_conc", sprintf(
    "Concentration %s: %s mortality in all records (kept as observed)", fmt_num(conc[j]),
    if (m[j] == 0) "0%" else "100%"), conc[j], sev = "info")

  # Duplicates / replicate structure
  if (mode == "grouped") {
    dup <- cs$n_records > 1
    if (any(dup)) W("duplicate_conc", sprintf(
      "Concentration %s appears in %d rows. This is allowed (e.g., separate batches). Rows are pooled for the summary and classical probit/logit; drc receives each row as its own binomial observation.",
      fmt_num(conc[dup]), cs$n_records[dup]), conc[dup], sev = "info")
  } else {
    hv <- cs$high_variability
    if (any(hv)) W("replicate_variability", sprintf(
      "Concentration %s: replicate mortality ranges %.0f\u2013%.0f%%%s; check for overdispersion or entry errors",
      fmt_num(conc[hv]), cs$min_replicate_mortality[hv], cs$max_replicate_mortality[hv],
      ifelse(is.na(cs$heterogeneity_p[hv]), "", sprintf(" (heterogeneity p = %.3g)", cs$heterogeneity_p[hv]))),
      conc[hv])
    uneq <- cs$unequal_sizes
    if (any(uneq)) W("unequal_sizes", sprintf(
      "Unequal replicate sizes at %s; pooled mortality and mean replicate mortality can differ",
      conc_list(conc[uneq])), conc[uneq], sev = "info")
  }
  # Order and possible entry mistakes
  dc <- d$conc_num[ok]
  if (length(dc) > 1 && is.unsorted(dc))
    W("unsorted", "Rows are not in ascending concentration order. Sorting is optional and never changes the analysis.", sev = "info")
  tot <- d$total_num[ok]
  if (length(tot) >= 3) {
    med <- stats::median(tot)
    odd <- which(tot > med * qc$total_outlier_factor | tot < med / qc$total_outlier_factor)
    for (j in odd) out[[length(out) + 1]] <- msg("warning", "possible_entry_error", "treatment",
      sprintf("Row %s: Total Exposed %s is far from the typical %s; possible entry mistake",
              d$row_id[ok][j], fmt_num(tot[j]), fmt_num(med)),
      d$row_id[ok][j], "total", dc[j])
  }
  if (length(out)) do.call(rbind, out) else new_msgs()
}

# --- Control (single, required, fixed 5% / 20% rule) -------------------------
validate_controls <- function(ctrl, rule, mode, strict) {
  d <- derive_rows(ctrl, "control")
  out <- list(validate_count_cells(d, "control", strict))
  live <- which(!d$blank)
  csum <- control_summary(ctrl)
  if (!length(live)) {
    out[[length(out) + 1]] <- msg(if (strict) "error" else "incomplete", "control_required", "control",
      "Control is required: enter Total Exposed and Dead for the control")
  }
  if (mode == "replicate" && length(live) > 1) {
    miss <- live[is_blank(d$replicate_id[live])]
    if (length(miss)) out[[length(out) + 1]] <- msg("warning", "replicate_id_missing", "control",
      sprintf("Control row %d: replicate ID is missing", as.integer(sub("^C", "", d$row_id[miss]))),
      d$row_id[miss], "replicate_id")
  }
  cstat <- control_status(rule, csum)
  if (cstat$status == "exceeds")
    out[[length(out) + 1]] <- msg("error", "control_invalid", "control",
      paste0(cstat$label, ". The data cannot be analysed; repeat the test or check the control counts."))
  else if (cstat$status == "correctable")
    out[[length(out) + 1]] <- msg("info", "control_correction", "control", paste0(cstat$label, "."))
  else if (cstat$status == "ok")
    out[[length(out) + 1]] <- msg("info", "control_ok", "control", paste0(cstat$label, "."))
  hv <- if (NROW(csum)) csum$high_variability else logical()
  if (any(hv)) out[[length(out) + 1]] <- msg("warning", "replicate_variability", "control",
    sprintf("Control: replicate mortality varies strongly (%.0f\u2013%.0f%%)",
            csum$min_replicate_mortality[hv], csum$max_replicate_mortality[hv]))
  do.call(rbind, out)
}

# --- Correction-related warnings ---------------------------------------------
validate_correction <- function(cs, rule, cstat) {
  rc <- resolve_correction(rule, cstat)
  if (rc$method == "abbott" && NROW(cs)) {
    below <- cs$pooled_mortality < cstat$mortality
    if (any(below)) return(msg("warning", "abbott_negative", "dataset",
      sprintf("Concentration %s: mortality %.1f%% is below control mortality %.1f%%; the corrected value is negative and is kept as is",
              fmt_num(cs$concentration[below]), cs$pooled_mortality[below], cstat$mortality),
      "", "", cs$concentration[below]))
  }
  new_msgs()
}

# --- Master entry point ---------------------------------------------------------
validate_dataset <- function(state, qc = QC_DEFAULTS) {
  strict <- isTRUE(state$options$strict)
  tr <- state$treatments
  m <- rbind(
    validate_treatment_rows(tr, state$meta, state$mode, strict, state$text_flags),
    validate_series(tr, state$mode, qc),
    validate_controls(state$controls, CONTROL_RULE, state$mode, strict)
  )
  cs <- concentration_summary(tr, qc)
  csum <- control_summary(state$controls, qc)
  cstat <- control_status(CONTROL_RULE, csum)
  m <- rbind(m, validate_correction(cs, CONTROL_RULE, cstat))
  if (nrow(m)) {
    m <- m[order(match(m$severity, SEVERITY_LEVELS)), , drop = FALSE]
    rownames(m) <- NULL
  }
  m
}

warning_hash <- function(msgs) {
  w <- msgs[msgs$severity == "warning", , drop = FALSE]
  paste(sort(paste(w$code, w$row_id, w$message)), collapse = "|")
}

# Overall readiness. "Ready" requires no blocking errors and no incomplete
# rows; warnings must have been reviewed (they never block on their own).
readiness <- function(state, msgs) {
  n_rows <- nrow(non_blank(state$treatments, "treatment"))
  cnt <- function(s) sum(msgs$severity == s)
  e <- cnt("error"); inc <- cnt("incomplete"); w <- cnt("warning")
  status <- if (n_rows == 0) "empty"
    else if (e > 0) "errors"
    else if (inc > 0) "editing"
    else if (w > 0 && !identical(state$reviewed_warnings, warning_hash(msgs))) "warnings"
    else "ready"
  list(status = status, label = unname(STATUS_LABELS[status]),
       analysis_allowed = n_rows > 0 && e == 0 && inc == 0,
       errors = e, incomplete = inc, warnings = w, info = cnt("info"))
}

# Per-row/per-cell flags sent to the grid for highlighting.
grid_flags <- function(msgs, table) {
  m <- msgs[msgs$table == table & nzchar(msgs$row_id), , drop = FALSE]
  if (!nrow(m)) return(structure(list(), names = character()))
  rank <- match(m$severity, SEVERITY_LEVELS)
  m <- m[order(rank), , drop = FALSE]
  out <- list()
  for (i in seq_len(nrow(m))) {
    id <- m$row_id[i]
    if (is.null(out[[id]])) out[[id]] <- list(row = m$severity[i], cells = list())
    for (cl in strsplit(m$column[i], ",", fixed = TRUE)[[1]]) {
      if (is.null(out[[id]]$cells[[cl]]))
        out[[id]]$cells[[cl]] <- list(sev = m$severity[i], msg = m$message[i])
      else
        out[[id]]$cells[[cl]]$msg <- paste(out[[id]]$cells[[cl]]$msg, m$message[i], sep = "\n")
    }
    if (!nzchar(m$column[i])) out[[id]]$rowmsg <- paste(c(out[[id]]$rowmsg, m$message[i]), collapse = "\n")
  }
  out
}

# Row-id sets used by the view filters.
rows_with <- function(msgs, table, severities) {
  unique(msgs$row_id[msgs$table == table & msgs$severity %in% severities & nzchar(msgs$row_id)])
}
