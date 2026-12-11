# ---------------------------------------------------------------------------
# Derived values. Raw text is parsed into numeric companions; nothing in the
# raw table is changed. Summaries are recomputed from scratch every time.
# ---------------------------------------------------------------------------

# Adds: conc_num, total_num, dead_num, alive, mortality, complete,
# valid_counts, blank. Alive/Mortality are only computed for valid counts.
derive_rows <- function(df, table = c("treatment", "control")) {
  table <- match.arg(table)
  data_cols <- if (table == "treatment") TREAT_DATA_COLS else CTRL_DATA_COLS
  n <- nrow(df)
  d <- df
  d$blank <- row_is_blank(df, data_cols)
  d$conc_num <- if (table == "treatment") parse_num(df$concentration) else rep(0, n)
  d$total_num <- parse_num(df$total)
  d$dead_num <- parse_num(df$dead)
  req_ok <- !is_blank(df$total) & !is_blank(df$dead)
  if (table == "treatment") req_ok <- req_ok & !is_blank(df$concentration)
  d$complete <- req_ok
  d$valid_counts <- !is.na(d$total_num) & !is.na(d$dead_num) &
    is_whole(d$total_num) & is_whole(d$dead_num) & d$total_num > 0 &
    d$dead_num >= 0 & d$dead_num <= d$total_num
  d$alive <- ifelse(d$valid_counts, d$total_num - d$dead_num, NA_real_)
  d$mortality <- ifelse(d$valid_counts, 100 * d$dead_num / d$total_num, NA_real_)
  d
}

# Rows usable for summaries: complete, valid counts, valid concentration.
usable_rows <- function(d, table = "treatment") {
  ok <- !d$blank & d$complete & d$valid_counts
  if (table == "treatment") ok <- ok & !is.na(d$conc_num) & d$conc_num > 0
  ok
}

# Pearson chi-square test of homogeneity of mortality across replicates.
# Returns NA when not calculable (fewer than 2 records, or all-0/all-100).
replicate_heterogeneity_p <- function(dead, total) {
  if (length(dead) < 2) return(NA_real_)
  p <- sum(dead) / sum(total)
  if (p <= 0 || p >= 1) return(NA_real_)
  e1 <- total * p
  e0 <- total * (1 - p)
  x2 <- sum((dead - e1)^2 / e1 + ((total - dead) - e0)^2 / e0)
  stats::pchisq(x2, df = length(dead) - 1, lower.tail = FALSE)
}

summarise_group <- function(dead, total, qc = QC_DEFAULTS) {
  rep_m <- 100 * dead / total
  het_p <- replicate_heterogeneity_p(dead, total)
  rng <- if (length(rep_m)) max(rep_m) - min(rep_m) else NA_real_
  data.frame(
    n_records = length(dead),
    total_exposed = sum(total),
    total_dead = sum(dead),
    pooled_mortality = 100 * sum(dead) / sum(total),
    mean_replicate_mortality = mean(rep_m),
    sd_replicate_mortality = if (length(rep_m) >= 2) stats::sd(rep_m) else NA_real_,
    min_replicate_mortality = min(rep_m),
    max_replicate_mortality = max(rep_m),
    heterogeneity_p = het_p,
    high_variability = length(rep_m) >= 2 &&
      ((!is.na(het_p) && het_p < qc$rep_heterogeneity_p) ||
         (!is.na(rng) && rng >= qc$rep_range_pp)),
    unequal_sizes = length(unique(total)) > 1,
    stringsAsFactors = FALSE
  )
}

# Concentration summary for treatments. Pooled mortality = 100*sum(dead)/sum(n);
# mean replicate mortality = arithmetic mean of per-record percentages.
concentration_summary <- function(treatments, qc = QC_DEFAULTS) {
  d <- derive_rows(treatments, "treatment")
  ok <- usable_rows(d, "treatment")
  if (!any(ok)) return(data.frame())
  d <- d[ok, , drop = FALSE]
  groups <- split(seq_len(nrow(d)), d$conc_num)
  rows <- lapply(names(groups), function(k) {
    i <- groups[[k]]
    s <- summarise_group(d$dead_num[i], d$total_num[i], qc)
    n_rep_ids <- sum(!is_blank(d$replicate_id[i]))
    cbind(data.frame(concentration = as.numeric(k), stringsAsFactors = FALSE), s,
          data.frame(n_replicate_ids = n_rep_ids,
                     row_ids = paste(d$row_id[i], collapse = ","),
                     stringsAsFactors = FALSE))
  })
  out <- do.call(rbind, rows)
  out <- out[order(out$concentration), , drop = FALSE]
  rownames(out) <- NULL
  out
}

control_summary <- function(controls, qc = QC_DEFAULTS) {
  d <- derive_rows(controls, "control")
  ok <- usable_rows(d, "control")
  if (!any(ok)) return(data.frame())
  d <- d[ok, , drop = FALSE]
  groups <- list(control = seq_len(nrow(d)))       # one control group
  out <- do.call(rbind, lapply(names(groups), function(k) {
    i <- groups[[k]]
    s <- summarise_group(d$dead_num[i], d$total_num[i], qc)
    cbind(data.frame(control_type = k, stringsAsFactors = FALSE), s,
          data.frame(replicate_mortalities = paste(
            sprintf("%s: %s%%", ifelse(is_blank(d$replicate_id[i]), d$row_id[i],
                                       d$replicate_id[i]),
                    fmt_pct(d$mortality[i])), collapse = "; "),
            row_ids = paste(d$row_id[i], collapse = ","),
            stringsAsFactors = FALSE))
  }))
  rownames(out) <- NULL
  out
}

# Overall concentration-range status for the dashboard.
range_status <- function(cs) {
  if (!NROW(cs)) return(list(code = "none", label = "No usable treatment data"))
  m <- cs$pooled_mortality
  if (all(m == 0)) return(list(code = "all_zero", label = "All 0% \u2014 LC50 above range"))
  if (all(m == 100)) return(list(code = "all_full", label = "All 100% \u2014 LC50 below range"))
  if (all(m < 50)) return(list(code = "below", label = "All < 50% \u2014 LC50 likely above range"))
  if (all(m > 50)) return(list(code = "above", label = "All > 50% \u2014 LC50 likely below range"))
  list(code = "brackets", label = "Responses bracket 50%")
}
