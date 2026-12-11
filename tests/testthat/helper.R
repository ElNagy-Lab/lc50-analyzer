tr_df <- function(conc, total, dead, rep = "", notes = "", unit = "") {
  n <- length(conc)
  df <- data.frame(row_id = sprintf("T%04d", seq_len(n)), concentration = as.character(conc),
                   replicate_id = rep(rep, length.out = n), total = as.character(total),
                   dead = as.character(dead), exp_unit = "", notes = rep(notes, length.out = n),
                   unit = rep(unit, length.out = n), stringsAsFactors = FALSE)
  df[is.na(df)] <- ""
  df
}
ct_df <- function(total, dead, rep = "") {
  n <- length(total)
  data.frame(row_id = sprintf("C%04d", seq_len(n)), control_type = "control",
             replicate_id = rep(rep, length.out = n), total = as.character(total),
             dead = as.character(dead), exp_unit = "", notes = "", stringsAsFactors = FALSE)
}
# A valid control (1/20 = 5%, no correction) unless one is supplied.
state_with <- function(tr, ct = ct_df(20, 1), mode = "grouped") {
  st <- new_state(); st$treatments <- tr; st$controls <- ct; st$mode <- mode
  st
}
codes <- function(m, sev = NULL) if (is.null(sev)) m$code else m$code[m$severity == sev]
