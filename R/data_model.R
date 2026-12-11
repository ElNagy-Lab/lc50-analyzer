# ---------------------------------------------------------------------------
# Data model. Everything here is a pure function on plain data frames / lists
# so it can be unit-tested without Shiny.
#
# State layout (one list, held in a reactiveVal by the server):
#   meta          experiment metadata (name, organism, units, ...)
#   mode          "grouped" | "replicate"
#   treatments    raw treatment observations (character columns)
#   controls      raw control observations   (character columns)
#   control_setup design, reference control, protocol, thresholds, correction
#   options       endpoint filtering, analysis target, strict validation
#   snapshots     tables saved before a lossy mode conversion
#   text_flags    row_ids whose numbers were imported as text (to confirm)
#   reviewed_warnings  hash of the warning set the user marked as reviewed
#   log           transformation log (data.frame)
#   next_id       counters for stable IDs
# ---------------------------------------------------------------------------

empty_treatments <- function(n = 0) {
  df <- as.data.frame(setNames(replicate(length(TREATMENT_RAW_COLS),
                                         character(n), simplify = FALSE),
                               TREATMENT_RAW_COLS), stringsAsFactors = FALSE)
  df
}

empty_controls <- function(n = 0) {
  as.data.frame(setNames(replicate(length(CONTROL_RAW_COLS), character(n),
                                   simplify = FALSE), CONTROL_RAW_COLS),
                stringsAsFactors = FALSE)
}

new_state <- function() {
  list(
    meta = list(experiment_name = "", endpoint = "LC50", duration = NA_real_,
                duration_unit = "h", conc_unit = "mg/L", conc_unit_other = ""),
    mode = "grouped",                  # single data-entry mode
    treatments = within(empty_treatments(5), row_id <- make_ids("T", 1, 5)),
    controls = empty_controls(),
    control_setup = CONTROL_RULE,
    options = list(strict = FALSE),
    snapshots = list(),
    text_flags = character(),
    reviewed_warnings = "",
    log = data.frame(time = character(), action = character(),
                     detail = character(), stringsAsFactors = FALSE),
    next_id = list(T = 6L, C = 1L)
  )
}

# Coerce any data frame to the raw schema: all listed columns present, all
# character, extra columns dropped, NA -> "".
conform_raw <- function(df, cols) {
  if (is.null(df)) df <- data.frame()
  out <- as.data.frame(lapply(setNames(cols, cols), function(cl) {
    v <- if (cl %in% names(df)) as.character(df[[cl]]) else rep("", nrow(df))
    v[is.na(v)] <- ""
    v
  }), stringsAsFactors = FALSE)
  if (nrow(df) == 0) out <- out[0, , drop = FALSE]
  rownames(out) <- NULL
  out
}

row_is_blank <- function(df, data_cols) {
  if (nrow(df) == 0) return(logical())
  cols <- intersect(data_cols, names(df))
  if (!length(cols)) return(rep(TRUE, nrow(df)))
  Reduce(`&`, lapply(cols, function(cl) is_blank(df[[cl]])))
}

TREAT_DATA_COLS <- c("concentration", "replicate_id", "total", "dead",
                     "exp_unit", "notes", "unit")
CTRL_DATA_COLS  <- c("replicate_id", "total", "dead", "exp_unit", "notes")

# Assign IDs to rows that have none (or a duplicated one). Returns list(df, next).
assign_ids <- function(df, prefix, next_id) {
  if (nrow(df) == 0) return(list(df = df, next_id = next_id))
  ids <- df$row_id
  need <- is_blank(ids) | duplicated(ids)
  if (any(need)) {
    df$row_id[need] <- make_ids(prefix, next_id, sum(need))
    next_id <- next_id + sum(need)
  }
  list(df = df, next_id = next_id)
}

log_action <- function(state, action, detail = "") {
  state$log <- rbind(state$log, data.frame(
    time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), action = action,
    detail = detail, stringsAsFactors = FALSE))
  state
}

# Convert the list-of-rows payload sent by the rhandsontable widget into a
# character data frame with the given column keys (derived columns included
# in `keys` are read but later ignored).
grid_payload_to_df <- function(payload_rows, keys) {
  if (is.null(payload_rows) || length(payload_rows) == 0) {
    return(as.data.frame(setNames(replicate(length(keys), character(),
                                            simplify = FALSE), keys),
                         stringsAsFactors = FALSE))
  }
  m <- t(vapply(payload_rows, function(r) {
    r <- as.list(r)
    length(r) <- length(keys)
    vapply(r, function(v) if (is.null(v) || length(v) == 0 || is.na(v[[1]]))
      "" else as.character(v[[1]]), character(1))
  }, character(length(keys))))
  if (length(keys) == 1) m <- t(m)
  df <- as.data.frame(m, stringsAsFactors = FALSE)
  names(df) <- keys
  df
}

# Merge an edited grid view back into the master raw table.
#   master    full raw table (all rows, including those hidden by a filter)
#   view_ids  row_ids that the grid was last known to contain
#   edited    data frame from the grid (only editable raw columns are used)
#   editable  raw columns the grid exposes (others are preserved untouched)
#   full_view TRUE when no filter was active (grid order becomes master order)
# Rows hidden by a filter are never modified or deleted. Rows removed in the
# grid are deleted only if they were part of the view.
merge_view_edits <- function(master, view_ids, edited, editable, full_view,
                             prefix, next_id) {
  edited <- edited[, intersect(c("row_id", editable), names(edited)), drop = FALSE]
  # Drop entirely blank rows that have no ID yet (spare rows).
  blank <- row_is_blank(edited, editable)
  edited <- edited[!(blank & is_blank(edited$row_id)), , drop = FALSE]

  ids <- assign_ids(edited, prefix, next_id)
  edited <- ids$df
  next_id <- ids$next_id
  # IDs we have never seen in master are new rows.
  deleted <- setdiff(view_ids, edited$row_id)
  master <- master[!(master$row_id %in% deleted), , drop = FALSE]

  existing <- edited$row_id %in% master$row_id
  # Update visible columns of existing rows.
  if (any(existing)) {
    idx <- match(edited$row_id[existing], master$row_id)
    for (cl in editable) master[[cl]][idx] <- edited[[cl]][existing]
  }
  # Append new rows (all non-exposed columns blank).
  if (any(!existing)) {
    add <- conform_raw(edited[!existing, , drop = FALSE], names(master))
    master <- rbind(master, add)
  }
  if (full_view) {
    ord <- match(edited$row_id, master$row_id)
    rest <- setdiff(seq_len(nrow(master)), ord)
    master <- master[c(ord, rest), , drop = FALSE]
  }
  rownames(master) <- NULL
  list(master = master, view_ids = edited$row_id, next_id = next_id,
       deleted = deleted, added = edited$row_id[!existing])
}

# Numeric-aware, stable sort that only reorders rows (IDs move with rows).
sort_raw <- function(df, column, decreasing = FALSE) {
  if (nrow(df) < 2 || !column %in% names(df)) return(df)
  num <- parse_num(df[[column]])
  if (sum(!is.na(num)) >= sum(!is_blank(df[[column]])) * 0.5) {
    key <- num
    ord <- order(is.na(key), if (decreasing) -key else key, seq_len(nrow(df)))
  } else {
    key <- tolower(df[[column]])
    ord <- order(is_blank(key), key, seq_len(nrow(df)), decreasing = FALSE)
    if (decreasing) ord <- rev(ord)
  }
  out <- df[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

duplicate_rows <- function(df, ids, prefix, next_id) {
  src <- df[df$row_id %in% ids, , drop = FALSE]
  if (!nrow(src)) return(list(df = df, next_id = next_id))
  src$row_id <- make_ids(prefix, next_id, nrow(src))
  pos <- max(which(df$row_id %in% ids))
  out <- rbind(df[seq_len(pos), , drop = FALSE], src,
               df[setdiff(seq_len(nrow(df)), seq_len(pos)), , drop = FALSE])
  rownames(out) <- NULL
  list(df = out, next_id = next_id + nrow(src))
}

clear_rows <- function(df, ids, data_cols) {
  for (cl in intersect(data_cols, names(df))) df[[cl]][df$row_id %in% ids] <- ""
  df
}

delete_rows <- function(df, ids) {
  out <- df[!(df$row_id %in% ids), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# --- Mode conversion --------------------------------------------------------

# Grouped -> replicate: lossless. Each grouped row becomes one replicate
# record; empty replicate IDs can optionally be filled with R1, R2, ...
convert_grouped_to_replicate <- function(df, assign_replicate_ids = TRUE) {
  if (!assign_replicate_ids || nrow(df) == 0) return(df)
  conc <- trimws(df$concentration)
  need <- is_blank(df$replicate_id) & !row_is_blank(df, TREAT_DATA_COLS)
  for (cc in unique(conc[need])) {
    rows <- which(conc == cc)
    used <- df$replicate_id[rows]
    k <- 0
    for (r in rows[is_blank(df$replicate_id[rows])]) {
      repeat { k <- k + 1; cand <- paste0("R", k); if (!cand %in% used) break }
      df$replicate_id[r] <- cand
      used <- c(used, cand)
    }
  }
  df
}

# Replicate -> grouped by aggregation: pools records with the same
# concentration. Lossy for the grouped table, so the caller stores the
# original replicate table as a snapshot before calling this.
aggregate_replicates <- function(df, prefix, next_id) {
  d <- derive_rows(df, table = "treatment")
  ok <- d$complete & d$valid_counts & !is.na(d$conc_num)
  if (!any(ok)) return(list(df = empty_treatments(), next_id = next_id,
                            not_aggregated = df))
  key <- d$conc_num[ok]
  groups <- split(which(ok), key)
  out <- empty_treatments(length(groups))
  out$row_id <- make_ids(prefix, next_id, length(groups))
  out$concentration <- vapply(groups, function(i) df$concentration[i[1]], "")
  out$total <- vapply(groups, function(i) as.character(sum(d$total_num[i])), "")
  out$dead  <- vapply(groups, function(i) as.character(sum(d$dead_num[i])), "")
  out$unit  <- vapply(groups, function(i) df$unit[i[1]], "")
  out$notes <- vapply(groups, function(i)
    sprintf("Pooled from %d replicate record(s): %s", length(i),
            paste(ifelse(is_blank(df$replicate_id[i]), df$row_id[i],
                         df$replicate_id[i]), collapse = ", ")), "")
  out <- out[order(as.numeric(names(groups))), , drop = FALSE]
  rownames(out) <- NULL
  list(df = out, next_id = next_id + length(groups),
       not_aggregated = df[!ok & !row_is_blank(df, TREAT_DATA_COLS), , drop = FALSE])
}

# Move rows whose concentration is exactly zero from treatments to controls
# with an explicit control type chosen by the user.
move_zero_rows_to_controls <- function(state) {
  tr <- state$treatments
  z <- !is.na(parse_num(tr$concentration)) & parse_num(tr$concentration) == 0
  if (!any(z)) return(state)
  moved <- tr[z, , drop = FALSE]
  new_ctrl <- empty_controls(nrow(moved))
  new_ctrl$control_type <- "control"
  for (cl in c("replicate_id", "total", "dead", "exp_unit", "notes"))
    new_ctrl[[cl]] <- moved[[cl]]
  new_ctrl$notes <- trimws(paste(new_ctrl$notes,
                                 sprintf("[moved from treatment row %s]", moved$row_id)))
  state$controls <- renumber_controls(rbind(non_blank(state$controls, "control"), new_ctrl))
  state$treatments <- tr[!z, , drop = FALSE]
  rownames(state$treatments) <- NULL
  log_action(state, "Moved zero-concentration rows to controls",
             sprintf("%d row(s) -> control: %s", nrow(moved),
                     paste(moved$row_id, collapse = ", ")))
}

# Rows that contain user data (non-blank) - what gets exported and analysed.
non_blank <- function(df, table = c("treatment", "control")) {
  table <- match.arg(table)
  cols <- if (table == "treatment") TREAT_DATA_COLS else CTRL_DATA_COLS
  df[!row_is_blank(df, cols), , drop = FALSE]
}

# Control rows have no user-visible ID: they are identified by position
# (C0001, C0002, ...) and always belong to the single control group.
renumber_controls <- function(ctrl) {
  ctrl <- conform_raw(ctrl, CONTROL_RAW_COLS)
  ctrl$row_id <- make_ids("C", 1, nrow(ctrl))
  ctrl$control_type <- rep("control", nrow(ctrl))
  rownames(ctrl) <- NULL
  ctrl
}

# Combine several control records into the single control row (sums of
# exposed and dead). Returns NULL when a record has invalid counts, so the
# caller can refuse instead of guessing.
pool_controls <- function(ctrl) {
  ctrl <- non_blank(conform_raw(ctrl, CONTROL_RAW_COLS), "control")
  if (nrow(ctrl) <= 1) return(renumber_controls(ctrl))
  d <- derive_rows(ctrl, "control")
  if (!all(d$complete & d$valid_counts)) return(NULL)
  out <- empty_controls(1)
  out$total <- as.character(sum(d$total_num))
  out$dead <- as.character(sum(d$dead_num))
  out$notes <- sprintf("Pooled from %d control records (%s)", nrow(ctrl),
                       paste(sprintf("%s/%s", ctrl$dead, ctrl$total), collapse = ", "))
  renumber_controls(out)
}
