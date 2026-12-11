# ---------------------------------------------------------------------------
# Import / export.
#   * Files are read with every column as text so nothing is coerced silently.
#   * A mapping step assigns source columns to fields.
#   * The XLSX export is a complete, self-describing workbook that can be
#     re-imported to restore the session (round trip).
# ---------------------------------------------------------------------------

FIELD_ALIASES <- list(
  concentration = c("concentration", "conc", "dose", "concentration_mg_l", "c"),
  total         = c("total", "total_exposed", "total exposed", "n", "exposed", "number_exposed"),
  dead          = c("dead", "deaths", "dead_count", "mortality_count", "killed", "responded"),
  notes         = c("notes", "note", "comment", "comments", "remarks"),
  unit          = c("unit", "units", "conc_unit", "concentration_unit"),
  record_type   = c("record_type", "row_type", "type", "group", "control_type", "treatment")
)
IMPORT_FIELDS <- names(FIELD_ALIASES)

norm_name <- function(x) gsub("[^a-z0-9]+", "_", tolower(trimws(x))) |> gsub(pattern = "^_|_$", replacement = "")

guess_mapping <- function(source_cols) {
  nn <- norm_name(source_cols)
  vapply(IMPORT_FIELDS, function(f) {
    al <- norm_name(FIELD_ALIASES[[f]])
    hit <- which(nn %in% al)
    if (length(hit)) source_cols[hit[1]] else ""
  }, character(1))
}

list_sheets <- function(path) {
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) readxl::excel_sheets(path) else character()
}

# Returns list(data = all-text data frame, text_typed = named logical per column
# telling whether a column that looks numeric was stored as text in the source).
read_source <- function(path, sheet = NULL) {
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) {
    sheet <- sheet %||% 1
    txt <- readxl::read_excel(path, sheet = sheet, col_types = "text", .name_repair = "unique")
    guess <- suppressWarnings(readxl::read_excel(path, sheet = sheet, .name_repair = "unique"))
    text_typed <- vapply(names(txt), function(cl) {
      g <- guess[[cl]]
      v <- txt[[cl]]
      looks_num <- mean(!is.na(parse_num(v[!is_blank(v)]))) > 0.5
      is.character(g) && isTRUE(looks_num)
    }, logical(1))
    df <- as.data.frame(txt, stringsAsFactors = FALSE)
  } else {
    df <- as.data.frame(readr::read_csv(path, col_types = readr::cols(.default = "c"),
                                        na = character(), show_col_types = FALSE,
                                        trim_ws = FALSE), stringsAsFactors = FALSE)
    text_typed <- setNames(rep(FALSE, ncol(df)), names(df))
  }
  df[] <- lapply(df, function(v) { v[is.na(v)] <- ""; v })
  list(data = df, text_typed = text_typed)
}

# Parse a tab-separated block pasted from Excel / Google Sheets.
parse_pasted_block <- function(text, has_header = NA) {
  lines <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(data.frame())
  sep <- if (any(grepl("\t", lines))) "\t" else if (any(grepl(";", lines))) ";" else ","
  cells <- strsplit(lines, sep, fixed = TRUE)
  w <- max(lengths(cells))
  m <- t(vapply(cells, function(r) { length(r) <- w; r[is.na(r)] <- ""; r }, character(w)))
  if (is.na(has_header)) has_header <- sum(tolower(trimws(m[1, ])) %in% HEADER_WORDS |
                                             norm_name(m[1, ]) %in% norm_name(unlist(FIELD_ALIASES))) >= 2
  if (has_header) {
    df <- as.data.frame(m[-1, , drop = FALSE], stringsAsFactors = FALSE)
    names(df) <- make.unique(ifelse(nzchar(m[1, ]), m[1, ], paste0("Column", seq_len(w))))
  } else {
    df <- as.data.frame(m, stringsAsFactors = FALSE)
    names(df) <- paste0("Column", seq_len(w))
  }
  df
}

# Detect likely column mismatches in a mapped import/paste.
mapping_issues <- function(df, mapping) {
  out <- character()
  for (f in c("concentration", "total", "dead")) {
    src <- mapping[[f]]
    if (!nzchar(src %||% "")) { out <- c(out, sprintf("No column mapped to %s.", COL_LABELS[f])); next }
    v <- df[[src]][!is_blank(df[[src]])]
    if (length(v) && mean(is.na(parse_num(v))) > 0.5 && f != "concentration")
      out <- c(out, sprintf("Column \"%s\" mapped to %s is mostly non-numeric.", src, COL_LABELS[f]))
  }
  if (nzchar(mapping[["total"]] %||% "") && nzchar(mapping[["dead"]] %||% "")) {
    t <- parse_num(df[[mapping[["total"]]]]); k <- parse_num(df[[mapping[["dead"]]]])
    if (sum(!is.na(t) & !is.na(k)) > 0 && mean(k > t, na.rm = TRUE) > 0.5)
      out <- c(out, "Dead exceeds Total in most rows; the Total and Dead columns may be swapped.")
  }
  out
}

classify_record_type <- function(x) {
  x <- tolower(trimws(x))
  ifelse(x %in% c("untreated", "untreated control", "negative control", "control", "ctrl", "blank"), "untreated",
  ifelse(x %in% c("solvent", "solvent control", "vehicle", "vehicle control", "carrier"), "solvent",
  ifelse(grepl("control", x), "other", "treatment")))
}

# Apply a mapping to source data. Returns list(treatments, controls, text_flag_ids, notes).
# Only one control group is supported: if the file holds several control types
# (e.g. untreated and solvent), `control_labels` lists them and the caller
# refuses the import rather than silently merging them.
apply_mapping <- function(df, mapping, text_typed = NULL, state, zero_as_control = FALSE) {
  get <- function(f) { src <- if (f %in% names(mapping)) mapping[[f]] else ""; if (nzchar(src) && src %in% names(df)) df[[src]] else rep("", nrow(df)) }
  raw <- data.frame(row_id = "", concentration = get("concentration"),
                    replicate_id = get("replicate_id"), total = get("total"),
                    dead = get("dead"), exp_unit = get("exp_unit"), notes = get("notes"),
                    unit = get("unit"), stringsAsFactors = FALSE)
  rtype <- classify_record_type(get("record_type"))
  if (zero_as_control) {
    z <- rtype == "treatment" & !is.na(parse_num(raw$concentration)) & parse_num(raw$concentration) == 0
    rtype[z] <- "untreated"
  }
  keep <- !row_is_blank(raw, TREAT_DATA_COLS)
  raw <- raw[keep, , drop = FALSE]; rtype <- rtype[keep]
  # Text-typed numeric columns -> flag affected rows for confirmation.
  tt_fields <- c("concentration", "total", "dead")
  tt_rows <- rep(FALSE, nrow(raw))
  if (!is.null(text_typed)) for (f in tt_fields) {
    src <- mapping[[f]] %||% ""
    if (nzchar(src) && isTRUE(text_typed[[src]])) tt_rows <- tt_rows | !is_blank(raw[[f]])
  }
  tr <- conform_raw(raw[rtype == "treatment", , drop = FALSE], TREATMENT_RAW_COLS)
  a <- assign_ids(tr, "T", state$next_id$T); tr <- a$df; state$next_id$T <- a$next_id
  is_ctrl <- rtype != "treatment"
  raw_labels <- get("record_type")[keep][is_ctrl]
  cr_raw <- raw[is_ctrl, , drop = FALSE]
  cr <- pool_controls(cr_raw)
  list(treatments = tr, controls = cr %||% empty_controls(),
       control_pool_failed = is.null(cr),
       control_pooled = !is.null(cr) && nrow(non_blank(conform_raw(cr_raw, CONTROL_RAW_COLS), "control")) > 1,
       control_labels = unique(rtype[is_ctrl]),
       control_raw_labels = unique(trimws(raw_labels[nzchar(trimws(raw_labels))])),
       text_flag_ids = c(tr$row_id[tt_rows[rtype == "treatment"]]),
       next_id = state$next_id,
       units_found = unique(trimws(raw$unit[!is_blank(raw$unit)])))
}

# --- Export ---------------------------------------------------------------------

meta_to_df <- function(state) {
  m <- state$meta; s <- CONTROL_RULE
  kv <- c(
    format_version = "lc50-analyzer-1",
    app_version = APP_VERSION,
    exported_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    experiment_name = m$experiment_name,
    endpoint = m$endpoint,
    duration = as.character(m$duration), duration_unit = m$duration_unit,
    conc_unit = m$conc_unit, conc_unit_other = m$conc_unit_other,

    control_rule = sprintf("<= %g%%: no correction; %g-%g%%: Abbott correction; > %g%%: invalid",
                           s$no_correction_max, s$no_correction_max, s$max_accept, s$max_accept),
    correction_applied = resolve_correction(CONTROL_RULE, control_status(CONTROL_RULE,
                           control_summary(state$controls)))$method,
    reviewed_warnings = state$reviewed_warnings,
    text_flags = paste(state$text_flags, collapse = ",")
  )
  data.frame(key = names(kv), value = unname(vapply(kv, function(v) as.character(v %||% ""), "")),
             stringsAsFactors = FALSE)
}

with_labels <- function(df) {
  names(df) <- ifelse(names(df) %in% names(COL_LABELS), COL_LABELS[names(df)], names(df))
  df
}

# Build all export sheets. `visible_ids` restricts raw rows only when the user
# explicitly asked to export the filtered view.
export_sheets <- function(state, msgs, visible_ids = NULL) {
  tr <- non_blank(state$treatments, "treatment")
  cr <- non_blank(state$controls, "control")
  if (!is.null(visible_ids)) tr <- tr[tr$row_id %in% visible_ids, , drop = FALSE]
  cs <- concentration_summary(state$treatments)
  csum <- control_summary(state$controls)
  cstat <- control_status(CONTROL_RULE, csum)
  rc <- resolve_correction(CONTROL_RULE, cstat)
  ct <- correction_table(cs, cstat, rc$method)
  readme <- data.frame(section = c(
    "treatments_raw", "controls_raw", "metadata", "concentration_summary",
    "control_summary", "correction", "validation_report", "transformations"),
    content = c(
      "RAW observations exactly as entered (text). Re-import this workbook to restore the session.",
      "RAW control observations (single control), kept separate from treatments.",
      "Experiment metadata, units, control rule and the correction applied.",
      "DERIVED: per-concentration summary (pooled vs mean replicate mortality).",
      "DERIVED: control summary.",
      paste("DERIVED: raw vs corrected mortality side by side.", rc$why, CORRECTION_USE_NOTE),
      "Validation messages at export time.",
      "Log of transformations applied in this session."),
    stringsAsFactors = FALSE)
  list(
    README = readme,
    metadata = meta_to_df(state),
    treatments_raw = tr,
    controls_raw = cr,
    concentration_summary = if (NROW(cs)) cs else data.frame(note = "no usable data"),
    control_summary = if (NROW(csum)) csum else data.frame(note = "no control data"),
    correction = if (NROW(ct)) ct else data.frame(note = "no usable data"),
    validation_report = if (nrow(msgs)) msgs else data.frame(note = "no messages"),
    transformations = if (nrow(state$log)) state$log else data.frame(note = "none")
  )
}

write_workbook <- function(sheets, path) writexl::write_xlsx(sheets, path)

# Single-file CSV of raw observations (treatments + controls) that can be
# re-imported through the mapping dialog (record_type is auto-mapped).
export_raw_csv <- function(state, path, visible_ids = NULL) {
  tr <- non_blank(state$treatments, "treatment")
  if (!is.null(visible_ids)) tr <- tr[tr$row_id %in% visible_ids, , drop = FALSE]
  cr <- non_blank(state$controls, "control")
  unit <- if (identical(state$meta$conc_unit, "Other")) state$meta$conc_unit_other else state$meta$conc_unit
  a <- data.frame(record_type = "treatment", row_id = tr$row_id,
                  concentration = tr$concentration,
                  total = tr$total, dead = tr$dead,
                  notes = tr$notes, unit = ifelse(is_blank(tr$unit), unit, tr$unit),
                  stringsAsFactors = FALSE)
  b <- data.frame(record_type = rep("control", nrow(cr)), row_id = cr$row_id,
                  concentration = rep("0", nrow(cr)),
                  total = cr$total, dead = cr$dead,
                  notes = cr$notes, unit = rep(unit, nrow(cr)), stringsAsFactors = FALSE)
  readr::write_csv(rbind(a, b), path, na = "")
}

is_lc50_workbook <- function(path) {
  grepl("\\.xlsx$", path, ignore.case = TRUE) &&
    all(c("metadata", "treatments_raw", "controls_raw") %in% readxl::excel_sheets(path))
}

# Restore a full state from an exported workbook (round trip).
restore_from_workbook <- function(path) {
  rd <- function(sh) {
    x <- as.data.frame(readxl::read_excel(path, sheet = sh, col_types = "text"),
                       stringsAsFactors = FALSE)
    x[] <- lapply(x, function(v) { v[is.na(v)] <- ""; v }); x
  }
  md <- rd("metadata"); kv <- setNames(md$value, md$key)
  g <- function(k, default = "") { v <- kv[[k]] %||% default; if (is.na(v)) default else v }
  st <- new_state()
  st$meta <- list(experiment_name = g("experiment_name"), endpoint = g("endpoint", "LC50"),
                  duration = suppressWarnings(as.numeric(g("duration", NA))),
                  duration_unit = g("duration_unit", "h"), conc_unit = g("conc_unit", "mg/L"),
                  conc_unit_other = g("conc_unit_other"))
  st$mode <- "grouped"
  st$reviewed_warnings <- g("reviewed_warnings")
  tf <- g("text_flags"); st$text_flags <- if (nzchar(tf)) strsplit(tf, ",")[[1]] else character()
  st$treatments <- conform_raw(rd("treatments_raw"), TREATMENT_RAW_COLS)
  st$controls <- pool_controls(rd("controls_raw")) %||% renumber_controls(rd("controls_raw")[1, , drop = FALSE])
  nid <- function(ids, p) { n <- suppressWarnings(as.integer(sub(paste0("^", p), "", ids)));
                            max(c(0L, n), na.rm = TRUE) + 1L }
  st$next_id <- list(T = nid(st$treatments$row_id, "T"), C = 1L)
  if ("transformations" %in% readxl::excel_sheets(path)) {
    lg <- rd("transformations")
    if (all(c("time", "action", "detail") %in% names(lg))) st$log <- lg[, c("time", "action", "detail")]
  }
  log_action(st, "Session restored from workbook", basename(path))
}
