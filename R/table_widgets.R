# ---------------------------------------------------------------------------
# Result tables as DT widgets (shared by the analysis interface and tests).
# ---------------------------------------------------------------------------

# DT table with green/red/amber cells driven by hidden flag columns.
flagged_datatable <- function(df, flags = NULL, digits = 4, page = FALSE, caption = NULL, page_length = 15) {
  num <- names(df)[vapply(df, function(x) is.numeric(x) && !is.integer(x), TRUE)]
  pretty <- gsub("_", " ", names(df))
  flagged <- if (is.null(flags)) character() else names(df)[vapply(flags, function(x) any(nzchar(x)), TRUE)]
  data <- df
  for (cl in flagged) data[[paste0(".flag_", cl)]] <- flags[[cl]]
  hidden <- if (length(flagged)) seq(ncol(df), ncol(data) - 1) else integer()
  # Note: paste0(".flag_", character(0)) returns ".flag_" (length 1), so guard it.
  flag_names <- if (length(flagged)) paste0(".flag_", flagged) else character()
  dt <- DT::datatable(data, rownames = FALSE, colnames = c(pretty, flag_names),
                      class = "compact stripe lc-spss", caption = caption,
                      options = list(dom = if (page) "tip" else "t", pageLength = if (page) page_length else 1000,
                                     ordering = TRUE,
                                     columnDefs = if (length(hidden)) list(list(visible = FALSE, targets = hidden)) else list()))
  if (length(num)) dt <- DT::formatRound(dt, num, digits = digits)
  for (cl in flagged) dt <- DT::formatStyle(dt, cl, valueColumns = paste0(".flag_", cl),
    backgroundColor = DT::styleEqual(c(names(FLAG_COLOURS), ""), c(unname(FLAG_COLOURS), "transparent")),
    fontWeight = DT::styleEqual(c("bad", "warn"), c("bold", "bold")))
  dt
}

