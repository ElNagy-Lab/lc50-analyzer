# ---------------------------------------------------------------------------
# Validation dashboard (persistent summary strip) and grouped message panel.
# Clicking a message reports list(table, row_id, column) via `navigate`.
# ---------------------------------------------------------------------------

mod_dashboard_ui <- function(id) uiOutput(NS(id, "strip"))

mod_messages_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "lc-msg-head",
      checkboxGroupInput(ns("sev"), NULL, inline = TRUE,
        choices = c("Errors" = "error", "Incomplete" = "incomplete",
                    "Warnings" = "warning", "Info" = "info"),
        selected = c("error", "incomplete", "warning", "info")),
      div(class = "lc-msg-actions",
        actionButton(ns("validate"), "Validate now", class = "btn-tool",
                     title = "Treat incomplete rows as errors and re-check everything"),
        uiOutput(ns("review_btn"), inline = TRUE))),
    uiOutput(ns("list"))
  )
}

stat_cell <- function(value, label, cls = "") div(class = paste("lc-stat", cls),
  div(class = "lc-stat-value", value), div(class = "lc-stat-label", label))

mod_validation_server <- function(id, state, msgs, ready, range, ctrl_status) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$strip <- renderUI({
      st <- state(); m <- msgs(); r <- ready()
      d <- derive_rows(st$treatments, "treatment")
      live <- !d$blank
      ok <- usable_rows(d, "treatment")
      n_conc <- length(unique(d$conc_num[ok]))
      cs <- ctrl_status()
      ctrl_cls <- switch(cs$status, exceeds = "is-error", correctable = "is-warning", ok = "is-ok", missing = "is-incomplete", "")
      rng <- range()
      div(class = "lc-strip",
        stat_cell(sum(live), "Rows"),
        stat_cell(n_conc, "Treatment concentrations"),
        stat_cell(fmt_num(sum(d$total_num[ok], na.rm = TRUE)), "Exposed"),
        stat_cell(fmt_num(sum(d$dead_num[ok], na.rm = TRUE)), "Deaths"),
        stat_cell(r$errors, "Blocking errors", if (r$errors) "is-error" else ""),
        stat_cell(r$incomplete, "Incomplete rows", if (r$incomplete) "is-incomplete" else ""),
        stat_cell(r$warnings, "Warnings", if (r$warnings) "is-warning" else ""),
        stat_cell(r$info, "Info", "is-info"),
        div(class = paste("lc-stat lc-stat-wide", ctrl_cls),
            div(class = "lc-stat-value lc-stat-text",
                switch(cs$status, missing = "Not entered",
                       ok = sprintf("%.1f%% \u2014 no correction", cs$mortality),
                       correctable = sprintf("%.1f%% \u2014 Abbott", cs$mortality),
                       exceeds = sprintf("%.1f%% \u2014 invalid", cs$mortality))),
            div(class = "lc-stat-label", "Control mortality"), title = cs$label),
        div(class = paste("lc-stat lc-stat-wide", if (rng$code == "brackets") "is-ok" else if (rng$code == "none") "" else "is-warning"),
            div(class = "lc-stat-value lc-stat-text", rng$label, title = rng$label),
            div(class = "lc-stat-label", "Concentration range"))
      )
    })

    output$review_btn <- renderUI({
      r <- ready()
      if (r$warnings == 0 || !r$analysis_allowed) return(NULL)
      reviewed <- identical(state()$reviewed_warnings, warning_hash(msgs()))
      if (reviewed) span(class = "lc-reviewed", "Warnings reviewed")
      else actionButton(ns("review"), "Mark warnings reviewed", class = "btn-tool",
                        title = "Confirm you have read the warnings. If they change, review is required again.")
    })

    observeEvent(input$review, {
      st <- state()
      st$reviewed_warnings <- warning_hash(msgs())
      state(log_action(st, "Warnings reviewed", sprintf("%d warning(s)", ready()$warnings)))
    })

    observeEvent(input$validate, {
      st <- state()
      st$options$strict <- TRUE
      state(st)
      showNotification("Validation complete. Incomplete rows are now reported as errors.", duration = 3)
    })

    output$list <- renderUI({
      m <- msgs()
      m <- m[m$severity %in% (input$sev %||% character()), , drop = FALSE]
      if (!nrow(m)) return(div(class = "lc-empty",
        if (nrow(non_blank(state()$treatments, "treatment"))) "No messages for the selected levels."
        else "Enter or paste data in the Treatments sheet, or load an example from the menu."))
      groups <- split(seq_len(nrow(m)), factor(paste(m$severity, m$code),
                                               levels = unique(paste(m$severity, m$code))))
      tagList(lapply(groups, function(i) {
        sev <- m$severity[i[1]]
        items <- lapply(i, function(j) {
          clickable <- nzchar(m$row_id[j]) || !is.na(m$concentration[j]) || m$table[j] == "control"
          payload <- jsonlite::toJSON(list(table = m$table[j], row_id = m$row_id[j],
                                           column = m$column[j], concentration = m$concentration[j]),
                                      auto_unbox = TRUE, na = "null")
          tags$li(
            if (clickable) tags$a(href = "#", class = "lc-msg-link",
              onclick = sprintf("Shiny.setInputValue('%s', Object.assign(%s, {nonce: Math.random()}), {priority: 'event'}); return false;",
                                ns("goto"), payload), m$message[j])
            else m$message[j])
        })
        n <- length(i)
        if (n == 1) return(div(class = paste0("lc-msg lc-msg-", sev),
          span(class = "lc-sev", SEVERITY_LABELS[[sev]]),
          div(class = "lc-msg-title", items[[1]]$children)))
        tags$details(class = paste0("lc-msg lc-msg-", sev),
          open = if (sev %in% c("error", "incomplete") || n <= 3) NA,
          tags$summary(span(class = "lc-sev", SEVERITY_LABELS[[sev]]),
                       span(class = "lc-msg-title", sprintf("%s (%d)", msg_group_title(m$code[i[1]]), n))),
          tags$ul(items))
      }))
    })

    reactive(input$goto)
  })
}

msg_group_title <- function(code) {
  t <- c(missing_required = "Rows with missing required values", total_invalid = "Invalid Total Exposed",
         dead_invalid = "Invalid Dead counts", conc_nonnumeric = "Non-numeric concentrations",
         conc_negative = "Negative concentrations", control_in_treatments = "Control rows entered as treatments",
         unit_mismatch = "Concentration unit conflicts", header_row = "Pasted header rows",
         replicate_id_missing = "Missing replicate IDs", replicate_exact_duplicate = "Duplicated replicate records",
         replicate_id_reused = "Reused replicate IDs", imported_as_text = "Numbers imported as text",
         small_n = "Small sample sizes", endpoint_conc = "Concentrations with 0% or 100% mortality",
         duplicate_conc = "Repeated concentrations", replicate_variability = "High replicate variability",
         unequal_sizes = "Unequal replicate sizes", non_monotonic = "Mortality decreases with concentration",
         non_monotonic_minor = "Small decreases in mortality", wide_spacing = "Wide concentration spacing",
         possible_entry_error = "Possible entry mistakes", abbott_negative = "Negative corrected mortality",
         control_required = "Control required")
  if (code %in% names(t)) t[[code]] else gsub("_", " ", code)
}
