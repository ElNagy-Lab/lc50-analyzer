# ---------------------------------------------------------------------------
# Experiment setup: name, endpoint, exposure duration, concentration unit.
# ---------------------------------------------------------------------------

mod_setup_ui <- function(id) {
  ns <- NS(id)
  tagList(
    textInput(ns("experiment_name"), "Experiment name"),
    radioButtons(ns("endpoint"), "Endpoint", c("LC50", "LD50"), inline = TRUE),
    div(class = "lc-two",
      numericInput(ns("duration"), "Exposure duration", value = NA, min = 0),
      selectInput(ns("duration_unit"), "Unit", DURATION_UNITS)),
    selectInput(ns("conc_unit"), "Concentration unit", CONC_UNITS),
    conditionalPanel(sprintf("input['%s'] == 'Other'", ns("conc_unit")),
                     textInput(ns("conc_unit_other"), "Specify unit")),
    div(class = "lc-help", "Units are recorded as entered and never converted.")
  )
}

META_FIELDS <- c("experiment_name", "endpoint", "duration", "duration_unit", "conc_unit", "conc_unit_other")

mod_setup_server <- function(id, state, refresh) {
  moduleServer(id, function(input, output, session) {
    # State -> inputs whenever the state is replaced from outside.
    observeEvent(refresh(), {
      m <- isolate(state())$meta
      updateTextInput(session, "experiment_name", value = m$experiment_name %||% "")
      updateTextInput(session, "conc_unit_other", value = m$conc_unit_other %||% "")
      updateRadioButtons(session, "endpoint", selected = m$endpoint)
      updateNumericInput(session, "duration", value = m$duration)
      updateSelectInput(session, "duration_unit", selected = m$duration_unit)
      updateSelectInput(session, "conc_unit", selected = m$conc_unit)
    })

    # Inputs -> state.
    lapply(META_FIELDS, function(f) observeEvent(input[[f]], {
      st <- state()
      v <- input[[f]]
      if (f == "duration") v <- if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v)
      if (!identical(st$meta[[f]], v)) {
        unit_change <- f %in% c("conc_unit", "conc_unit_other") && !is.null(st$meta[[f]])
        st$meta[[f]] <- v
        if (unit_change && nrow(non_blank(st$treatments, "treatment")))
          st <- log_action(st, "Concentration unit label changed",
                           sprintf("%s = %s (values were not converted)", f, v))
        state(st)
      }
    }, ignoreInit = TRUE))
  })
}
