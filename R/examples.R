# ---------------------------------------------------------------------------
# Example datasets.
#  * 14 synthetic validation datasets (examples/synthetic, described by
#    synthetic_manifest.csv): 2 for Standard mode, 12 for Advanced mode.
#  * "Data with Errors" (examples/problem_example.csv), unchanged.
#  * Two internal fixtures used only by the test suite (tests/fixtures);
#    they are not shown in the Examples dialog.
# ---------------------------------------------------------------------------

app_root <- function() {
  for (p in c(".", "..", file.path("..", ".."))) if (dir.exists(file.path(p, "examples"))) return(normalizePath(p))
  stop("examples/ directory not found")
}
example_dir <- function() file.path(app_root(), "examples")

synthetic_manifest <- function() {
  f <- file.path(example_dir(), "synthetic", "synthetic_manifest.csv")
  if (!file.exists(f)) return(data.frame())
  utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8")
}

example_catalog <- function() {
  m <- synthetic_manifest()
  syn <- if (nrow(m)) lapply(seq_len(nrow(m)), function(i) list(
    key = m$key[i], group = if (m$mode[i] == "standard") "Standard Mode Examples" else "Advanced Mode Examples",
    target = m$mode[i], path = file.path("examples", "synthetic", m$file[i]), synthetic = TRUE,
    label = m$label[i], description = m$description[i],
    detail = sprintf("Generating model %s (%s); %d concentrations (%s), %d exposed each; seed %d.",
                     m$generating_model[i], m$parameters[i], m$n_concentrations[i], m$concentration_range[i],
                     m$exposed_per_concentration[i], m$seed[i]),
    meta = list(experiment_name = sprintf("%s \u2014 %s (synthetic)", m$key[i], m$label[i]), endpoint = "LC50",
                duration = 24, duration_unit = "h", conc_unit = "mg/L"))) else list()
  errors <- list(key = "problems", group = "Data Validation Example", target = "data", synthetic = FALSE,
                 path = file.path("examples", "problem_example.csv"), label = "Data with Errors",
                 description = "Rows with typical entry errors (dead > exposed, unit text, decimal comma, negative and zero concentration, missing values) to demonstrate validation. No control.",
                 detail = "", meta = list(experiment_name = "Validation demo", conc_unit = "mg/L"))
  stats::setNames(c(syn, list(errors)), c(vapply(syn, `[[`, "", "key"), "problems"))
}

# Internal fixtures for the test suite (not listed in the interface).
EXAMPLE_FIXTURES <- list(
  grouped = list(path = file.path("tests", "fixtures", "grouped_example.csv"), target = "data",
                 label = "Fixture: grouped data with duplicate batch",
                 meta = list(experiment_name = "Larvicide trial A (example)", endpoint = "LC50",
                             duration = 24, duration_unit = "h", conc_unit = "mg/L")),
  abbott = list(path = file.path("tests", "fixtures", "abbott_example.csv"), target = "data",
                label = "Fixture: control at 10% (Abbott correction)",
                meta = list(experiment_name = "Larvicide trial B (example)", endpoint = "LC50",
                            duration = 48, duration_unit = "h", conc_unit = "mg/L")))

find_example <- function(key) {
  ex <- example_catalog()[[key]] %||% EXAMPLE_FIXTURES[[key]]
  if (is.null(ex)) stop("Unknown example: ", key)
  ex
}

example_preview <- function(key) {
  ex <- find_example(key)
  utils::read.csv(file.path(app_root(), ex$path), stringsAsFactors = FALSE, check.names = FALSE)
}

load_example <- function(key) {
  ex <- find_example(key)
  st <- new_state()
  src <- read_source(file.path(app_root(), ex$path))
  imp <- apply_mapping(src$data, guess_mapping(names(src$data)), src$text_typed, st)
  st$treatments <- imp$treatments
  st$controls <- imp$controls
  st$next_id <- imp$next_id
  for (k in names(ex$meta)) st$meta[[k]] <- ex$meta[[k]]
  log_action(st, "Example loaded", ex$label)
}
