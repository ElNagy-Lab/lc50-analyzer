# ---------------------------------------------------------------------------
# Constants shared by the data model, validation and UI layers.
# ---------------------------------------------------------------------------

APP_NAME <- "LC50/LD50 Analyzer"
APP_VERSION <- "0.1.0"

# Raw tables store every user-entered value as character, exactly as typed.
# Parsing happens in derive_rows(); the raw text is never rewritten.
TREATMENT_RAW_COLS <- c("row_id", "concentration", "replicate_id", "total",
                        "dead", "exp_unit", "notes", "unit")
CONTROL_RAW_COLS   <- c("row_id", "control_type", "replicate_id", "total",
                        "dead", "exp_unit", "notes")

# Human-readable labels used in grids, messages and exports.
COL_LABELS <- c(
  row_id        = "ID",
  concentration = "Concentration",
  replicate_id  = "Replicate ID",
  total         = "Total Exposed",
  dead          = "Dead",
  alive         = "Alive",
  mortality     = "Mortality (%)",
  exp_unit      = "Experimental Unit",
  notes         = "Notes",
  unit          = "Unit (row)",
  control_type  = "Control Type",
  control_label = "Group"
)


CONC_UNITS <- c("mg/L", "\u00b5g/L", "ng/L", "mg/mL", "\u00b5g/mL", "mg/kg", "\u00b5g/g",
                "ppm", "ppb", "% v/v", "\u00b5g/cm\u00b2", "Other")

DURATION_UNITS <- c("h", "d", "min")

# Fixed control rule (single control, always required):
#   control mortality <= 5%       -> no correction
#   5% < control mortality <= 20% -> Abbott correction is applied
#   control mortality > 20%       -> data invalid (blocking error)
CONTROL_RULE <- list(no_correction_max = 5, max_accept = 20)

# Tunable heuristics for scientific warnings (not validity rules).
QC_DEFAULTS <- list(
  min_distinct_conc       = 3,     # fewer positive concentrations -> warning
  min_intermediate_design = 3,     # design recommendation (info only)
  max_adjacent_ratio      = 10,    # spacing warning if c[i+1]/c[i] exceeds this
  nonmono_drop_pp         = 10,    # decrease (percentage points) worth a warning
  small_n_per_conc        = 10,    # pooled exposed per concentration
  rep_heterogeneity_p     = 0.05,  # replicate heterogeneity chi-square p-value
  rep_range_pp            = 50,    # replicate mortality range flag (pp)
  total_outlier_factor    = 5      # Total Exposed far from the median -> check
)

SEVERITY_LEVELS <- c("error", "incomplete", "warning", "info")
SEVERITY_LABELS <- c(error = "Blocking error", incomplete = "Incomplete",
                     warning = "Scientific warning", info = "Information")

STATUS_LABELS <- c(
  empty    = "Empty",
  editing  = "Editing",
  warnings = "Warnings Found",
  errors   = "Validation Errors",
  ready    = "Ready for Analysis"
)

# Header names that indicate a header row was pasted into the data area.
HEADER_WORDS <- c("concentration", "conc", "dose", "total", "total exposed",
                  "n", "exposed", "dead", "deaths", "alive", "mortality",
                  "mortality (%)", "replicate", "replicate id", "notes", "id")
