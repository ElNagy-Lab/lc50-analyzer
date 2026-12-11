# ---------------------------------------------------------------------------
# Generate the 14 synthetic LC50/LD50 example datasets.
# Run from the app root:  Rscript examples/synthetic/generate_synthetic_examples.R
#
# Every dataset is SIMULATED (software validation / demonstration only).
#  * Mortality probabilities come from drc's own model functions (fct$fct),
#    i.e. exactly the parameterisation the application fits.
#  * Deaths ~ Binomial(n, p) with a fixed seed; each dataset is drawn ONCE.
#  * Concentration range: solved from the generating curve so that expected
#    mortality runs from about 1.5% to 98.5% (or from 1% to 99% of the way
#    between estimated lower/upper limits). Datasets should contain NO 0% or
#    100% group; at most one of each is accepted, and the script stops if a
#    draw breaks that rule.
#  * Sample size per concentration: the smallest value from the ladder
#    100, 200, 500, 1000, 2000, 4000, 8000 whose expected counts give a margin
#    of at least 10 AIC units over every competitor with the same or fewer
#    parameters in the application's own pipeline (decided before sampling).
#  * The control (concentration 0) is stored as a separate control record
#    with 1% mortality, so the Abbott rule (5-20%) never alters the data.
#    For models with an estimated lower limit (c > 0), that baseline is
#    therefore a treatment-associated response (e.g. a carrier effect) that
#    is absent from the untreated control - a deliberate design choice.
# ---------------------------------------------------------------------------
suppressMessages(library(drc))
`%||%` <- function(a, b) if (is.null(a)) b else a

out_dir <- file.path("examples", "synthetic")

DESIGNS <- list(
  list(key = "STD_01", file = "STD_01_Probit_Preferred.csv", mode = "standard", model = "LN.2",
       label = "Probit-generated data \u2014 Probit preferred", par = c(b = 2, e = 10), K = 14, n = 1000, seed = 4101,
       about = "Generated from a probit (log-normal) model. Compare Probit and Logit in Standard mode: the Probit fit should be clearly better."),
  list(key = "STD_02", file = "STD_02_Logit_Preferred.csv", mode = "standard", model = "LL.2",
       label = "Logit-generated data \u2014 Logit preferred", par = c(b = -2, e = 10), K = 14, n = 1000, seed = 4102,
       about = "Generated from a logit (log-logistic) model. Compare Probit and Logit in Standard mode: the Logit fit should be clearly better."),
  list(key = "ADV_01", model = "LN.2", par = c(b = 2, e = 10), K = 16, n = 1000, seed = 5101,
       about = "Symmetric probit curve whose tails approach 0% and 100% quickly."),
  list(key = "ADV_02", model = "LL.2", par = c(b = -2, e = 10), K = 16, n = 1000, seed = 5102,
       about = "Symmetric logit curve with heavier tails than the probit."),
  list(key = "ADV_03", model = "LL.3", par = c(b = -2.5, d = 0.7, e = 10), K = 16, n = 500, seed = 5103,
       about = "Mortality levels off at about 70%: the upper limit must be estimated."),
  list(key = "ADV_04", model = "LL.3u", par = c(b = -2.5, c = 0.2, e = 10), K = 16, n = 200, seed = 5104,
       about = "About 20% mortality at the lowest concentrations (treatment-associated baseline): the lower limit must be estimated."),
  list(key = "ADV_05", model = "LL.4", par = c(b = -2.5, c = 0.1, d = 0.8, e = 10), K = 20, n = 1000, seed = 5105,
       about = "Symmetric curve between a 10% baseline and an 80% plateau: both limits estimated."),
  list(key = "ADV_06", model = "LL.5", par = c(b = -1.8, c = 0.1, d = 0.85, e = 10, f = 2.5), K = 20, n = 8000, seed = 5106,
       about = "Asymmetric log-logistic curve (asymmetry f = 2.5) between 10% and 85%. The fifth parameter is only identifiable with very large samples."),
  list(key = "ADV_07", model = "W1.2", par = c(b = -1.5, e = 10), K = 16, n = 200, seed = 5107,
       about = "Weibull type 1: mortality rises quickly at first and approaches 100% slowly."),
  list(key = "ADV_08", model = "W2.2", par = c(b = 1.5, e = 10), K = 16, n = 200, seed = 5108,
       about = "Weibull type 2: mortality rises slowly at first and then quickly to 100%."),
  # ADV_09 design history: attempt 1 (16 x 500, seed 5109; expected margin 18.3) drew a sample in which
  # LL.3 fitted 5.9 AIC units better, so LL.3 was selected (FAIL). One redesign: next ladder step,
  # 16 x 1000 (expected margin 34.9), new seed.
  list(key = "ADV_09", model = "W1.3", par = c(b = -2, d = 0.7, e = 10), K = 16, n = 1000, seed = 5209,
       about = "Weibull type 1 curve levelling off at about 70%.",
       history = "Attempt 1: 16 concentrations x 500, seed 5109 (expected margin 18.3) -> the sample favoured LL.3 by 5.9 AIC units and LL.3 was selected (FAIL). Attempt 2: 16 x 1000 (expected margin 34.9), seed 5209."),
  list(key = "ADV_10", model = "W2.3", par = c(b = 2, d = 0.7, e = 10), K = 16, n = 2000, seed = 5110,
       about = "Weibull type 2 curve levelling off at about 70%."),
  list(key = "ADV_11", model = "W1.4", par = c(b = -2, c = 0.1, d = 0.8, e = 10), K = 20, n = 4000, seed = 5111,
       about = "Weibull type 1 curve between a 10% baseline and an 80% plateau."),
  list(key = "ADV_12", model = "W2.4", par = c(b = 2, c = 0.1, d = 0.8, e = 10), K = 20, n = 4000, seed = 5112,
       about = "Weibull type 2 curve between a 10% baseline and an 80% plateau.")
)
for (i in seq_along(DESIGNS)) if ((DESIGNS[[i]]$mode %||% "advanced") != "standard") {
  d <- DESIGNS[[i]]
  DESIGNS[[i]]$mode <- "advanced"
  DESIGNS[[i]]$file <- sprintf("%s_%s_Preferred.csv", d$key, d$model)
  DESIGNS[[i]]$label <- sprintf("%s-generated data", d$model)
}

model_prob <- function(model, par, x) {
  f <- getExportedValue("drc", model)()
  as.numeric(f$fct(x, matrix(par, nrow = length(x), ncol = length(par), byrow = TRUE)))
}

# Concentrations: K levels evenly spaced on the log scale between the points where
# expected mortality is ~1.5% and ~98.5% (relative 1%-99% when a limit is estimated).
design_conc <- function(model, par, n, K) {
  nm <- names(par); cc <- if ("c" %in% nm) par[["c"]] else 0; dd <- if ("d" %in% nm) par[["d"]] else 1
  lo <- if ("c" %in% nm) cc + 0.01 * (dd - cc) else max(0.015, 6 / n)
  hi <- if ("d" %in% nm) cc + 0.99 * (dd - cc) else min(0.985, 1 - 6 / n)
  g <- 10^seq(-4, 5, length.out = 20000); pg <- model_prob(model, par, g)
  signif(10^seq(log10(g[which(pg >= lo)[1]]), log10(g[max(which(pg <= hi))]), length.out = K), 3)
}

generate_one <- function(d) {
  set.seed(d$seed)
  p <- model_prob(d$model, d$par, d$conc)
  dead <- stats::rbinom(length(d$conc), d$n, p)
  ctrl_dead <- stats::rbinom(1, d$n, 0.01)
  if (sum(dead == 0) > 1 || sum(dead == d$n) > 1)
    stop(sprintf("%s: %d groups with 0%% and %d with 100%% mortality (at most one of each allowed)", d$key, sum(dead == 0), sum(dead == d$n)))
  data.frame(Record_Type = c("control", rep("treatment", length(d$conc))),
             Concentration = c(0, d$conc), Exposed = d$n, Dead = c(ctrl_dead, dead))
}

for (i in seq_along(DESIGNS)) DESIGNS[[i]]$conc <- design_conc(DESIGNS[[i]]$model, DESIGNS[[i]]$par, DESIGNS[[i]]$n, DESIGNS[[i]]$K)

manifest <- do.call(rbind, lapply(DESIGNS, function(d) {
  utils::write.csv(generate_one(d), file.path(out_dir, d$file), row.names = FALSE, fileEncoding = "UTF-8")
  data.frame(key = d$key, file = d$file, mode = d$mode, generating_model = d$model, label = d$label,
             parameters = paste(sprintf("%s = %g", names(d$par), d$par), collapse = ", "),
             n_concentrations = length(d$conc), exposed_per_concentration = d$n,
             concentration_range = sprintf("%g\u2013%g mg/L", min(d$conc), max(d$conc)),
             seed = d$seed, description = d$about, design_history = d$history %||% "", stringsAsFactors = FALSE)
}))
utils::write.csv(manifest, file.path(out_dir, "synthetic_manifest.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Wrote %d datasets and synthetic_manifest.csv to %s\n", nrow(manifest), out_dir))
