# ---------------------------------------------------------------------------
# Standard analysis engine: Probit and Logit concentration-response models.
#
# Implementation notes (verified against ecotox 1.4.4 source and behaviour):
#  * ecotox::LC_probit() fails for any non-NULL conf_type ("object 'var_b0' not
#    found"); ecotox::LC_logit() ignores conf_type and always returns fiducial
#    limits. Neither can therefore provide delta-method limits, so this module
#    fits the models itself with stats::glm() and implements:
#      - fiducial limits (Fieller/Finney 1971, eq. 4.35), as in ecotox
#      - delta-method limits on the log10 scale
#    ecotox and MASS::dose.p are used as independent checks in the tests.
#  * Model: glm(cbind(dead, alive) ~ log10(conc), binomial(link)) on the
#    grouped data (one binomial observation per concentration). No prior
#    weights are combined with the two-column response.
#  * With Abbott correction the response is the corrected proportion with
#    prior weights = number exposed (non-integer "successes"); this is stated
#    in every output because likelihood-based statistics become approximate.
#  * Heterogeneity: if the Pearson goodness-of-fit p-value < het_sig, the
#    covariance matrix is multiplied by h = X2/df and t(df) replaces z
#    (Finney 1971, p. 72).
# ---------------------------------------------------------------------------

ANALYSIS_DEFAULTS <- list(models = "both", conf_level = 0.95, conf_type = "fl",
                          het_sig = 0.15, exclusions = data.frame(
                            concentration = numeric(), reason = character(),
                            stringsAsFactors = FALSE))

LINKS <- c(probit = "Probit", logit = "Logit")
FOCUS_P <- c(10, 20, 30, 40, 50, 60, 70, 80, 90)

quantile_fun <- function(link) if (link == "probit") stats::qnorm else stats::qlogis
cdf_fun <- function(link) if (link == "probit") stats::pnorm else stats::plogis

# ---------------------------------------------------------------------------
# Data preparation: from the validated app state to the data used for fitting.
# Returns observation tracking for every raw row and every concentration.
# ---------------------------------------------------------------------------
prepare_fit_data <- function(state, settings = ANALYSIS_DEFAULTS) {
  msgs <- validate_dataset(state)
  a <- build_analysis_dataset(state, msgs)
  if (!isTRUE(a$ready))
    stop("The dataset is not ready for analysis: resolve blocking errors and incomplete rows first.")
  cstat_ok <- a$control_status %in% c("ok", "correctable")
  if (!cstat_ok) stop("Valid control data are required (control mortality must be 20% or less).")

  unit <- if (identical(state$meta$conc_unit, "Other")) state$meta$conc_unit_other else state$meta$conc_unit
  d <- derive_rows(state$treatments, "treatment")
  live <- !d$blank
  usable <- usable_rows(d, "treatment")

  # Row-level tracking (raw rows are never modified)
  rows <- data.frame(row_id = d$row_id[live], concentration_raw = d$concentration[live],
                     concentration = d$conc_num[live], total = d$total_num[live],
                     dead = d$dead_num[live], status = "used", reason = "",
                     stringsAsFactors = FALSE)
  rows$status[!usable[live]] <- "excluded"
  rows$reason[!usable[live]] <- "Invalid or incomplete row (see validation)"

  cs <- concentration_summary(state$treatments)
  log <- data.frame(stage = character(), concentration = numeric(), action = character(),
                    reason = character(), stringsAsFactors = FALSE)
  add_log <- function(stage, conc, action, reason)
    log <<- rbind(log, data.frame(stage = stage, concentration = conc, action = action,
                                  reason = reason, stringsAsFactors = FALSE))

  # Grouping of rows with the same concentration
  dup <- cs$concentration[cs$n_records > 1]
  for (cc in dup) add_log("Preparation", cc, "Combined",
    sprintf("%d rows with this concentration summed into one binomial observation",
            cs$n_records[cs$concentration == cc]))

  keep <- rep(TRUE, nrow(cs))     # all concentrations, including 0% and 100%, are used

  # User exclusions (explicit audit trail)
  ex <- settings$exclusions
  if (NROW(ex)) for (i in seq_len(nrow(ex))) {
    hit <- abs(cs$concentration - ex$concentration[i]) < 1e-12
    if (any(hit & keep)) add_log("User exclusion", ex$concentration[i], "Excluded", ex$reason[i])
    keep <- keep & !hit
  }
  for (cc in cs$concentration[!keep]) {
    idx <- !is.na(rows$concentration) & abs(rows$concentration - cc) < 1e-12 & rows$status == "used"
    rows$status[idx] <- "excluded"
    rows$reason[idx] <- log$reason[which(abs(log$concentration - cc) < 1e-12)[1]] %||% "Excluded"
  }

  fit <- cs[keep, c("concentration", "n_records", "total_exposed", "total_dead",
                    "pooled_mortality", "mean_replicate_mortality", "sd_replicate_mortality")]
  names(fit) <- c("concentration", "n_rows", "n", "dead", "observed_pct", "mean_row_pct", "sd_row_pct")
  fit$alive <- fit$n - fit$dead
  fit$log10_conc <- log10(fit$concentration)
  fit$p_obs <- fit$dead / fit$n

  # Abbott correction (decided by the control rule; applied once, here only)
  corr <- a$correction
  cm <- a$control_mortality
  fit$p_fit <- fit$p_obs
  fit$corrected_pct <- NA_real_
  if (identical(corr$method, "abbott")) {
    pc <- (fit$p_obs - cm / 100) / (1 - cm / 100)
    fit$corrected_pct <- 100 * pc
    neg <- pc < 0
    for (cc in fit$concentration[neg]) add_log("Abbott correction", cc, "Set to 0 for fitting",
      "Corrected mortality was negative; a binomial model needs proportions between 0 and 1. The negative value is kept in the reports.")
    fit$p_fit <- pmin(pmax(pc, 0), 1)
    add_log("Abbott correction", NA, "Applied",
            sprintf("Control mortality %.2f%%; corrected proportions fitted with weights = number exposed (non-integer responses).", cm))
  }
  rownames(fit) <- NULL
  list(fit = fit, rows = rows, log = log, unit = unit, control = a$controls,
       control_mortality = cm, correction = corr$method,
       tested_range = range(fit$concentration), meta = state$meta,
       n_raw_rows = sum(live), analysis = a)
}

# ---------------------------------------------------------------------------
# Fit one model
# ---------------------------------------------------------------------------
fit_lc_model <- function(prep, link = c("probit", "logit"), conf_level = 0.95,
                         conf_type = c("fl", "dm"), het_sig = 0.15, p = 1:99) {
  link <- match.arg(link); conf_type <- match.arg(conf_type)
  fd <- prep$fit
  out <- list(link = link, name = LINKS[[link]], status = "failed", messages = character(),
              conf_level = conf_level, conf_type = conf_type, het_sig = het_sig)
  note <- function(...) out$messages <<- c(out$messages, sprintf(...))
  k <- nrow(fd)
  if (k < 2) { note("At least two usable concentrations are required; %d available.", k); return(out) }
  inter <- sum(fd$p_fit > 0 & fd$p_fit < 1)
  if (inter == 0) {
    ord <- order(fd$concentration)
    if (!is.unsorted(fd$p_fit[ord]))
      note("Complete separation: every concentration has 0%% or 100%% mortality with no overlap. Maximum-likelihood estimates do not exist (the slope is unbounded).")
    else note("No intermediate responses; the model cannot be estimated reliably.")
    return(out)
  }
  abbott <- identical(prep$correction, "abbott")
  warns <- character()
  model <- tryCatch(withCallingHandlers(
    if (abbott) stats::glm(p_fit ~ log10_conc, family = stats::binomial(link = link), data = fd, weights = n)
    else stats::glm(cbind(dead, alive) ~ log10_conc, family = stats::binomial(link = link), data = fd),
    warning = function(w) {
      if (!grepl("non-integer", conditionMessage(w))) warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) e)
  if (inherits(model, "error")) { note("Model fitting failed: %s", conditionMessage(model)); return(out) }
  for (w in unique(warns)) note("glm warning: %s", w)
  cf <- stats::coef(model)
  V0 <- tryCatch(stats::vcov(model), error = function(e) NULL)
  if (any(is.na(cf)) || is.null(V0) || any(!is.finite(V0))) {
    note("Coefficients or their covariance matrix could not be estimated."); return(out)
  }
  b0 <- unname(cf[1]); b1 <- unname(cf[2])
  df <- stats::df.residual(model)
  pr <- stats::residuals(model, type = "pearson")
  X2 <- sum(pr^2)
  pgof <- if (df > 0) stats::pchisq(X2, df, lower.tail = FALSE) else NA_real_
  het_used <- !is.na(pgof) && pgof < het_sig
  h <- if (het_used) X2 / df else 1
  V <- V0 * h
  alpha <- 1 - conf_level
  crit <- if (het_used) stats::qt(1 - alpha / 2, df) else stats::qnorm(1 - alpha / 2)
  se0 <- sqrt(diag(V0)); se <- sqrt(diag(V))
  if (df == 0) note("Residual degrees of freedom are 0 (two concentrations): the goodness-of-fit test cannot be computed.")
  if (het_used) note("Pearson goodness-of-fit p = %.4g < %.2f: heterogeneity factor h = %.4g applied to the covariance matrix and t(%d) used for confidence limits.",
                     pgof, het_sig, h, df)
  if (!model$converged) note("The fitting algorithm did not converge.")
  if (b1 <= 0) note("The estimated slope is not positive: mortality does not increase with concentration. LC estimates are not meaningful.")
  rel_se <- se[2] / abs(b1)
  if (is.finite(rel_se) && rel_se > 0.5) note("The slope is poorly determined (SE is %.0f%% of the estimate); estimates are unstable.", 100 * rel_se)
  if (abs(b1) > 50 || se[2] > 50) note("Very large slope or standard error: possible quasi-complete separation.")
  if (abbott) note("Abbott-corrected proportions were fitted with weights = number exposed. Responses are not integer counts, so the log-likelihood, AIC, BIC and goodness-of-fit statistics are approximate.")

  # Coefficient table
  stat <- cf / se
  pval <- if (het_used) 2 * stats::pt(abs(stat), df, lower.tail = FALSE) else 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
  coefs <- data.frame(parameter = c("Intercept", "Slope (log10 concentration)"),
                      estimate = unname(cf), std_error = unname(se),
                      std_error_unadjusted = unname(se0),
                      statistic = unname(stat), statistic_type = if (het_used) "t" else "z",
                      p_value = unname(pval),
                      lower = unname(cf - crit * se), upper = unname(cf + crit * se),
                      stringsAsFactors = FALSE)

  # LC estimates
  q <- quantile_fun(link)(p / 100)
  m <- (q - b0) / b1
  v00 <- V[1, 1]; v11 <- V[2, 2]; v01 <- V[1, 2]
  g <- crit^2 * v11 / b1^2
  lcl <- ucl <- rep(NA_real_, length(p))
  ci_status <- rep("ok", length(p))
  if (b1 <= 0) {
    ci_status[] <- "not estimable (non-positive slope)"
  } else if (conf_type == "fl") {
    if (g >= 1) {
      ci_status[] <- sprintf("fiducial limits undefined (g = %.3g \u2265 1; slope not significantly different from 0)", g)
    } else {
      p1 <- (g / (1 - g)) * (m + v01 / v11)
      inner <- v00 + 2 * v01 * m + m^2 * v11 - g * (v00 - v01^2 / v11)
      p3 <- (crit / ((1 - g) * abs(b1))) * sqrt(pmax(inner, 0))
      lcl <- m + p1 - p3; ucl <- m + p1 + p3
      ci_status[inner < 0] <- "fiducial limits undefined"
      lcl[inner < 0] <- NA; ucl[inner < 0] <- NA
      if (g > 0.4) note("g = %.3g > 0.4: fiducial limits are wide and asymmetric (Finney: g is seldom above 0.4 for good data).", g)
    }
  } else {
    se_m <- sqrt(pmax(v00 + 2 * m * v01 + m^2 * v11, 0)) / abs(b1)
    lcl <- m - crit * se_m; ucl <- m + crit * se_m
  }
  rng <- prep$tested_range
  lc <- 10^m
  extrap <- lc < rng[1] | lc > rng[2]
  wide <- !is.na(lcl) & (10^ucl / 10^lcl) > 10
  flag <- ifelse(rep(b1 <= 0, length(p)), "not estimable",
          ifelse(extrap & (p <= 5 | p >= 95), "extrapolation (extreme percentile; very uncertain)",
          ifelse(extrap, "extrapolation (outside tested range)",
          ifelse(wide, "wide interval (upper/lower > 10)", "within tested range"))))
  lc_table <- data.frame(model = LINKS[[link]], p = p, lc = if (b1 > 0) lc else NA_real_,
                         lower = 10^lcl, upper = 10^ucl, log10_lc = if (b1 > 0) m else NA_real_,
                         conf_level = conf_level,
                         ci_method = if (conf_type == "fl") "Fiducial (Fieller)" else "Delta method (log10 scale)",
                         extrapolated = extrap, status = ifelse(ci_status == "ok", flag, ci_status),
                         stringsAsFactors = FALSE)

  # Observation-level diagnostics
  fitted_p <- stats::fitted(model)
  hat <- stats::hatvalues(model)
  dr <- stats::residuals(model, type = "deviance")
  y_dead <- fd$p_fit * fd$n
  diag <- data.frame(model = LINKS[[link]], concentration = fd$concentration, log10_conc = fd$log10_conc,
                     n = fd$n, observed_dead = y_dead, observed_alive = fd$n - y_dead,
                     observed_pct = 100 * fd$p_fit, predicted_pct = 100 * fitted_p,
                     expected_dead = fd$n * fitted_p, expected_alive = fd$n * (1 - fitted_p),
                     pearson_residual = unname(pr), deviance_residual = unname(dr),
                     std_pearson_residual = unname(pr / sqrt(pmax(1 - hat, 1e-12))),
                     std_deviance_residual = unname(dr / sqrt(pmax(1 - hat, 1e-12))),
                     leverage = unname(hat), stringsAsFactors = FALSE)
  diag$warning <- ifelse(diag$expected_dead < 5 | diag$expected_alive < 5,
                         "expected count < 5 (chi-square approximation weak)", "")
  diag$warning <- ifelse(abs(diag$pearson_residual) > 2,
                         trimws(paste(diag$warning, "| large residual (|r| > 2)"), whitespace = "[ |]"), diag$warning)

  ll <- as.numeric(stats::logLik(model))
  summ <- data.frame(model = LINKS[[link]],
                     formula = sprintf("%s(P) = b0 + b1 \u00b7 log10(concentration)", LINKS[[link]]),
                     converged = model$converged, n_concentrations = k, n_exposed = sum(fd$n),
                     log_likelihood = ll, deviance = model$deviance, df_residual = df,
                     null_deviance = model$null.deviance, df_null = model$df.null,
                     lr_chisq = model$null.deviance - model$deviance,
                     lr_df = model$df.null - df,
                     lr_p = stats::pchisq(model$null.deviance - model$deviance, model$df.null - df, lower.tail = FALSE),
                     aic = stats::AIC(model), bic = stats::BIC(model),
                     pearson_chisq = X2, pearson_df = df, pearson_p = pgof,
                     heterogeneity_factor = h, heterogeneity_applied = het_used,
                     critical_value = crit, g = g, approximate_likelihood = abbott,
                     stringsAsFactors = FALSE)
  # Status: failed > unreliable > warnings > success. Convergence alone is
  # never taken as evidence of reliability.
  other_msgs <- setdiff(out$messages, out$messages[grepl("^Abbott-corrected proportions", out$messages)])
  out$status <- if (b1 <= 0 || !model$converged) "failed"
    else if (g >= 1 || any(grepl("unstable|separation", other_msgs))) "unreliable"
    else if (length(other_msgs) || any(extrap[p == 50])) "warnings"
    else "success"
  out$model <- model; out$coefs <- coefs; out$lc <- lc_table; out$diag <- diag; out$summary <- summ
  out$V <- V; out$crit <- crit; out$b <- c(b0, b1)
  out
}

# Fitted curve with a pointwise confidence band (link scale, het-adjusted).
curve_data <- function(fit, from, to, n = 200) {
  x <- seq(log10(from), log10(to), length.out = n)
  eta <- fit$b[1] + fit$b[2] * x
  se <- sqrt(pmax(fit$V[1, 1] + 2 * x * fit$V[1, 2] + x^2 * fit$V[2, 2], 0))
  F <- cdf_fun(fit$link)
  data.frame(model = fit$name, concentration = 10^x, pct = 100 * F(eta),
             lower = 100 * F(eta - fit$crit * se), upper = 100 * F(eta + fit$crit * se))
}

# Run the requested model(s) on the same prepared data.
run_standard_analysis <- function(state, settings = ANALYSIS_DEFAULTS) {
  prep <- prepare_fit_data(state, settings)
  links <- switch(settings$models, both = c("probit", "logit"), probit = "probit", logit = "logit")
  fits <- setNames(lapply(links, function(l) fit_lc_model(prep, l, settings$conf_level,
                                                          settings$conf_type, settings$het_sig)), links)
  list(prep = prep, fits = fits, settings = settings, time = Sys.time(),
       comparison = if (length(fits) == 2) compare_models(fits) else NULL,
       versions = analysis_versions())
}

# Evidence-based comparison (no automatic winner).
compare_models <- function(fits) {
  ok <- vapply(fits, function(f) !is.null(f$summary), TRUE)
  if (!all(ok)) return(list(table = NULL, notes = "Comparison not available: at least one model could not be fitted."))
  s <- do.call(rbind, lapply(fits, `[[`, "summary"))
  lc50 <- do.call(rbind, lapply(fits, function(f) f$lc[f$lc$p == 50, ]))
  tab <- data.frame(
    statistic = c("LC50", "LC50 lower limit", "LC50 upper limit", "Slope", "Log-likelihood",
                  "Deviance", "Pearson X\u00b2", "Pearson GOF p-value", "AIC", "Heterogeneity factor"),
    probit = c(lc50$lc[1], lc50$lower[1], lc50$upper[1], fits$probit$b[2], s$log_likelihood[1],
               s$deviance[1], s$pearson_chisq[1], s$pearson_p[1], s$aic[1], s$heterogeneity_factor[1]),
    logit = c(lc50$lc[2], lc50$lower[2], lc50$upper[2], fits$logit$b[2], s$log_likelihood[2],
              s$deviance[2], s$pearson_chisq[2], s$pearson_p[2], s$aic[2], s$heterogeneity_factor[2]),
    df = c(NA, NA, NA, NA, NA, s$df_residual[1], s$pearson_df[1], NA, NA, NA),
    stringsAsFactors = FALSE)
  # Which model has the better value for each fit statistic ("" = not a fit
  # statistic, or a tie). Used only to shade cells green.
  rule <- c(NA, NA, NA, NA, "higher", "lower", "lower", "higher", "lower", "lower")
  tab$better <- vapply(seq_len(nrow(tab)), function(i) {
    a <- tab$probit[i]; b <- tab$logit[i]
    if (is.na(rule[i]) || !is.finite(a) || !is.finite(b) || abs(a - b) < 1e-9 * max(1, abs(a), abs(b))) return("")
    if ((rule[i] == "lower") == (a < b)) "probit" else "logit"
  }, "")
  rel <- abs(lc50$lc[1] - lc50$lc[2]) / mean(lc50$lc)
  overlap <- !anyNA(c(lc50$lower, lc50$upper)) && lc50$lower[1] <= lc50$upper[2] && lc50$lower[2] <= lc50$upper[1]
  daic <- s$aic[1] - s$aic[2]
  notes <- c(
    sprintf("Both models were fitted to the same %d concentrations (%d residual df each), so AIC values are comparable.",
            s$n_concentrations[1], s$df_residual[1]),
    sprintf("LC50 estimates differ by %.1f%% of their mean; their confidence intervals %s.",
            100 * rel, if (overlap) "overlap" else "do not overlap"),
    if (is.finite(daic)) sprintf("AIC difference (Probit \u2212 Logit) = %.2f. Differences below about 2 give little support for either model; AIC indicates relative fit only and does not show that a model is scientifically correct.", daic),
    "The Pearson chi-square goodness-of-fit test checks whether each model is compatible with the observed data; it is not a test of which link function is better.",
    if (any(s$approximate_likelihood)) "Abbott-corrected responses make likelihood-based comparisons (AIC) approximate.")
  list(table = tab, notes = notes, lc50_rel_diff = rel, ci_overlap = overlap, delta_aic = daic)
}

analysis_versions <- function() {
  pk <- c("shiny", "bslib", "ggplot2", "DT", "openxlsx", "readr", "ecotox", "MASS")
  data.frame(component = c("R", pk), version = c(R.version.string, vapply(pk, function(p)
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed"), "")),
    stringsAsFactors = FALSE)
}

FIT_STATUS_LABELS <- c(success = "Successful fit", warnings = "Fit completed with warnings",
                       unreliable = "Unreliable estimation", failed = "Failed estimation")
