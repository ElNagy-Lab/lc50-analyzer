# ---------------------------------------------------------------------------
# Advanced analysis engine: candidate dose-response models fitted with drc,
# compared on the same observations, and selected by documented rules.
#
# Verified against drc 4.0-0 (installed version and manual):
#  * drm(p ~ conc, weights = n, type = "binomial") gives the binomial
#    likelihood with the same constant as glm(): LL.2 reproduces the
#    Standard-mode Logit exactly and LN.2 the Probit (same LC50 and
#    log-likelihood), so AIC/BIC are comparable across all candidates.
#  * In drc, b < 0 means mortality increases with concentration.
#  * ED() defaults to RELATIVE levels (halfway between the fitted lower and
#    upper limits). For mortality the LC50 is the concentration giving 50%
#    mortality, so type = "absolute" is used with response levels p / 100.
#  * ED() returns NaN for levels the fitted curve cannot reach (e.g. 99% when
#    the upper limit is below 0.99); these are reported as not reachable.
#  * vcov. accepts a matrix, used to apply the heterogeneity factor.
#  * Confidence limits: delta method on the log scale,
#    LC * exp(+/- crit * SE / LC), consistent with Standard mode and never
#    negative. (drc's own "delta" interval is symmetric on the original scale.)
#  * The control (concentration 0) is not passed to the models, as in
#    Standard mode: Abbott correction (5-20% control mortality) is applied in
#    the shared data preparation, and the control is reported separately.
# ---------------------------------------------------------------------------

ADV_MODELS <- data.frame(
  id = c("LN.2", "LL.2", "LL.3", "LL.3u", "LL.4", "LL.5", "W1.2", "W2.2", "W1.3", "W2.3", "W1.4", "W2.4"),
  label = c("LN.2 (Probit)", "LL.2 (Logit)", "LL.3", "LL.3u", "LL.4", "LL.5", "W1.2", "W2.2", "W1.3", "W2.3", "W1.4", "W2.4"),
  family = c("Log-normal", "Log-logistic", "Log-logistic", "Log-logistic", "Log-logistic", "Generalised log-logistic",
             "Weibull type 1", "Weibull type 2", "Weibull type 1", "Weibull type 2", "Weibull type 1", "Weibull type 2"),
  npar = c(2, 2, 3, 3, 4, 5, 2, 2, 3, 3, 4, 4),
  lower = c("fixed at 0", "fixed at 0", "fixed at 0", "estimated", "estimated", "estimated",
            "fixed at 0", "fixed at 0", "fixed at 0", "fixed at 0", "estimated", "estimated"),
  upper = c("fixed at 1", "fixed at 1", "estimated", "fixed at 1", "estimated", "estimated",
            "fixed at 1", "fixed at 1", "estimated", "estimated", "estimated", "estimated"),
  note = c("Same model as the Standard-mode Probit (log-normal tolerance distribution).",
           "Same model as the Standard-mode Logit (log-logistic tolerance distribution).",
           "Estimates a maximum mortality (upper limit) that may be below 100%.",
           "Estimates a background mortality (lower limit) above 0%.",
           "Estimates both the lower and the upper mortality limit.",
           "Adds an asymmetry parameter; use only with many concentrations.",
           "Asymmetric sigmoid (type 1); two parameters like Probit/Logit.",
           "Asymmetric sigmoid (type 2), mirror-image asymmetry of type 1.",
           "Weibull type 1 with an estimated upper limit.",
           "Weibull type 2 with an estimated upper limit.",
           "Weibull type 1 with estimated lower and upper limits.",
           "Weibull type 2 with estimated lower and upper limits."),
  stringsAsFactors = FALSE)
ADV_MODELS$min_conc <- ADV_MODELS$npar + 1     # at least one residual degree of freedom

PARAM_MEANING <- c(b = "Slope (steepness; negative = mortality increases with concentration)",
                   c = "Lower limit (background mortality)", d = "Upper limit (maximum mortality)",
                   e = "Inflection point (ED50 relative to the fitted limits)", f = "Asymmetry")

ADV_STATUS <- c(not_fitted = "Not fitted (too few concentrations)", failed = "Failed to converge",
                implausible = "Converged \u2013 implausible or unstable", poor_fit = "Converged \u2013 poor fit",
                adequate = "Adequate fit")
ADV_DEFAULTS <- list(strategy = "auto", models = ADV_MODELS$id, single = "LL.2", conf_level = 0.95,
                     het_sig = 0.15, exclusions = data.frame(concentration = numeric(), reason = character(),
                                                             stringsAsFactors = FALSE))
LIMIT_TOL <- 0.01           # tolerance for fitted limits outside [0, 1]
GOF_ALPHA <- 0.05
UNSTABLE_REL_SE <- 1        # SE(LC50) / LC50 above this = unstable estimate

drc_fct <- function(id) getExportedValue("drc", id)()

# Wrapper: any numerical failure after fitting (e.g. a singular Hessian under
# complete separation, which makes drc's fitted()/vcov() stop) marks this
# model as failed instead of stopping the whole analysis.
fit_drc_model <- function(prep, id, conf_level = 0.95, het_sig = 0.15, p = 1:99) {
  tryCatch(fit_drc_model_inner(prep, id, conf_level, het_sig, p), error = function(e) {
    meta <- ADV_MODELS[ADV_MODELS$id == id, ]
    list(id = id, label = meta$label, family = meta$family, npar = meta$npar, status = "failed", eligible = FALSE,
         messages = sprintf("Numerical failure after fitting: %s", conditionMessage(e)),
         problems = sprintf("numerical failure (%s)", conditionMessage(e)))
  })
}

fit_drc_model_inner <- function(prep, id, conf_level = 0.95, het_sig = 0.15, p = 1:99) {
  meta <- ADV_MODELS[ADV_MODELS$id == id, ]
  fd <- prep$fit; k <- nrow(fd)
  out <- list(id = id, label = meta$label, family = meta$family, npar = meta$npar, messages = character(),
              status = "failed", eligible = FALSE)
  note <- function(...) out$messages <<- c(out$messages, sprintf(...))
  if (k < meta$min_conc) {
    out$status <- "not_fitted"
    note("Needs at least %d concentrations (%d parameters + 1 residual df); %d available.", meta$min_conc, meta$npar, k)
    return(out)
  }
  d <- data.frame(conc = fd$concentration, p = fd$p_fit, n = fd$n)
  warns <- character()
  m <- tryCatch(withCallingHandlers(
    drc::drm(p ~ conc, weights = n, data = d, fct = drc_fct(id), type = "binomial",
             control = drc::drmc(relTol = 1e-12, maxIt = 2000, errorm = TRUE, noMessage = TRUE)),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }),
    error = function(e) e)
  if (inherits(m, "error")) { note("drm() failed: %s", conditionMessage(m)); return(out) }
  if (!isTRUE(m$fit$convergence)) { note("The optimiser did not converge."); return(out) }
  for (w in unique(warns)) note("drc warning: %s", w)
  cf <- stats::coef(m); np <- length(cf)
  pnames <- sub(":\\(Intercept\\)$", "", names(cf))
  V0 <- tryCatch(stats::vcov(m), error = function(e) NULL)
  # Binomial log-likelihood. drc 4.0-0 computes sum(log(choose(total, success)))
  # - ovalue, and choose() overflows to Inf once a group has more than ~1030
  # organisms, making every model "non-finite". The same formula is evaluated
  # here with lgamma (identical result when drc's is finite; also valid for the
  # non-integer successes of Abbott-corrected data).
  succ <- fd$p_fit * fd$n
  ll <- sum(lgamma(fd$n + 1) - lgamma(succ + 1) - lgamma(fd$n - succ + 1)) - m$fit$ovalue
  pi_hat <- as.numeric(stats::fitted(m))
  y <- fd$p_fit * fd$n
  df <- k - np
  # Goodness-of-fit is not defined when fitted probabilities lie OUTSIDE 0-1
  # (limits beyond 0-100% can even give a negative "X2"). Probabilities equal
  # to 0 or 1 in floating point (e.g. a Weibull curve at the highest
  # concentration) are a valid limit of the curve and are kept, bounded away
  # from 0/1 only to avoid dividing by zero.
  valid_p <- all(is.finite(pi_hat) & pi_hat > -1e-8 & pi_hat < 1 + 1e-8)
  pi_c <- pmin(pmax(pi_hat, 1e-10), 1 - 1e-10)
  X2 <- if (valid_p) sum((y - fd$n * pi_c)^2 / (fd$n * pi_c * (1 - pi_c))) else NA_real_
  pgof <- if (df > 0 && is.finite(X2)) stats::pchisq(X2, df, lower.tail = FALSE) else NA_real_
  if (!valid_p) note("Fitted mortality outside 0\u2013100%% at some concentrations: goodness-of-fit statistics are not defined for this model.")
  het <- !is.na(pgof) && pgof < het_sig
  h <- if (het) X2 / df else 1
  crit <- if (het) stats::qt(1 - (1 - conf_level) / 2, df) else stats::qnorm(1 - (1 - conf_level) / 2)
  V <- if (is.null(V0)) NULL else V0 * h
  se <- if (is.null(V)) rep(NA_real_, np) else sqrt(pmax(diag(V), 0))

  out$model <- m; out$coef <- cf; out$pnames <- pnames; out$V <- V; out$crit <- crit
  out$loglik <- ll; out$aic <- -2 * ll + 2 * np; out$bic <- -2 * ll + np * log(k)
  out$pearson <- X2; out$df <- df; out$pearson_p <- pgof; out$het <- het; out$h <- h
  out$deviance <- if (!valid_p) NA_real_ else 2 * sum(ifelse(y > 0, y * log(y / (fd$n * pi_c)), 0) +
                          ifelse(fd$n - y > 0, (fd$n - y) * log((fd$n - y) / (fd$n * (1 - pi_c))), 0))
  if (het) note("Pearson goodness-of-fit p = %.4g < %.2f: heterogeneity factor h = %.4g applied and t(%d) used for confidence limits.",
                pgof, het_sig, h, df)

  # --- Checks that decide the status -----------------------------------------------
  problems <- character()
  if (!is.finite(ll)) problems <- c(problems, "non-finite log-likelihood")
  if (is.null(V0) || any(!is.finite(se))) problems <- c(problems, "parameters not identifiable (covariance matrix unavailable)")
  pr <- stats::predict(m, newdata = data.frame(conc = range(fd$concentration)))
  if (!(pr[2] > pr[1])) problems <- c(problems, "fitted mortality does not increase with concentration")
  if ("c" %in% pnames && (cf[pnames == "c"] < -LIMIT_TOL || cf[pnames == "c"] > 1))
    problems <- c(problems, sprintf("lower limit c = %.3f is outside 0\u20131", cf[pnames == "c"]))
  if ("d" %in% pnames && (cf[pnames == "d"] > 1 + LIMIT_TOL || cf[pnames == "d"] < 0))
    problems <- c(problems, sprintf("upper limit d = %.3f is outside 0\u20131", cf[pnames == "d"]))
  if (identical(prep$correction, "abbott"))
    note("Abbott-corrected proportions were fitted with weights = number exposed; likelihood-based statistics are approximate (same for every model, so they remain comparable).")

  # --- LC estimates (absolute mortality levels) ---------------------------------------
  est <- se_ed <- rep(NA_real_, length(p))
  if (!is.null(V)) {
    ed <- tryCatch(suppressWarnings(drc::ED(m, p / 100, type = "absolute", interval = "none", vcov. = V, display = FALSE)),
                   error = function(e) NULL)
    if (!is.null(ed)) { est <- ed[, 1]; se_ed <- ed[, 2] }
  }
  ok <- is.finite(est) & est > 0
  lower <- ifelse(ok & is.finite(se_ed), est * exp(-crit * se_ed / est), NA_real_)
  upper <- ifelse(ok & is.finite(se_ed), est * exp(crit * se_ed / est), NA_real_)
  rng <- prep$tested_range
  extrap <- ok & (est < rng[1] | est > rng[2])
  status_lc <- ifelse(!ok, "not reachable by this model", ifelse(!is.finite(lower), "confidence limits not estimable",
                ifelse(extrap, "extrapolated", "within tested range")))
  out$lc <- data.frame(model = meta$label, p = p, lc = ifelse(ok, est, NA_real_), lower = lower, upper = upper,
                       se = ifelse(ok, se_ed, NA_real_), extrapolated = extrap, status = status_lc,
                       stringsAsFactors = FALSE)
  i50 <- which(p == 50)
  out$lc50 <- out$lc$lc[i50]; out$lc50_lower <- lower[i50]; out$lc50_upper <- upper[i50]
  if (!is.finite(out$lc50)) problems <- c(problems, "LC50 cannot be estimated (50% mortality is not reached by the fitted curve)")
  else if (!is.finite(se_ed[i50]) || se_ed[i50] / out$lc50 > UNSTABLE_REL_SE)
    problems <- c(problems, if (is.finite(se_ed[i50])) sprintf("LC50 is unstable (its SE is %.0f%% of the estimate)", 100 * se_ed[i50] / out$lc50)
                            else "LC50 standard error cannot be computed")

  # --- Parameter table ------------------------------------------------------------
  stat <- cf / se
  pv <- if (het) 2 * stats::pt(abs(stat), df, lower.tail = FALSE) else 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
  out$params <- data.frame(model = meta$label, parameter = pnames, meaning = unname(PARAM_MEANING[pnames]),
                           estimate = unname(cf), std_error = se, statistic = unname(stat),
                           statistic_type = if (het) "t" else "z", p_value = unname(pv),
                           lower = unname(cf - crit * se), upper = unname(cf + crit * se), stringsAsFactors = FALSE)

  # --- Observed vs predicted --------------------------------------------------------
  out$diag <- data.frame(model = meta$label, concentration = fd$concentration, n = fd$n,
                         observed_dead = y, observed_pct = 100 * fd$p_fit, predicted_pct = 100 * pi_hat,
                         expected_dead = fd$n * pi_hat,
                         pearson_residual = if (valid_p) (y - fd$n * pi_c) / sqrt(fd$n * pi_c * (1 - pi_c)) else NA_real_,
                         stringsAsFactors = FALSE)

  out$problems <- problems
  out$status <- if (length(problems)) "implausible" else if (!is.na(pgof) && pgof < GOF_ALPHA) "poor_fit" else "adequate"
  out$eligible <- out$status %in% c("adequate", "poor_fit")
  for (pb in problems) note("Not eligible: %s.", pb)
  if (out$status == "poor_fit") note("Pearson goodness-of-fit p = %.3g < %.2f: the model does not describe the data well.", pgof, GOF_ALPHA)
  out
}

# Fitted mortality (proportion) on a concentration grid.
drc_curve <- function(fit, conc) as.numeric(stats::predict(fit$model, newdata = data.frame(conc = conc)))

aic_support <- function(d) ifelse(is.na(d), NA_character_,
  ifelse(d <= 2, "Similar support", ifelse(d <= 4, "Limited separation", ifelse(d <= 7, "Weaker support",
  ifelse(d <= 10, "Much weaker support", "Considerably less support")))))

# ---------------------------------------------------------------------------
# Model selection: documented, rule-based, explainable.
#  1. Eligible = converged, plausible, identifiable, usable LC50.
#  2. Best AIC among eligible models.
#  3. Among eligible models with adequate fit and dAIC <= 2, choose the one
#     with the fewest free parameters (ties: lower AIC).
#  4. If none has adequate fit, report the best-AIC model with a warning.
# ---------------------------------------------------------------------------
select_final_model <- function(fits, strategy = "auto") {
  ids <- names(fits)
  elig <- ids[vapply(fits, `[[`, TRUE, "eligible")]
  res <- list(selected = NA_character_, best_aic = NA_character_, best_bic = NA_character_,
              explanation = character(), warnings = character())
  lab <- function(i) fits[[i]]$label
  if (!length(elig)) {
    res$explanation <- "No model could be selected: none of the fitted models produced a plausible, usable LC50 (see the reasons in the comparison table)."
    return(res)
  }
  aic <- vapply(fits[elig], `[[`, 0, "aic"); bic <- vapply(fits[elig], `[[`, 0, "bic")
  best <- elig[which.min(aic)]; res$best_aic <- best; res$best_bic <- elig[which.min(bic)]
  daic <- aic - min(aic)
  adequate <- elig[vapply(fits[elig], function(f) f$status == "adequate", TRUE)]
  cand <- intersect(adequate, elig[daic <= 2])
  if (length(cand)) {
    np <- vapply(fits[cand], `[[`, 0, "npar")
    cand <- cand[np == min(np)]
    sel <- cand[which.min(aic[cand])]
  } else sel <- best
  res$selected <- sel
  fs <- fits[[sel]]; fb <- fits[[best]]
  gof_txt <- function(f) if (is.na(f$pearson_p)) "goodness of fit could not be tested" else sprintf("Pearson goodness-of-fit p = %.3g", f$pearson_p)
  if (strategy == "single") {
    res$explanation <- sprintf("%s was the only model requested.", lab(sel))
  } else if (sel == best) {
    simpler <- elig[vapply(fits[elig], `[[`, 0, "npar") < fs$npar & daic[elig] <= 2]
    res$explanation <- sprintf("%s was selected: it has the lowest AIC (%.2f) among the %d eligible model(s)%s, with %s.",
      lab(sel), fs$aic, length(elig),
      if (length(simpler)) sprintf("; simpler model(s) within 2 AIC units (%s) were not chosen because their fit was not acceptable",
                                   paste(vapply(simpler, lab, ""), collapse = ", ")) else "",
      gof_txt(fs))
  } else {
    res$explanation <- sprintf("%s was selected instead of the best-AIC model %s because their AIC values differ by %.2f units (\u2264 2), while %s estimates %d instead of %d free parameters and shows acceptable fit (%s).",
      lab(sel), lab(best), fs$aic - fb$aic, lab(sel), fs$npar, fb$npar, gof_txt(fs))
  }
  if (fs$status == "poor_fit") res$warnings <- c(res$warnings, sprintf(
    "No eligible model within 2 AIC units of the best shows acceptable fit; %s is reported but its fit is poor (%s).", lab(sel), gof_txt(fs)))
  lower_inelig <- ids[vapply(fits, function(f) !f$eligible && is.finite(f$aic %||% NA) && f$aic < min(aic), TRUE)]
  for (i in lower_inelig) res$warnings <- c(res$warnings, sprintf(
    "%s had a lower AIC (%.2f) than every eligible model but was excluded: %s.", lab(i), fits[[i]]$aic,
    paste(fits[[i]]$problems, collapse = "; ")))
  if (res$best_bic != sel) res$warnings <- c(res$warnings, sprintf(
    "BIC favours %s, while the selected model is %s.", lab(res$best_bic), lab(sel)))
  rng_ok <- is.finite(fs$lc50) && !fs$lc$extrapolated[fs$lc$p == 50]
  res$explanation <- c(res$explanation, if (rng_ok) "The estimated LC50 lies within the tested concentration range."
                       else "The estimated LC50 lies outside the tested concentration range (extrapolation).")
  if (fs$het) res$warnings <- c(res$warnings, sprintf("A heterogeneity factor (h = %.3g) widens the confidence limits of %s.", fs$h, lab(sel)))
  res
}

compare_candidate_models <- function(fits, sel) {
  aic <- vapply(fits, function(f) f$aic %||% NA_real_, 0)
  min_aic <- if (any(vapply(fits, `[[`, TRUE, "eligible"))) min(aic[vapply(fits, `[[`, TRUE, "eligible")]) else NA_real_
  rows <- lapply(fits, function(f) {
    # dAIC only among eligible models (the set the selection compares)
    daic <- if (f$eligible && is.finite(min_aic)) f$aic - min_aic else NA_real_
    sel_status <- if (identical(f$id, sel$selected)) "Selected" else if (f$eligible) "Eligible" else "Not eligible"
    reason <- if (identical(f$id, sel$selected)) "See selection explanation"
              else if (f$eligible) paste(c(if (identical(f$id, sel$best_aic)) "Best AIC" else aic_support(daic),
                                           if (f$status == "poor_fit") "poor fit"), collapse = "; ")
              else paste(if (length(f$problems)) f$problems else f$messages, collapse = "; ")
    data.frame(model = f$label, family = ADV_MODELS$family[ADV_MODELS$id == f$id], parameters = as.integer(f$npar),
               status = ADV_STATUS[[f$status]], loglik = f$loglik %||% NA_real_, aic = f$aic %||% NA_real_,
               delta_aic = daic, bic = f$bic %||% NA_real_,
               pearson_chisq = f$pearson %||% NA_real_, df = f$df %||% NA_real_, gof_p = f$pearson_p %||% NA_real_,
               lc50 = f$lc50 %||% NA_real_, lower = f$lc50_lower %||% NA_real_, upper = f$lc50_upper %||% NA_real_,
               in_range = if (is.null(f$lc)) NA else !f$lc$extrapolated[f$lc$p == 50] & is.finite(f$lc50),
               selection = sel_status, reason = reason, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out[order(match(out$selection, c("Selected", "Eligible", "Not eligible")), out$delta_aic, na.last = TRUE), ]
}

run_advanced_analysis <- function(state, settings = ADV_DEFAULTS) {
  prep <- prepare_fit_data(state, list(exclusions = settings$exclusions))
  ids <- switch(settings$strategy, auto = ADV_MODELS$id, compare = settings$models, single = settings$single)
  ids <- intersect(ADV_MODELS$id, ids)
  if (!length(ids)) stop("Select at least one model.")
  fits <- setNames(lapply(ids, function(i) fit_drc_model(prep, i, settings$conf_level, settings$het_sig)), ids)
  sel <- select_final_model(fits, settings$strategy)
  pf <- prep$fit$p_fit
  if (!any(pf > 0 & pf < 1)) sel$warnings <- c(sel$warnings, if (!is.unsorted(pf[order(prep$fit$concentration)]))
    "Complete separation: every concentration has 0% or 100% mortality with no overlap, so the slope (and any LC confidence limits) cannot be estimated."
    else "No concentration has intermediate mortality; models cannot be estimated reliably.")
  list(prep = prep, fits = fits, selection = sel, comparison = compare_candidate_models(fits, sel),
       settings = settings, time = Sys.time(),
       versions = rbind(analysis_versions(), data.frame(component = "drc", version =
         tryCatch(as.character(utils::packageVersion("drc")), error = function(e) "not installed"))))
}

selected_fit <- function(res) if (is.na(res$selection$selected)) NULL else res$fits[[res$selection$selected]]
