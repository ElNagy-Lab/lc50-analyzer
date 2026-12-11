# ---------------------------------------------------------------------------
# Advanced-mode figures. Same style as Standard mode: probit mortality axis,
# Log Concentration axis, solid fitted lines, optional points and LC lines.
# ---------------------------------------------------------------------------

SELECTED_COLOUR <- "#2166AC"
OTHER_PALETTE <- c("#D6604D", "#4D9221", "#8073AC", "#E08214", "#35978F", "#C51B7D",
                   "#7F6000", "#5E3C99", "#B2182B", "#01665E", "#878787")

ADV_PLOT_DEFAULTS <- list(points = FALSE, lc_lines = 50, overlay = FALSE)

plot_adv_response <- function(res, opts = ADV_PLOT_DEFAULTS, base_size = 12) {
  pr <- res$prep; fd <- pr$fit; sel <- selected_fit(res)
  abbott <- identical(pr$correction, "abbott")
  lx <- log10(range(fd$concentration)); span <- max(diff(lx), 0.3)
  lo <- lx[1] - 0.12 * span; hi <- lx[2] + 0.12 * span
  levels_p <- sort(intersect(opts$lc_lines %||% numeric(), c(20, 50, 80)))
  if (!is.null(sel)) {
    s <- log10(sel$lc$lc[sel$lc$p %in% levels_p]); s <- s[is.finite(s)]
    if (length(s)) { lo <- max(min(lo, min(s) - 0.08 * span), lx[1] - 1.5); hi <- min(max(hi, max(s) + 0.08 * span), lx[2] + 1.5) }
  }
  x <- seq(lo, hi, length.out = 300)
  show <- if (is.null(sel)) list() else list(sel)
  if (isTRUE(opts$overlay)) show <- c(show, Filter(function(f) f$eligible && !identical(f$id, sel$id), res$fits))
  g <- ggplot2::ggplot()
  if (length(show)) {
    cd <- do.call(rbind, lapply(show, function(f) {
      pp <- pmin(pmax(drc_curve(f, 10^x), 1e-12), 1 - 1e-12)
      data.frame(model = f$label, x = x, y = stats::qnorm(pp))
    }))
    cd <- cd[cd$y >= PROBIT_LIMITS[1] & cd$y <= PROBIT_LIMITS[2], ]
    labs <- vapply(show, `[[`, "", "label")
    cols <- setNames(c(SELECTED_COLOUR, OTHER_PALETTE)[seq_along(labs)], labs)
    widths <- setNames(c(1.3, rep(0.7, length(labs) - 1)), labs)
    cd$model <- factor(cd$model, levels = labs)
    if (length(levels_p) && !is.null(sel)) {
      ref <- sel$lc[sel$lc$p %in% levels_p & is.finite(sel$lc$lc), c("p", "lc")]
      ref$x <- log10(ref$lc)
      ref <- ref[ref$x >= lo & ref$x <= hi, ]
      ref$label <- sprintf("LC%d (%s) = %s %s", ref$p, sub(" \\((.*)\\)$", " \\1", sel$label), formatC(ref$lc, digits = 4, format = "fg"), pr$unit)
      if (nrow(ref) == 1) {
        right <- ref$x > (lo + hi) / 2
        ref$ly <- stats::qnorm(ref$p / 100) - 0.28
        ref$lx <- ifelse(right, ref$x - 0.015 * (hi - lo), ref$x + 0.015 * (hi - lo)); ref$hj <- ifelse(right, 1, 0)
      } else {
        ref <- ref[order(-ref$p), ]
        ref$ly <- PROBIT_LIMITS[2] - 0.12 - 0.33 * (seq_len(nrow(ref)) - 1); ref$lx <- lo + 0.02 * (hi - lo); ref$hj <- 0
      }
      if (nrow(ref)) g <- g +
        ggplot2::geom_hline(yintercept = stats::qnorm(ref$p / 100), colour = "grey20", linewidth = 0.5, linetype = "dashed") +
        ggplot2::geom_vline(xintercept = ref$x, colour = SELECTED_COLOUR, linewidth = 0.6, linetype = "dashed") +
        ggplot2::geom_label(data = ref, ggplot2::aes(x = lx, y = ly, label = label, hjust = hj), colour = SELECTED_COLOUR,
                            fontface = "bold", size = base_size / 3.3, fill = scales::alpha("white", 0.85),
                            label.size = 0, label.padding = ggplot2::unit(0.15, "lines"))
    }
    g <- g + ggplot2::geom_line(data = cd, ggplot2::aes(x, y, colour = model, linewidth = model)) +
      ggplot2::scale_colour_manual(values = cols) + ggplot2::scale_linewidth_manual(values = widths)
  }
  if (isTRUE(opts$points %||% TRUE)) {
    obs <- data.frame(x = log10(fd$concentration), what = "Observed",
                      y = pmin(pmax(stats::qnorm(fd$p_fit), PROBIT_LIMITS[1]), PROBIT_LIMITS[2]))
    g <- g + ggplot2::geom_point(data = obs, ggplot2::aes(x, y, shape = what), size = 3.2, colour = "#2E3A46", fill = "#2E3A46") +
      ggplot2::scale_shape_manual(values = c(Observed = 21))
  }
  g + ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 7), limits = c(lo, hi), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = stats::qnorm(PROBIT_BREAKS / 100), labels = paste0(PROBIT_BREAKS, "%"),
                                limits = PROBIT_LIMITS, expand = ggplot2::expansion(mult = 0.02)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = log_axis_title(pr$unit), y = if (abbott) "Probit (Corrected mortality %)" else "Probit (Mortality %)",
                  colour = NULL, linewidth = NULL, shape = NULL) +
    theme_lc50(base_size)
}

# AIC comparison: bars for models with a valid AIC, coloured by selection
# status; models without an AIC are listed, never given a fabricated value.
plot_adv_aic <- function(res, base_size = 12) {
  cmp <- res$comparison
  aic_all <- vapply(res$fits, function(f) f$aic %||% NA_real_, 0)
  best <- min(aic_all[vapply(res$fits, `[[`, TRUE, "eligible")], na.rm = TRUE)
  d <- data.frame(model = vapply(res$fits, `[[`, "", "label"), aic = aic_all,
                  sel = cmp$selection[match(vapply(res$fits, `[[`, "", "label"), cmp$model)], stringsAsFactors = FALSE)
  d$delta <- d$aic - best
  has <- is.finite(d$delta)
  d$model <- factor(d$model, levels = rev(d$model[order(!has, d$delta)]))
  d$label <- ifelse(has, sprintf("%.2f", d$delta), "no AIC (not fitted / failed)")
  d$label[d$sel %in% "Selected"] <- paste(d$label[d$sel %in% "Selected"], "\u2190 selected")
  ggplot2::ggplot(d, ggplot2::aes(y = model)) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = 2, ymin = -Inf, ymax = Inf, fill = "#D3EFD9", alpha = 0.6) +
    ggplot2::geom_col(data = d[has, ], ggplot2::aes(x = pmax(delta, 0), fill = sel), width = 0.65) +
    ggplot2::geom_text(ggplot2::aes(x = ifelse(has, pmax(delta, 0), 0), label = label), hjust = -0.1, size = base_size / 3.6, colour = "grey25") +
    ggplot2::geom_vline(xintercept = 2, linetype = "dashed", colour = "grey40") +
    ggplot2::scale_fill_manual(values = c(Selected = SELECTED_COLOUR, Eligible = "#9ECAE1", `Not eligible` = "grey75"),
                               breaks = c("Selected", "Eligible", "Not eligible"), name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.25))) +
    ggplot2::labs(x = "\u0394AIC relative to the best eligible model", y = NULL,
                  caption = wrap_caption("Green zone: \u0394AIC \u2264 2. Grey bars: models excluded from selection (negative values shown as 0).", 80)) +
    theme_lc50(base_size) + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# Forest plot of LC50 and confidence limits across eligible models.
plot_adv_forest <- function(res, base_size = 12) {
  el <- Filter(function(f) f$eligible, res$fits)
  if (!length(el)) return(NULL)
  d <- data.frame(model = vapply(el, `[[`, "", "label"), lc = vapply(el, `[[`, 0, "lc50"),
                  lower = vapply(el, `[[`, 0, "lc50_lower"), upper = vapply(el, `[[`, 0, "lc50_upper"),
                  extrap = vapply(el, function(f) f$lc$extrapolated[f$lc$p == 50], TRUE), stringsAsFactors = FALSE)
  d$sel <- ifelse(d$model == selected_fit(res)$label, "Selected", "Eligible")
  d$model <- factor(d$model, levels = rev(d$model[order(d$sel != "Selected", d$lc)]))
  rng <- log10(res$prep$tested_range)
  ggplot2::ggplot(d, ggplot2::aes(y = model, x = log10(lc), colour = sel)) +
    ggplot2::annotate("rect", xmin = rng[1], xmax = rng[2], ymin = -Inf, ymax = Inf, fill = "grey96") +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = log10(lower), xmax = log10(upper)), height = 0.25, linewidth = 0.7, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(shape = ifelse(extrap, "Extrapolated", "Within tested range")), size = 3) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%s (%s\u2013%s)", fmt_num(lc), fmt_num(lower), fmt_num(upper))),
                       vjust = -1.1, size = base_size / 3.8, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(Selected = SELECTED_COLOUR, Eligible = "grey35"), name = NULL) +
    ggplot2::scale_shape_manual(values = c(`Within tested range` = 16, Extrapolated = 1), name = NULL) +
    ggplot2::labs(x = sprintf("LC50, %s (%g%% CI)", log_axis_title(res$prep$unit), 100 * res$settings$conf_level), y = NULL,
                  caption = "Shaded: tested concentration range.") +
    theme_lc50(base_size) + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# LC1-LC99 profile of the selected model (same design as Standard mode).
plot_adv_lc <- function(res, focus = FALSE, base_size = 12, which = NULL) {
  sel <- if (is.null(which)) selected_fit(res) else res$fits[[which]]
  if (is.null(sel) || is.null(sel$lc)) return(NULL)
  d <- sel$lc[is.finite(sel$lc$lc), ]
  if (focus) d <- d[d$p %in% FOCUS_P, ]
  d$lc <- log10(d$lc); d$lower <- log10(d$lower); d$upper <- log10(d$upper)
  rng <- log10(res$prep$tested_range)
  g <- ggplot2::ggplot(d, ggplot2::aes(lc, p)) +
    ggplot2::annotate("rect", xmin = rng[1], xmax = rng[2], ymin = -Inf, ymax = Inf, fill = "grey96")
  g <- if (focus) g + ggplot2::geom_errorbarh(ggplot2::aes(xmin = lower, xmax = upper), height = 1.6, colour = SELECTED_COLOUR, na.rm = TRUE) +
      ggplot2::geom_point(size = 2.2, colour = SELECTED_COLOUR)
    else g + ggplot2::geom_path(ggplot2::aes(x = lower), linetype = "dashed", linewidth = 0.4, colour = SELECTED_COLOUR, na.rm = TRUE) +
      ggplot2::geom_path(ggplot2::aes(x = upper), linetype = "dashed", linewidth = 0.4, colour = SELECTED_COLOUR, na.rm = TRUE) +
      ggplot2::geom_path(linewidth = 0.9, colour = SELECTED_COLOUR)
  g + ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 7)) +
    ggplot2::scale_y_continuous(breaks = if (focus) FOCUS_P else c(1, seq(10, 90, 10), 99)) +
    ggplot2::labs(x = log_axis_title(res$prep$unit), y = "Lethal percentage p (LCp)",
                  caption = wrap_caption(sprintf("%s. Solid: estimate; %s: %g%% delta-method limits (log scale). Shaded: tested range.",
                                                 sel$label, if (focus) "bars" else "dashed", 100 * res$settings$conf_level))) +
    theme_lc50(base_size)
}

adv_figures <- function(res, opts = ADV_PLOT_DEFAULTS) {
  out <- list(concentration_response = list(plot_adv_response(res, opts), 7.5, 5.2),
              model_comparison_aic = list(plot_adv_aic(res), 7, 5))
  f <- plot_adv_forest(res); if (!is.null(f)) out$lc50_forest <- list(f, 7.5, 5)
  if (!is.null(selected_fit(res))) {
    out$lc1_lc99 <- list(plot_adv_lc(res), 7, 5)
    out$lc10_lc90 <- list(plot_adv_lc(res, focus = TRUE), 7, 5)
  }
  out
}
