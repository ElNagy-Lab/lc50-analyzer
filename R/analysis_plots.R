# ---------------------------------------------------------------------------
# ggplot2 figures for the standard analysis.
#  * Concentration-response on a probit mortality axis and log10 concentration
#    axis, with LC50 reference lines and values.
#  * Lethal concentrations LC1-LC99 / LC10-LC90.
# ---------------------------------------------------------------------------

MODEL_COLOURS <- c(Probit = "#2166AC", Logit = "#D6604D")
PROBIT_BREAKS <- c(1, 5, 10, 20, 30, 50, 70, 80, 90, 95, 99)
PROBIT_LIMITS <- stats::qnorm(c(0.002, 0.998))   # 0% and 100% points are drawn on these edges

theme_lc50 <- function(base_size = 12) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      axis.text = ggplot2::element_text(colour = "grey15"),
      axis.line = ggplot2::element_line(colour = "grey10", linewidth = 0.5),
      panel.grid.major = ggplot2::element_line(colour = "grey85", linewidth = 0.35, linetype = "dashed"),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.caption = ggplot2::element_text(colour = "grey35", hjust = 0, size = base_size - 3),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(2.2, "lines"),
      plot.margin = ggplot2::margin(8, 14, 8, 8))
}

wrap_caption <- function(x, width = 95) paste(strwrap(x, width), collapse = "\n")

fitted_fits <- function(res) Filter(function(f) !is.null(f$lc) && f$status != "failed", res$fits)

DEFAULT_PLOT_OPTS <- list(points = FALSE, lc_lines = 50)

log_axis_title <- function(unit) sprintf("Log Concentration (log\u2081\u2080 %s)", unit)

plot_dose_response <- function(res, opts = DEFAULT_PLOT_OPTS, base_size = 12) {
  pr <- res$prep; fd <- pr$fit; fits <- fitted_fits(res)
  abbott <- identical(pr$correction, "abbott")
  lx <- log10(range(fd$concentration))
  span <- max(diff(lx), 0.3)
  lo <- lx[1] - 0.12 * span; hi <- lx[2] + 0.12 * span
  # Widen the axis so selected LC lines stay visible (at most 1.5 log units beyond the data)
  sel <- unlist(lapply(fits, function(f) log10(f$lc$lc[f$lc$p %in% (opts$lc_lines %||% numeric())])))
  sel <- sel[is.finite(sel)]
  if (length(sel)) {
    lo <- max(min(lo, min(sel) - 0.08 * span), lx[1] - 1.5)
    hi <- min(max(hi, max(sel) + 0.08 * span), lx[2] + 1.5)
  }

  g <- ggplot2::ggplot()
  if (length(fits)) {
    x <- seq(lo, hi, length.out = 300)
    cd <- do.call(rbind, lapply(fits, function(f) {
      eta <- f$b[1] + f$b[2] * x
      y <- if (f$link == "probit") eta else stats::qnorm(stats::plogis(eta))
      data.frame(model = f$name, x = x, y = y)
    }))
    cd <- cd[cd$y >= PROBIT_LIMITS[1] & cd$y <= PROBIT_LIMITS[2], ]
    cd$model <- factor(cd$model, levels = names(MODEL_COLOURS))
    levels_p <- sort(intersect(opts$lc_lines %||% integer(), c(20, 50, 80)))
    if (length(levels_p)) {
      ref <- do.call(rbind, lapply(fits, function(f) f$lc[f$lc$p %in% levels_p, c("model", "p", "lc")]))
      ref <- ref[is.finite(ref$lc), ]
      ref$model <- factor(ref$model, levels = names(MODEL_COLOURS))
      ref <- ref[order(ref$p, ref$model), ]
      ref$x <- log10(ref$lc)
      ref <- ref[ref$x >= lo & ref$x <= hi, ]                          # beyond 1.5 log units: not drawn
      ref$label <- sprintf("LC%d (%s) = %s %s", ref$p, ref$model, formatC(ref$lc, digits = 4, format = "fg"), pr$unit)
      if (length(levels_p) == 1) {
        # One level: label next to its line (side with more room)
        k <- seq_len(nrow(ref))
        ref$ly <- stats::qnorm(ref$p / 100) - c(0.28, 0.62)[k]
        right <- ref$x > (lo + hi) / 2
        ref$lx <- ifelse(right, ref$x - 0.015 * (hi - lo), ref$x + 0.015 * (hi - lo))
        ref$hj <- ifelse(right, 1, 0)
      } else {
        # Several levels: a stacked list in the empty upper-left corner
        ref <- ref[order(-ref$p, ref$model), ]
        ref$ly <- PROBIT_LIMITS[2] - 0.12 - 0.33 * (seq_len(nrow(ref)) - 1)
        ref$lx <- lo + 0.02 * (hi - lo)
        ref$hj <- 0
      }
      g <- g + ggplot2::geom_hline(yintercept = stats::qnorm(levels_p / 100), colour = "grey20",
                                   linewidth = 0.5, linetype = "dashed") +
        ggplot2::geom_vline(data = ref, ggplot2::aes(xintercept = x, colour = model), linewidth = 0.6,
                            linetype = "dashed", show.legend = FALSE) +
        ggplot2::geom_label(data = ref, ggplot2::aes(x = lx, y = ly, label = label, colour = model, hjust = hj),
                            fontface = "bold", size = base_size / 3.3, show.legend = FALSE,
                            fill = scales::alpha("white", 0.85), label.size = 0,
                            label.padding = ggplot2::unit(0.15, "lines"))
    }
    g <- g + ggplot2::geom_line(data = cd, ggplot2::aes(x, y, colour = model), linewidth = 1.1)
  }
  if (isTRUE(opts$points %||% TRUE)) {
    # Observed points on the probit scale; 0% and 100% sit on the axis edges.
    obs <- data.frame(x = log10(fd$concentration),
                      y = pmin(pmax(stats::qnorm(fd$p_fit), PROBIT_LIMITS[1]), PROBIT_LIMITS[2]),
                      what = "Observed")
    g <- g + ggplot2::geom_point(data = obs, ggplot2::aes(x, y, shape = what), size = 3.2,
                                 colour = "#2E3A46", fill = "#2E3A46") +
      ggplot2::scale_shape_manual(values = c(Observed = 21))
  }
  g + ggplot2::scale_colour_manual(values = MODEL_COLOURS, drop = TRUE) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 7), labels = scales::label_number(accuracy = NULL, drop0trailing = TRUE),
                                limits = c(lo, hi), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = stats::qnorm(PROBIT_BREAKS / 100), labels = paste0(PROBIT_BREAKS, "%"),
                                limits = PROBIT_LIMITS, expand = ggplot2::expansion(mult = 0.02)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = log_axis_title(pr$unit),
                  y = if (abbott) "Probit (Corrected mortality %)" else "Probit (Mortality %)") +
    theme_lc50(base_size)
}

plot_lc_curve <- function(res, focus = FALSE, base_size = 12) {
  fits <- fitted_fits(res)
  d <- do.call(rbind, lapply(fits, `[[`, "lc"))
  d <- d[is.finite(d$lc), ]
  if (focus) d <- d[d$p %in% FOCUS_P, ]
  d$model <- factor(d$model, levels = names(MODEL_COLOURS))
  rng <- res$prep$tested_range
  d$lc <- log10(d$lc); d$lower <- log10(d$lower); d$upper <- log10(d$upper)
  g <- ggplot2::ggplot(d, ggplot2::aes(lc, p, colour = model)) +
    ggplot2::annotate("rect", xmin = log10(rng[1]), xmax = log10(rng[2]), ymin = -Inf, ymax = Inf, fill = "grey96")
  if (focus) {
    d$y <- d$p + ifelse(d$model == "Probit", 1.2, -1.2) * (length(unique(d$model)) > 1)
    g <- g + ggplot2::geom_errorbarh(data = d, ggplot2::aes(y = y, xmin = lower, xmax = upper), height = 1.6,
                                     linewidth = 0.6, na.rm = TRUE) +
      ggplot2::geom_point(data = d, ggplot2::aes(y = y), size = 2.2)
  } else {
    g <- g + ggplot2::geom_path(ggplot2::aes(x = lower), linetype = "dashed", linewidth = 0.4, na.rm = TRUE) +
      ggplot2::geom_path(ggplot2::aes(x = upper), linetype = "dashed", linewidth = 0.4, na.rm = TRUE) +
      ggplot2::geom_path(linewidth = 0.9)
  }
  g + ggplot2::scale_colour_manual(values = MODEL_COLOURS) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 7)) +
    ggplot2::scale_y_continuous(breaks = if (focus) FOCUS_P else c(1, seq(10, 90, 10), 99)) +
    ggplot2::labs(x = log_axis_title(res$prep$unit), y = "Lethal percentage p (LCp)",
                  caption = wrap_caption(sprintf("Solid: estimate; %s: %g%% %s limits. Shaded: tested concentration range.",
                    if (focus) "bars" else "dashed", 100 * res$settings$conf_level,
                    if (res$settings$conf_type == "fl") "fiducial" else "delta-method"))) +
    theme_lc50(base_size)
}

# Figures included in downloads: name -> list(plot, width, height) in inches.
analysis_figures <- function(res, opts = DEFAULT_PLOT_OPTS) {
  if (!length(fitted_fits(res))) return(list())
  list(concentration_response = list(plot_dose_response(res, opts), 7.5, 5.2),
       lc1_lc99 = list(plot_lc_curve(res), 7, 5),
       lc10_lc90 = list(plot_lc_curve(res, focus = TRUE), 7, 5))
}

save_plot_file <- function(plot, file, type = c("png", "tiff"), width = 7, height = 5, dpi = 300) {
  type <- match.arg(type)
  if (type == "png") ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi, device = "png", bg = "white")
  else ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi, device = "tiff", compression = "lzw", bg = "white")
  invisible(file)
}

# All figures as PNG + TIFF (300 dpi) in one zip.
write_figures_zip <- function(res, zipfile, opts = DEFAULT_PLOT_OPTS) {
  dir <- file.path(tempfile("fig_"), "figures"); dir.create(dir, recursive = TRUE)
  figs <- analysis_figures(res, opts)
  for (nm in names(figs)) {
    save_plot_file(figs[[nm]][[1]], file.path(dir, paste0(nm, ".png")), "png", figs[[nm]][[2]], figs[[nm]][[3]], 300)
    save_plot_file(figs[[nm]][[1]], file.path(dir, paste0(nm, ".tiff")), "tiff", figs[[nm]][[2]], figs[[nm]][[3]], 300)
  }
  zip::zip(zipfile, files = list.files(dirname(dir), recursive = TRUE), root = dirname(dir))
  invisible(zipfile)
}
