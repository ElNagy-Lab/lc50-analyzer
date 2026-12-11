# Publication figures from the app's own plotting functions + two summary figures.
# Run from the app root after 01_paper_results.R:  Rscript paper/scripts/03_figures.R
suppressMessages({ library(ggplot2); library(drc); library(patchwork) })
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE)))
  if (!grepl("^R/(mod_|grid_widget|ui_)", f)) source(f)
dir.create("paper/figures", showWarnings = FALSE, recursive = TRUE)
FIG <- normalizePath(file.path("paper", "figures"))
RES <- readRDS(file.path("paper", "results", "paper_results.rds"))
VAL <- readRDS("examples/synthetic/validation_results.rds")

save_fig <- function(p, name, w, h) {
  ggsave(file.path(FIG, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(FIG, paste0(name, ".tiff")), p, width = w, height = h, dpi = 600, bg = "white",
         device = "tiff", compression = "lzw")
  ggsave(file.path(FIG, paste0(name, ".pdf")), p, width = w, height = h, bg = "white", device = cairo_pdf)
}
tag_theme <- theme(plot.tag = element_text(face = "bold", size = 14))

# Fig 3. Bliss beetle data: Standard Probit/Logit (A) and Advanced selected model (B)
b_std <- plot_dose_response(RES$STD$Bliss_beetles, list(points = TRUE, lc_lines = 50))
b_adv <- plot_adv_response(RES$ADV$Bliss_beetles, list(points = TRUE, lc_lines = 50, overlay = FALSE))
save_fig((b_std + labs(title = NULL, subtitle = NULL, caption = NULL) | b_adv + labs(title = NULL, subtitle = NULL, caption = NULL)) +
           plot_annotation(tag_levels = "A") & tag_theme, "Fig3_Bliss_standard_vs_advanced", 13, 5.2)

# Fig 4. Deguelin: Advanced model comparison (A: delta AIC, B: LC50 forest plot)
d_aic <- plot_adv_aic(RES$ADV$Deguelin_aphids); d_for <- plot_adv_forest(RES$ADV$Deguelin_aphids)
save_fig((d_aic + labs(title = NULL, subtitle = NULL, caption = NULL) | d_for + labs(title = NULL, subtitle = NULL, caption = NULL)) +
           plot_annotation(tag_levels = "A") & tag_theme, "Fig4_Deguelin_model_selection", 13, 5.2)

# Fig 5. Real-data LC50 with 95% limits: Standard Probit vs Advanced selected model
rows <- list()
for (k in names(RES$STD)) {
  if (!grepl("^(Lamprey|Selenium)", k)) next
  f <- RES$STD[[k]]$fits$probit; x <- f$lc[f$lc$p == 50, ]
  a <- RES$ADV[[k]]; s <- a$fits[[a$selection$selected]]
  study <- if (grepl("^Lamprey", k)) "TFM – larval sea lamprey (mg/L)" else "Selenium forms (µg/L)"
  lab <- sub("^Lamprey_", "", sub("^Selenium_type", "Form ", k))
  rows[[length(rows) + 1]] <- data.frame(study = study, group = lab, method = "Standard: Probit (fiducial)",
                                         lc50 = x$lc, lower = x$lower, upper = x$upper)
  rows[[length(rows) + 1]] <- data.frame(study = study, group = lab,
                                         method = "Advanced: selected model (delta, log scale)",
                                         lc50 = s$lc50, lower = s$lc50_lower, upper = s$lc50_upper,
                                         sel = a$selection$selected)
}
fd <- do.call(rbind, lapply(rows, function(r) { if (is.null(r$sel)) r$sel <- NA; r }))
fd$group <- factor(fd$group, levels = rev(c("May", "June", "August", "September", paste("Form", 1:4))))
fd$ci_missing <- is.na(fd$lower)
fd$method <- factor(fd$method, levels = names(cols <- c("Standard: Probit (fiducial)" = "#2166AC", "Advanced: selected model (delta, log scale)" = "#D6604D")))
fd$label <- ifelse(is.na(fd$sel), ifelse(fd$ci_missing, "limits undefined (g ≥ 1)", ""), sub(" \\(.*", "", fd$sel))
cols <- c("Standard: Probit (fiducial)" = "#2166AC", "Advanced: selected model (delta, log scale)" = "#D6604D")
p5 <- ggplot(fd, aes(lc50, group, colour = method, shape = method)) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.25, linewidth = 0.6,
                 position = position_dodge(width = 0.6), na.rm = TRUE) +
  geom_point(size = 2.8, position = position_dodge(width = 0.6)) +
  geom_text(aes(label = label), size = 3, colour = "grey25", hjust = -0.15, vjust = -0.6,
            position = position_dodge(width = 0.6), show.legend = FALSE) +
  scale_x_log10(breaks = scales::breaks_log(n = 7), labels = scales::label_number(drop0trailing = TRUE)) + scale_colour_manual(values = cols, name = NULL) +
  scale_shape_manual(values = c(17, 16), name = NULL) +
  facet_wrap(~study, scales = "free", ncol = 2) +
  labs(x = "LC50 with 95% confidence limits (log scale)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0), axis.line.x = element_line(colour = "grey40"))
save_fig(p5, "Fig5_real_data_LC50_forest", 12, 5)

# Fig 6. Synthetic model recovery: delta AIC of every candidate on each ADV dataset
hm <- do.call(rbind, lapply(grep("^ADV_", names(VAL$results), value = TRUE), function(k) {
  v <- VAL$results[[k]]; r <- v$res; fits <- r$fits
  aic <- vapply(fits, function(f) if (isTRUE(f$eligible)) f$aic else NA_real_, 0)
  data.frame(dataset = sprintf("%s (%s)", k, v$intended), model = names(fits),
             delta = aic - min(aic, na.rm = TRUE), eligible = !is.na(aic),
             selected = names(fits) == v$selected, intended = names(fits) == v$intended)
}))
hm$dataset <- factor(hm$dataset, levels = rev(unique(hm$dataset)))
hm$model <- factor(hm$model, levels = ADV_MODELS$id)
hm$fillv <- pmin(hm$delta, 20)
hm$txt <- ifelse(!hm$eligible, "–", ifelse(hm$delta < 10, sprintf("%.1f", hm$delta), ">10"))
p6 <- ggplot(hm, aes(model, dataset)) +
  geom_tile(aes(fill = fillv), colour = "white", linewidth = 0.8) +
  geom_tile(data = hm[hm$selected, ], fill = NA, colour = "#111111", linewidth = 1.1) +
  geom_text(aes(label = txt, colour = !is.na(fillv) & fillv > 10), size = 2.9, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "grey10", `TRUE` = "white")) +
  scale_fill_gradient(low = "#DEEBF7", high = "#08306B", na.value = "grey88",
                      name = "ΔAIC (capped at 20)", limits = c(0, 20)) +
  labs(x = "Candidate model", y = "Synthetic dataset (generating model)",
       caption = "Black outline = model selected by the app; grey with dash = not eligible (failed, implausible or unstable).") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right", plot.caption = element_text(hjust = 0, colour = "grey30"))
save_fig(p6, "Fig6_synthetic_model_recovery", 10.5, 6.5)

# Supplementary: Standard synthetic examples (Probit- and Logit-generated)
s1 <- plot_dose_response(VAL$results$STD_01$res, list(points = TRUE, lc_lines = 50))
s2 <- plot_dose_response(VAL$results$STD_02$res, list(points = TRUE, lc_lines = 50))
save_fig((s1 + labs(title = NULL, caption = NULL) | s2 + labs(title = NULL, caption = NULL)) +
           plot_annotation(tag_levels = "A") & tag_theme, "FigS1_synthetic_standard", 13, 5.2)
cat("figures written to", FIG, "\n")
