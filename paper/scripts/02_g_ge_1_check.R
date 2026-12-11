# What happens when g >= 1 (fiducial limits do not exist): app vs ecotox 1.4.4
R <- readRDS("paper/results/paper_results.rds")
out <- do.call(rbind, lapply(c("Selenium_type2", "Selenium_type4"), function(k) {
  r <- R$STD[[k]]; fd <- r$prep$fit
  do.call(rbind, lapply(c("probit", "logit"), function(l) {
    f <- r$fits[[l]]; x <- f$lc[f$lc$p == 50, ]
    e <- suppressWarnings(if (l == "logit")
      ecotox::LC_logit(cbind(dead, alive) ~ log10(concentration), p = 50, data = fd, het_sig = 0.15, conf_level = 0.95)
      else ecotox::LC_probit((dead / n) ~ log10(concentration), p = 50, weights = n, data = fd, het_sig = 0.15, conf_level = 0.95))
    data.frame(dataset = k, model = f$name, g = f$summary$g, lc50 = x$lc,
               app_lower = x$lower, app_upper = x$upper, app_status = x$status,
               ecotox_lc50 = e$dose, ecotox_LCL = e$LCL, ecotox_UCL = e$UCL,
               ecotox_interval_contains_estimate = e$LCL <= e$dose & e$dose <= e$UCL)
  }))
}))
print(out); write.csv(out, "paper/results/T3d_g_ge_1_behaviour.csv", row.names = FALSE)
