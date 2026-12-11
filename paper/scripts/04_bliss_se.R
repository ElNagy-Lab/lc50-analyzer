# Extend the Bliss benchmark with published standard errors (Dobson & Barnett 2018, Table 7.4)
# and show that drc W2.2 = complementary log-log on log10 dose (same LC50 and deviance).
R <- readRDS("paper/results/paper_results.rds"); ds <- R$DATASETS$Bliss_beetles
d <- data.frame(x = log10(ds$conc), y = ds$dead, n = ds$n)
fit <- function(l) glm(cbind(y, n - y) ~ x, binomial(l), data = d)
se <- function(m) sqrt(diag(vcov(m)))   # unscaled ML standard errors, as in the textbook
mL <- fit("logit"); mP <- fit("probit"); mC <- fit("cloglog")
tab <- data.frame(
  model = rep(c("Logistic", "Probit", "Complementary log-log"), each = 3),
  quantity = rep(c("b1 (s.e.)", "b2 (s.e.)", "Deviance"), 3),
  published = c("-60.72 (5.18)", "34.27 (2.91)", "11.23", "-34.94 (2.64)", "19.73 (1.48)", "10.12",
                "-39.57 (3.23)", "22.04 (1.79)", "3.45"),
  app_or_R = c(sprintf("%.2f (%.2f)", coef(mL), se(mL)), sprintf("%.2f", R$STD$Bliss_beetles$fits$logit$summary$deviance),
               sprintf("%.2f (%.2f)", coef(mP), se(mP)), sprintf("%.2f", R$STD$Bliss_beetles$fits$probit$summary$deviance),
               sprintf("%.2f (%.2f)", coef(mC), se(mC)), sprintf("%.2f", R$ADV$Bliss_beetles$fits$W2.2$deviance)),
  computed_by = c(rep("glm (coefficients = app Standard mode)", 2), "app Standard mode",
                  rep("glm (coefficients = app Standard mode)", 2), "app Standard mode",
                  rep("glm cloglog (reference)", 2), "app Advanced mode, drc W2.2"))
tab$agrees <- gsub(" ", "", tab$published) == gsub(" ", "", tab$app_or_R)
lc50_cll <- 10^((log(log(2)) - coef(mC)[1]) / coef(mC)[2])
cat("App logit coef = glm:", isTRUE(all.equal(unname(R$STD$Bliss_beetles$fits$logit$b), unname(coef(mL)), tolerance = 1e-6)), "\n")
cat("LC50 cloglog glm:", lc50_cll, " app W2.2:", R$ADV$Bliss_beetles$fits$W2.2$lc50, "\n")
print(tab); write.csv(tab, "paper/results/T4_bliss_benchmark.csv", row.names = FALSE)
