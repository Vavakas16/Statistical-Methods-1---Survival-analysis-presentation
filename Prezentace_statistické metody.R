# Načtení knihovny
library(survival)

# Simulace dat s cenzurováním
set.seed(122)
n <- 25

# Generování proměnných
vek <- sample(30:80, n, replace = TRUE)
pohlavi <- sample(0:1, n, replace = TRUE)
cas <- rexp(n, rate = 0.03 + 0.01 * (vek - 30) + 0.015 * pohlavi)

# 70 % pacientů má událost (status = 1), 30 % je cenzorovaných (status = 0)
status <- sample(c(1, 0), n, replace = TRUE, prob = c(0.7, 0.3))

# Vytvoření datového rámce
data <- data.frame(
  cas = cas,
  status = status,
  vek = vek,
  pohlavi = pohlavi
)

# Kaplan-Meierova křivka podle pohlaví
km_fit <- survfit(Surv(cas, status) ~ pohlavi, data = data)

# Vykreslení přežití podle pohlaví
plot(km_fit,
     col = c("blue", "red"),
     lwd = 2,
     xlab = "Čas (měsíce)",
     ylab = "Pravděpodobnost přežití S(t)",
     main = "Kaplan-Meierova křivka přežití podle pohlaví")
legend("bottomleft", legend = c("Žena", "Muž"), col = c("blue", "red"), lwd = 2)




# Log-rank test mezi pohlavími
logrank_test <- survdiff(Surv(cas, status) ~ pohlavi, data = data)
print(logrank_test)

# Coxův model
cox_fit <- coxph(Surv(cas, status) ~ vek + pohlavi, data = data)

# Výpis výsledků Coxova modelu
summary(cox_fit)