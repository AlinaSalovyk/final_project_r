# ==============================================================================
# Фінальний дослідницький проєкт з аналізу даних у R
# Тема: Фізико-хімічні детермінанти якості вина (Реплікація Cortez et al., 2009)
# Автор: Садовик Аліна (група АтаВДвR-11)
# ==============================================================================

cat(">>> Крок 1. Завантаження та об'єднання даних...\n")

base_dir <- if (dir.exists("data/raw")) "." else "final_project_r"
p <- function(...) file.path(base_dir, ...)

red_raw <- read.csv(p("data/raw/winequality-red.csv"), sep = ";", stringsAsFactors = FALSE)
white_raw <- read.csv(p("data/raw/winequality-white.csv"), sep = ";", stringsAsFactors = FALSE)

red_raw$wine_type <- "red"
red_raw$is_red <- 1

white_raw$wine_type <- "white"
white_raw$is_red <- 0

wine_all <- rbind(red_raw, white_raw)
# Уніфікація назв колонок (заміна крапок на підкреслення)
colnames(wine_all) <- gsub("\\.", "_", colnames(wine_all))

cat(sprintf("Завантажено: Червоне = %d рядків, Біле = %d рядків. Разом = %d рядків, %d колонок.\n",
            nrow(red_raw), nrow(white_raw), nrow(wine_all), ncol(wine_all)))

# Збереження об'єднаного датасету
write.csv(wine_all, p("data/processed/wine_clean.csv"), row.names = FALSE)
cat("Збережено data/processed/wine_clean.csv\n")

# ==============================================================================
# Крок 2. Описова статистика (Таблиця 1)
# ==============================================================================
cat(">>> Крок 2. Розрахунок описової статистики...\n")

num_cols <- c("fixed_acidity", "volatile_acidity", "citric_acid", "residual_sugar",
              "chlorides", "free_sulfur_dioxide", "total_sulfur_dioxide", "density",
              "pH", "sulphates", "alcohol", "quality")

calc_stats <- function(df, group_name) {
  res <- do.call(rbind, lapply(num_cols, function(col) {
    vals <- df[[col]]
    data.frame(
      Group = group_name,
      Feature = col,
      Mean = round(mean(vals, na.rm = TRUE), 3),
      SD = round(sd(vals, na.rm = TRUE), 3),
      Median = round(median(vals, na.rm = TRUE), 3),
      IQR = round(IQR(vals, na.rm = TRUE), 3),
      Min = round(min(vals, na.rm = TRUE), 3),
      Max = round(max(vals, na.rm = TRUE), 3),
      stringsAsFactors = FALSE
    )
  }))
  return(res)
}

table1_all <- rbind(
  calc_stats(wine_all, "Full Sample (N=6497)"),
  calc_stats(wine_all[wine_all$wine_type == "red", ], "Red Wine (N=1599)"),
  calc_stats(wine_all[wine_all$wine_type == "white", ], "White Wine (N=4898)")
)

write.csv(table1_all, p("outputs/tables/table01_descriptive_stats.csv"), row.names = FALSE)
cat("Збережено outputs/tables/table01_descriptive_stats.csv\n")

# ==============================================================================
# Крок 3. Генерація графіків EDA
# ==============================================================================
cat(">>> Крок 3. Створення графіків EDA (300 DPI)...\n")

# Графік 1: Розподіл цільової змінної quality (червоне vs біле)
png(p("outputs/figures/fig01_quality_distribution.png"), width = 2400, height = 1600, res = 300)
par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 2), family = "sans")

# Червоне вино
counts_red <- table(factor(wine_all$quality[wine_all$wine_type == "red"], levels = 3:9))
bp_red <- barplot(counts_red, col = "#8B1E3F", border = "white",
                  main = "Червоне вино (Red Vinho Verde)", xlab = "Оцінка якості (Quality Score 0-10)",
                  ylab = "Кількість зразків (Частота)", ylim = c(0, max(counts_red) * 1.15))
grid(nx = NA, ny = NULL, col = "gray90", lty = 1)
barplot(counts_red, col = "#8B1E3F", border = "white", add = TRUE)
text(bp_red, counts_red, labels = counts_red, pos = 3, cex = 0.8, col = "#4A0E17", font = 2)

# Біле вино
counts_white <- table(factor(wine_all$quality[wine_all$wine_type == "white"], levels = 3:9))
bp_white <- barplot(counts_white, col = "#E9C46A", border = "white",
                    main = "Біле вино (White Vinho Verde)", xlab = "Оцінка якості (Quality Score 0-10)",
                    ylab = "Кількість зразків (Частота)", ylim = c(0, max(counts_white) * 1.15))
grid(nx = NA, ny = NULL, col = "gray90", lty = 1)
barplot(counts_white, col = "#E9C46A", border = "white", add = TRUE)
text(bp_white, counts_white, labels = counts_white, pos = 3, cex = 0.8, col = "#7A5C00", font = 2)

dev.off()
cat("Збережено fig01_quality_distribution.png\n")

# Графік 2: Матриця кореляцій з якістю
png(p("outputs/figures/fig02_correlation_matrix.png"), width = 2400, height = 1800, res = 300)
par(mar = c(5, 11, 4, 3), family = "sans")

cor_vals <- sapply(num_cols[num_cols != "quality"], function(col) {
  cor(wine_all[[col]], wine_all$quality, use = "complete.obs")
})
cor_sorted <- sort(cor_vals)

bar_cols <- ifelse(cor_sorted > 0, "#2A9D8F", "#E76F51")
bp_cor <- barplot(cor_sorted, horiz = TRUE, las = 1, col = bar_cols, border = "white",
                  main = "Кореляція Пірсона фізико-хімічних параметрів із якістю вина",
                  xlab = "Коефіцієнт кореляції (r)", xlim = c(-0.4, 0.5))
abline(v = 0, lty = 2, col = "gray40", lwd = 1.5)
grid(nx = NULL, ny = NA, col = "gray90", lty = 1)
barplot(cor_sorted, horiz = TRUE, las = 1, col = bar_cols, border = "white", add = TRUE)
text(ifelse(cor_sorted > 0, cor_sorted + 0.03, cor_sorted - 0.03), bp_cor,
     labels = sprintf("%+.3f", cor_sorted), cex = 0.8, font = 2,
     col = ifelse(cor_sorted > 0, "#1D6B62", "#A3371E"))
dev.off()
cat("Збережено fig02_correlation_matrix.png\n")

# Графік 3: Вміст алкоголю проти якості вина (Boxplot)
png(p("outputs/figures/fig03_alcohol_vs_quality.png"), width = 2400, height = 1600, res = 300)
par(mar = c(5, 5, 4, 2), family = "sans")
boxplot(alcohol ~ quality, data = wine_all, col = "#2A9D8F", border = "#1D6B62",
        pch = 19, cex = 0.6, col.pch = "gray60",
        main = "Вміст алкоголю (% об.) залежно від оцінки якості вина",
        xlab = "Оцінка якості сомельє (Quality Score)", ylab = "Вміст спирту (% vol)")
grid(col = "gray90", lty = 1)
boxplot(alcohol ~ quality, data = wine_all, col = "#2A9D8F", border = "#1D6B62",
        pch = 19, cex = 0.6, col.pch = "gray60", add = TRUE)
means_alc <- tapply(wine_all$alcohol, wine_all$quality, mean)
points(1:length(means_alc), means_alc, col = "#D62828", pch = 18, cex = 1.6)
lines(1:length(means_alc), means_alc, col = "#D62828", lwd = 2, lty = 2)
legend("topleft", legend = c("Розподіл (IQR, медіана)", "Середнє значення групи"),
       col = c("#2A9D8F", "#D62828"), pch = c(15, 18), lty = c(NA, 2), bty = "n", cex = 0.9)
dev.off()
cat("Збережено fig03_alcohol_vs_quality.png\n")

# Графік 4: Летка кислотність проти якості вина (Boxplot)
png(p("outputs/figures/fig04_volatile_acidity_vs_quality.png"), width = 2400, height = 1600, res = 300)
par(mar = c(5, 5, 4, 2), family = "sans")
boxplot(volatile_acidity ~ quality, data = wine_all, col = "#E76F51", border = "#9C3A24",
        pch = 19, cex = 0.6, col.pch = "gray60",
        main = "Летка кислотність (г/дм³ оцтової кислоти) залежно від якості вина",
        xlab = "Оцінка якості сомельє (Quality Score)", ylab = "Летка кислотність (г/дм³)")
grid(col = "gray90", lty = 1)
boxplot(volatile_acidity ~ quality, data = wine_all, col = "#E76F51", border = "#9C3A24",
        pch = 19, cex = 0.6, col.pch = "gray60", add = TRUE)
means_va <- tapply(wine_all$volatile_acidity, wine_all$quality, mean)
points(1:length(means_va), means_va, col = "#1D3557", pch = 18, cex = 1.6)
lines(1:length(means_va), means_va, col = "#1D3557", lwd = 2, lty = 2)
legend("topright", legend = c("Розподіл (IQR, медіана)", "Середнє значення групи"),
       col = c("#E76F51", "#1D3557"), pch = c(15, 18), lty = c(NA, 2), bty = "n", cex = 0.9)
dev.off()
cat("Збережено fig04_volatile_acidity_vs_quality.png\n")

# ==============================================================================
# Крок 4. Побудова регресійних моделей та розрахунок робастних похибок HC3
# ==============================================================================
cat(">>> Крок 4. Оцінювання моделей OLS та розрахунок HC3 SE...\n")

# Функція розрахунку робастної коваріаційної матриці HC3 через точну матричну алгебру
calc_hc3_vcov <- function(model) {
  X <- model.matrix(model)
  e <- residuals(model)
  h <- hatvalues(model)
  u_hc3 <- e / (1 - h)
  XtX_inv <- solve(crossprod(X))
  meat <- crossprod(X, diag(u_hc3^2, nrow = length(u_hc3)) %*% X)
  vcov_hc3 <- XtX_inv %*% meat %*% XtX_inv
  return(vcov_hc3)
}

# Швидша векторна реалізація розрахунку HC3 для великих вибірок
calc_hc3_fast <- function(model) {
  X <- model.matrix(model)
  e <- residuals(model)
  h <- hatvalues(model)
  u <- e / (1 - h)
  Xu <- X * u
  XtX_inv <- solve(crossprod(X))
  vcov_hc3 <- XtX_inv %*% crossprod(Xu) %*% XtX_inv
  return(vcov_hc3)
}

# Модель 1: Тільки алкоголь (Bivariate)
m1 <- lm(quality ~ alcohol, data = wine_all)

# Модель 2: Ядро хімічних детермінант (Alcohol + Volatile Acidity + Sulphates + Citric Acid)
m2 <- lm(quality ~ alcohol + volatile_acidity + sulphates + citric_acid, data = wine_all)

# Модель 3: Повна специфікація з усіма 11 фізико-хімічними тестами
m3 <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
           chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
           pH + sulphates + alcohol, data = wine_all)

# Модель 4: Повна специфікація + тип вина (is_red) + взаємодії (Extension)
m4 <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
           chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
           pH + sulphates + alcohol + is_red +
           alcohol:is_red + volatile_acidity:is_red, data = wine_all)

models_list <- list("Model 1 (Bivariate)" = m1,
                    "Model 2 (Core Chemistry)" = m2,
                    "Model 3 (Full Physicochemical)" = m3,
                    "Model 4 (Full + Wine Type Interaction)" = m4)

# Збирання коефіцієнтів та HC3 похибок
table2_coefs <- do.call(rbind, lapply(names(models_list), function(m_name) {
  mod <- models_list[[m_name]]
  s <- summary(mod)
  vcov_hc3 <- calc_hc3_fast(mod)
  se_hc3 <- sqrt(diag(vcov_hc3))
  coefs <- coef(mod)
  t_vals <- coefs / se_hc3
  df_resid <- df.residual(mod)
  p_vals <- 2 * pt(-abs(t_vals), df = df_resid)
  ci_low <- coefs - qt(0.975, df = df_resid) * se_hc3
  ci_high <- coefs + qt(0.975, df = df_resid) * se_hc3
  
  data.frame(
    Model = m_name,
    Term = names(coefs),
    Estimate = round(coefs, 4),
    SE_Classical = round(s$coefficients[, "Std. Error"], 4),
    SE_HC3 = round(se_hc3, 4),
    t_stat_HC3 = round(t_vals, 3),
    p_value_HC3 = format.pval(p_vals, digits = 3, eps = 0.001),
    CI_95_Low = round(ci_low, 4),
    CI_95_High = round(ci_high, 4),
    R2 = round(s$r.squared, 4),
    Adj_R2 = round(s$adj.r.squared, 4),
    N = nobs(mod),
    stringsAsFactors = FALSE
  )
}))

write.csv(table2_coefs, p("outputs/tables/table02_models_coefficients.csv"), row.names = FALSE)
cat("Збережено outputs/tables/table02_models_coefficients.csv\n")

# Розрахунок VIF для діагностики мультиколінеарності (Модель 3)
calc_vif <- function(model) {
  X <- model.matrix(model)
  if ("(Intercept)" %in% colnames(X)) X <- X[, colnames(X) != "(Intercept)"]
  vifs <- sapply(colnames(X), function(var_name) {
    y_var <- X[, var_name]
    x_others <- X[, colnames(X) != var_name]
    m_vif <- lm(y_var ~ x_others)
    r2_vif <- summary(m_vif)$r.squared
    1 / (1 - r2_vif)
  })
  data.frame(Feature = names(vifs), VIF = round(vifs, 2), Multicollinearity = ifelse(vifs > 5, "Висока (>5)", "Безпечна (<5)"))
}

vif_df <- calc_vif(m3)
write.csv(vif_df, p("outputs/tables/table03_vif_diagnostics.csv"), row.names = FALSE)
cat("Збережено outputs/tables/table03_vif_diagnostics.csv\n")

# Графік 5: 4-панельна діагностика залишків Моделі 3
png(p("outputs/figures/fig05_residual_diagnostics.png"), width = 2400, height = 2000, res = 300)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.5, 2), family = "sans")

res <- residuals(m3)
fitted_vals <- fitted(m3)
std_res <- res / sd(res)

# Панель 1: Residuals vs Fitted
plot(fitted_vals, res, pch = 19, cex = 0.4, col = rgb(0.2, 0.4, 0.6, 0.3),
     main = "A. Залишки vs Прогнозовані значення (Лінійність)",
     xlab = "Прогнозована оцінка якості (Fitted)", ylab = "Залишки (Residuals)")
abline(h = 0, col = "#D62828", lwd = 2, lty = 2)
lines(lowess(fitted_vals, res, f = 0.2), col = "#2A9D8F", lwd = 2.5)
grid(col = "gray90")

# Панель 2: Q-Q Plot
qqnorm(std_res, pch = 19, cex = 0.4, col = rgb(0.1, 0.2, 0.4, 0.4),
       main = "B. Нормальний квантильний графік Q-Q")
qqline(std_res, col = "#D62828", lwd = 2, lty = 2)
grid(col = "gray90")

# Панель 3: Scale-Location (Гомоскедастичність)
plot(fitted_vals, sqrt(abs(std_res)), pch = 19, cex = 0.4, col = rgb(0.1, 0.5, 0.4, 0.3),
     main = "C. Графік Scale-Location (Гомоскедастичність)",
     xlab = "Прогнозована оцінка якості (Fitted)", ylab = "sqrt(|Стандартизовані залишки|)")
lines(lowess(fitted_vals, sqrt(abs(std_res)), f = 0.2), col = "#D62828", lwd = 2.5)
grid(col = "gray90")

# Панель 4: Гістограма залишків
hist(res, breaks = 35, probability = TRUE, col = "#A8DADC", border = "white",
     main = "D. Розподіл залишків моделі vs Нормальний дзвін",
     xlab = "Величина залишку", ylab = "Густина")
curve(dnorm(x, mean = 0, sd = sd(res)), add = TRUE, col = "#E63946", lwd = 2.5)
grid(col = "gray90")
dev.off()
cat("Збережено fig05_residual_diagnostics.png\n")

# ==============================================================================
# Крок 5. Перевірки стійкості (Robustness Checks) та плацебо-тести
# ==============================================================================
cat(">>> Крок 5. Проведення тестів на стійкість та плацебо...\n")

# Специфікація 1: Базова повна модель (усі вина)
# Специфікація 2: Тільки червоне вино
m_rob_red <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
                  chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
                  pH + sulphates + alcohol, data = wine_all[wine_all$wine_type == "red", ])

# Специфікація 3: Тільки біле вино
m_rob_white <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
                    chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
                    pH + sulphates + alcohol, data = wine_all[wine_all$wine_type == "white", ])

# Специфікація 4: Без крайніх оцінок (видалено quality == 3 та quality == 9)
m_rob_trunc <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
                    chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
                    pH + sulphates + alcohol, data = wine_all[!wine_all$quality %in% c(3, 9), ])

# Специфікація 5: Логарифмовані ключові нелінійні ознаки (log(alcohol), log(volatile_acidity))
m_rob_log <- lm(quality ~ fixed_acidity + log(volatile_acidity) + citric_acid + log(residual_sugar) +
                  chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
                  pH + sulphates + log(alcohol), data = wine_all)

# Специфікація 6: Плацебо-тест 1 — додавання випадкового шуму (random noise)
set.seed(123)
wine_all$placebo_noise <- rnorm(nrow(wine_all))
m_rob_noise <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
                    chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
                    pH + sulphates + alcohol + placebo_noise, data = wine_all)

rob_list <- list(
  "1. Базова повна модель (усі вина)" = m3,
  "2. Підвибірка: Тільки червоне вино" = m_rob_red,
  "3. Підвибірка: Тільки біле вино" = m_rob_white,
  "4. Без крайніх викидів (оцінки 4-8)" = m_rob_trunc,
  "5. Логарифмічні ознаки (log-transform)" = m_rob_log,
  "6. Плацебо: Додано випадковий шум" = m_rob_noise
)

table4_rob <- do.call(rbind, lapply(names(rob_list), function(spec_name) {
  mod <- rob_list[[spec_name]]
  s <- summary(mod)
  vcov_h <- calc_hc3_fast(mod)
  se_h <- sqrt(diag(vcov_h))
  
  # Оцінка для alcohol
  alc_var <- grep("alcohol", names(coef(mod)), value = TRUE)[1]
  alc_beta <- coef(mod)[alc_var]
  alc_se <- se_h[alc_var]
  alc_p <- 2 * pt(-abs(alc_beta / alc_se), df = df.residual(mod))
  
  # Оцінка для volatile_acidity
  va_var <- grep("volatile_acidity", names(coef(mod)), value = TRUE)[1]
  va_beta <- coef(mod)[va_var]
  va_se <- se_h[va_var]
  va_p <- 2 * pt(-abs(va_beta / va_se), df = df.residual(mod))
  
  data.frame(
    Specification = spec_name,
    N = nobs(mod),
    R2 = round(s$r.squared, 4),
    Alcohol_Beta = round(alc_beta, 4),
    Alcohol_SE_HC3 = round(alc_se, 4),
    Alcohol_p = format.pval(alc_p, digits = 3, eps = 0.001),
    VolatileAcidity_Beta = round(va_beta, 4),
    VolatileAcidity_SE_HC3 = round(va_se, 4),
    VolatileAcidity_p = format.pval(va_p, digits = 3, eps = 0.001),
    stringsAsFactors = FALSE
  )
}))

write.csv(table4_rob, p("outputs/tables/table04_robustness_checks.csv"), row.names = FALSE)
cat("Збережено outputs/tables/table04_robustness_checks.csv\n")

# Вивід точної статистики плацебо-шуму (HC3)
vcov_noise <- calc_hc3_fast(m_rob_noise)
se_noise_hc3 <- sqrt(diag(vcov_noise))["placebo_noise"]
beta_noise <- coef(m_rob_noise)["placebo_noise"]
p_noise_hc3 <- 2 * pt(-abs(beta_noise / se_noise_hc3), df = df.residual(m_rob_noise))
cat(sprintf("Плацебо-шум (HC3): beta = %.4f, SE_HC3 = %.4f, p = %.4f\n", beta_noise, se_noise_hc3, p_noise_hc3))

# Плацебо-тест 2: Перестановка (Permutation Test, 1000 ітерацій)
cat(">>> Виконання плацебо-тесту перестановки (1000 ітерацій)...\n")
set.seed(42)
n_perm <- 1000
perm_betas <- numeric(n_perm)

# Базовий розрахунок для alcohol у простій специфікації
actual_beta <- coef(lm(quality ~ alcohol, data = wine_all))["alcohol"]

for (i in 1:n_perm) {
  shuffled_alc <- sample(wine_all$alcohol)
  m_perm <- lm(wine_all$quality ~ shuffled_alc)
  perm_betas[i] <- coef(m_perm)["shuffled_alc"]
}
cat(sprintf("Перестановки (1000): min = %.4f, max = %.4f, 95%% CI = [%.4f, %.4f], actual_beta = %.4f\n",
            min(perm_betas), max(perm_betas), quantile(perm_betas, 0.025), quantile(perm_betas, 0.975), actual_beta))

png(p("outputs/figures/fig06_permutation_placebo.png"), width = 2400, height = 1600, res = 300)
par(mar = c(5, 5, 4, 2), family = "sans")
hist(perm_betas, breaks = 30, probability = TRUE, col = "#E9D8A6", border = "white",
     xlim = c(-0.1, max(actual_beta * 1.15, 0.4)),
     main = "Плацебо-тест: Розподіл 1,000 перестановок алкоголю vs Реальний коефіцієнт",
     xlab = "Оцінка коефіцієнта бета при випадковому перемішуванні", ylab = "Густина імовірності")
lines(density(perm_betas), col = "#EE9B00", lwd = 2.5)
abline(v = 0, lty = 2, col = "gray40", lwd = 1.5)
abline(v = actual_beta, col = "#9B2226", lwd = 3, lty = 1)
text(actual_beta, max(density(perm_betas)$y) * 0.8,
     labels = sprintf("Реальний коефіцієнт\nbeta = +%.3f (p < 0.001)", actual_beta),
     pos = 2, col = "#9B2226", font = 2, cex = 0.9)
grid(col = "gray90")
dev.off()
cat("Збережено fig06_permutation_placebo.png\n")

# ==============================================================================
# Крок 6. Реплікація та перевірка на тестовій вибірці (Train 80% / Test 20%)
# ==============================================================================
cat(">>> Крок 6. Розбиття на Train (80%) / Test (20%) та реплікаційний бенчмарк...\n")
set.seed(42)
n_tot <- nrow(wine_all)
tr_idx <- sample(seq_len(n_tot), size = floor(0.80 * n_tot))

train_wine <- wine_all[tr_idx, ]
test_wine  <- wine_all[-tr_idx, ]

# Навчання на Train
m0_tr <- lm(quality ~ 1, data = train_wine) # Baseline (Mean only)
m1_tr <- lm(quality ~ alcohol, data = train_wine)
m2_tr <- lm(quality ~ alcohol + volatile_acidity + sulphates + citric_acid, data = train_wine)
m3_tr <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
              chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
              pH + sulphates + alcohol, data = train_wine)
m4_tr <- lm(quality ~ fixed_acidity + volatile_acidity + citric_acid + residual_sugar +
              chlorides + free_sulfur_dioxide + total_sulfur_dioxide + density +
              pH + sulphates + alcohol + is_red +
              alcohol:is_red + volatile_acidity:is_red, data = train_wine)

eval_models <- list("0. Baseline (Mean Only)" = m0_tr,
                     "1. Model 1 (Alcohol only)" = m1_tr,
                     "2. Model 2 (Chemical Core)" = m2_tr,
                     "3. Model 3 (Full Physicochemical)" = m3_tr,
                     "4. Model 4 (Full + Wine Type)" = m4_tr)

table5_bench <- do.call(rbind, lapply(names(eval_models), function(m_n) {
  mod <- eval_models[[m_n]]
  preds <- predict(mod, newdata = test_wine)
  actuals <- test_wine$quality
  
  rmse <- sqrt(mean((actuals - preds)^2))
  mae <- mean(abs(actuals - preds))
  r2 <- 1 - sum((actuals - preds)^2) / sum((actuals - mean(actuals))^2)
  max_err <- max(abs(actuals - preds))
  
  data.frame(
    Model = m_n,
    Test_RMSE = round(rmse, 4),
    Test_MAE = round(mae, 4),
    Test_R2 = round(r2, 4),
    Max_Absolute_Error = round(max_err, 4),
    Cortez_2009_MAD_Benchmark = ifelse(grepl("Baseline", m_n), "---", "0.50 Red / 0.59 White (MR); 0.46 / 0.45 (SVM)"),
    stringsAsFactors = FALSE
  )
}))

write.csv(table5_bench, p("outputs/tables/table05_replication_benchmark.csv"), row.names = FALSE)
cat("Збережено outputs/tables/table05_replication_benchmark.csv\n")

# Графік 7: Actual vs Predicted на тесті (Модель 3)
png(p("outputs/figures/fig07_actual_vs_predicted.png"), width = 2400, height = 1800, res = 300)
par(mar = c(5, 5, 4, 2), family = "sans")

test_preds <- predict(m3_tr, newdata = test_wine)
plot(test_preds, test_wine$quality, pch = 19, cex = 0.5, col = rgb(0.15, 0.45, 0.65, 0.35),
     main = "Фактичні та спрогнозовані оцінки якості вина на тесті (Model 3 OLS)",
     xlab = "Прогнозований бал якості (Predicted Quality Score)",
     ylab = "Фактична оцінка експертів (Actual Quality Score)",
     xlim = c(3, 9), ylim = c(3, 9))
abline(0, 1, col = "#D62828", lwd = 2.5, lty = 1)
abline(h = mean(test_wine$quality), col = "gray50", lty = 2)
grid(col = "gray90")
legend("topleft", legend = c("Ідеальний прогноз (y = x)", "Середнє значення вибірки"),
       col = c("#D62828", "gray50"), lty = c(1, 2), lwd = c(2.5, 1), bty = "n")
dev.off()
cat("Збережено fig07_actual_vs_predicted.png\n")

# Графік 8: Стандартизований Forest Plot коефіцієнтів Моделі 3 (на +1 SD ознаки) з 95% HC3 ДІ
png(p("outputs/figures/fig08_coefficients_forest_plot.png"), width = 2600, height = 1900, res = 300)
par(mar = c(5.2, 11.5, 4.2, 3.5), family = "sans")

m3_sub <- table2_coefs[table2_coefs$Model == "Model 3 (Full Physicochemical)" & table2_coefs$Term != "(Intercept)", ]
# Масштабування на 1 стандартне відхилення кожної ознаки (щоб усі 11 факторів були порівнянні на одній шкалі)
sd_vec <- sapply(m3_sub$Term, function(v) sd(wine_all[[v]]))
m3_sub$Std_Est <- m3_sub$Estimate * sd_vec
m3_sub$Std_Low <- m3_sub$CI_95_Low * sd_vec
m3_sub$Std_High <- m3_sub$CI_95_High * sd_vec
m3_sub$Is_Sig <- !(m3_sub$Std_Low <= 0 & m3_sub$Std_High >= 0)
m3_sub <- m3_sub[order(m3_sub$Std_Est), ]

k <- nrow(m3_sub)
y_pos <- 1:k
pt_cols <- ifelse(!m3_sub$Is_Sig, "#8D99AE", ifelse(m3_sub$Std_Est > 0, "#2A9D8F", "#E76F51"))
ci_cols <- ifelse(!m3_sub$Is_Sig, "#6C757D", ifelse(m3_sub$Std_Est > 0, "#1D6B62", "#A3371E"))

x_min <- min(m3_sub$Std_Low) - 0.08
x_max <- max(m3_sub$Std_High) + 0.10

plot(m3_sub$Std_Est, y_pos, xlim = c(x_min, x_max),
     ylim = c(0.4, k + 0.6), yaxt = "n", pch = 19, cex = 1.4, col = pt_cols,
     main = "Стандартизовані коефіцієнти Моделі 3 (OLS, 95% ДІ HC3)",
     xlab = "Зміна балу якості на +1 стандартне відхилення (SD) ознаки", ylab = "",
     cex.main = 1.15, cex.lab = 1.0)
axis(2, at = y_pos, labels = m3_sub$Term, las = 1, cex.axis = 0.95)
abline(v = 0, lty = 2, col = "gray40", lwd = 1.6)
grid(nx = NULL, ny = NA, col = "gray90")

for (j in 1:k) {
  if (abs(m3_sub$Std_High[j] - m3_sub$Std_Low[j]) > 1e-6) {
    arrows(m3_sub$Std_Low[j], y_pos[j], m3_sub$Std_High[j], y_pos[j],
           angle = 90, code = 3, length = 0.05, col = ci_cols[j], lwd = 2.2)
  }
}
points(m3_sub$Std_Est, y_pos, pch = 19, cex = 1.4, col = pt_cols)

text(ifelse(m3_sub$Std_Est >= 0, m3_sub$Std_High + 0.015, m3_sub$Std_Low - 0.015),
     y_pos,
     labels = sprintf("%+.3f", m3_sub$Std_Est),
     pos = ifelse(m3_sub$Std_Est >= 0, 4, 2),
     cex = 0.82, font = 2, col = ci_cols)

legend("topleft",
       legend = c("Позитивний значущий (p < 0.05)", "Негативний значущий (p < 0.05)", "Незначущий (95% ДІ містить 0)"),
       col = c("#2A9D8F", "#E76F51", "#8D99AE"), pch = 19, bty = "n", cex = 0.88)
dev.off()
cat("Збережено fig08_coefficients_forest_plot.png\n")

cat("==================================================================\n")
cat(">>> ПАЙПЛАЙН УСПІШНО ВИКОНАНО! Усі таблиці та фігури згенеровано.\n")
cat("==================================================================\n")

