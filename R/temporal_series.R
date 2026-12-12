paquetes <- c("MASS", "mice", "tidyverse", "corrplot", "ranger", "plotly",
              "gplots", "rstatix", "rcompanion", "car", "forecast", "pROC",
              "ggplot2")
for (p in paquetes) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

df <- read.csv("data/raw/daily-website-visitors.csv")
df$Date <- as.Date(df$Date, format = "%m/%d/%Y")

cols_num <- c("Page.Loads", "Unique.Visits", "First.Time.Visits", "Returning.Visits")
for (col in cols_num) {
  df[[col]] <- as.numeric(gsub(",", "", df[[col]]))
}

exportar_pdf <- TRUE # Cambiar a TRUE para exportar todos los gráficos a PDF
if (exportar_pdf && !dir.exists("output")) dir.create("output", recursive = TRUE)

aplicar_estilo_base <- function() {
  par(cex.lab = 1.4, cex.axis = 1.25, cex.main = 1.45, mar = c(5, 5.2, 4, 2) + 0.1)
}
if (!exportar_pdf) aplicar_estilo_base()

theme_ts <- theme_minimal(base_size = 16) +
  theme(
    plot.title   = element_text(size = 18, face = "bold"),
    axis.title   = element_text(size = 16),
    axis.text    = element_text(size = 14),
    legend.title = element_text(size = 15, face = "bold"),
    legend.text  = element_text(size = 14)
  )

summary(df)

if (exportar_pdf) pdf("output/TS_01_Serie_Diaria.pdf", width = 10, height = 6)
p_diaria <- ggplot(df, aes(x = Date, y = Unique.Visits)) +
  geom_line(color = "steelblue") +
  theme_ts +
  labs(
    title = "Daily Unique Website Visits (2014-2020)",
    x = "Date",
    y = "Unique Visits"
  )
print(p_diaria)
if (exportar_pdf) dev.off()

visitors <- ts(df$Unique.Visits, start = 1, frequency = 7)

# Hacemos un primer análisis para ver que la serie tenga un comportamiento
# interesante para la práctica
if (exportar_pdf) {
  pdf("output/TS_02_EDA_Diaria.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

##  Dibujamos los componentes de la serie
plot(decompose(visitors))
if (exportar_pdf) dev.off()

##  Dibujamos varianza vs media y un boxplot en periodos de 90 muestras (~1 trimestre)
if (exportar_pdf) {
  pdf("output/TS_02b_Homocedasticidad_Diaria.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

periodos <- ceiling(seq_along(df$Unique.Visits) / 90)

medias <- tapply(df$Unique.Visits, periodos, mean)
varianzas <- tapply(df$Unique.Visits, periodos, var)
plot(medias, varianzas,
     xlab = "Media", ylab = "Varianza",
     main = "Varianza vs Media de Unique.Visits",
     pch = 19)

boxplot(df$Unique.Visits ~ periodos,
        xlab = "Periodo (90 días)", ylab = "Unique Visits",
        main = "Unique Visits en periodos de 90 días")
if (exportar_pdf) dev.off()

##  ACF y PACF para comprobar la estacionariedad de la serie temporal
if (exportar_pdf) {
  pdf("output/TS_02c_ACF_PACF_Diaria.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}
par(mfrow = c(1, 2))
acf(visitors, ylim = c(-1, 1), lag.max = 40)
pacf(visitors, ylim = c(-1, 1), lag.max = 40)
par(mfrow = c(1, 1))
if (exportar_pdf) dev.off()

#  División en conjunto de ajuste (entrenamiento) y validación (últimos 365 días)
n_val <- 365
n_total <- nrow(df)
df_train <- df[1:(n_total - n_val), ]
df_val <- df[(n_total - n_val + 1):n_total, ]

##  Serie de entrenamiento (frecuencia semanal = 7 días)
train <- ts(df_train$Unique.Visits, start = 1, frequency = 7)

##  Vista la heterocedasticidad en los gráficos anteriores,
##  transformamos los datos
lambda <- BoxCox.lambda(train)
bctrain <- BoxCox(train, lambda)

###   Comprobamos
if (exportar_pdf) {
  pdf("output/TS_03_SARIMA7_Transformacion_y_Dif.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

periodos <- ceiling(seq_along(bctrain) / 90)

medias <- tapply(bctrain, periodos, mean)
varianzas <- tapply(bctrain, periodos, var)
plot(medias, varianzas,
     xlab = "Media", ylab = "Varianza",
     main = "Varianza vs Media de Unique.Visits (Box-Cox)",
     pch = 19)

##  Estacionalidad y autocorrelación de bctrain
###  (ACF y PACF iguales al dataset original)
par(mfrow = c(1, 2))
acf(bctrain, ylim = c(-1, 1), lag.max = 40)
pacf(bctrain, ylim = c(-1, 1), lag.max = 40)

##  Diferenciación estacional (lag 7) y regular (lag 1)
bctrain_d7 <- diff(bctrain, lag = 7)
par(mfrow = c(1, 2))
acf(bctrain_d7, ylim = c(-1, 1), lag.max = 40, main = "ACF diff lag 7")
pacf(bctrain_d7, ylim = c(-1, 1), lag.max = 40, main = "PACF diff lag 7")

bctrain_d7_1 <- diff(bctrain_d7, lag = 1)
par(mfrow = c(1, 2))
acf(bctrain_d7_1, ylim = c(-1, 1), lag.max = 40, main = "ACF diff lag 7 y 1")
pacf(bctrain_d7_1, ylim = c(-1, 1), lag.max = 40, main = "PACF diff lag 7 y 1")
par(mfrow = c(1, 1))
if (exportar_pdf) dev.off()

# Ajuste del modelo SARIMA(0,1,2)(1,1,1)[7] sobre bctrain
sarima <- arima(
  bctrain,
  order    = c(0, 1, 2),
  seasonal = list(order = c(1, 1, 1), period = 7)
)
print(sarima)
bic_sarima <- BIC(sarima)
cat("BIC:", bic_sarima, "\n")

##  T-ratios y test de significación de los parámetros (H0: coef = 0)
se <- sqrt(diag(vcov(sarima)))
t_ratio <- coef(sarima) / se
p_valor <- 2 * (1 - pnorm(abs(t_ratio)))
signif_table <- data.frame(
  coef = round(coef(sarima), 4),
  se = round(se, 4),
  t_ratio = round(t_ratio, 4),
  p_valor = signif(p_valor, 4),
  significativo = abs(t_ratio) > 1.96
)
print(signif_table)

##  Análisis de los residuos
res <- residuals(sarima)

if (exportar_pdf) {
  pdf("output/TS_04_SARIMA7_Residuos.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

###   Gráfico de residuos sobre el tiempo (Homocedasticidad)
plot(res, main = "Residuos SARIMA(0,1,2)(1,1,1)[7]") # Hay algunos outliers

###   Q-Q Plot y Densidad Teórica (Normalidad)
par(mfrow = c(1, 2), mar = c(4.5, 4.8, 3.5, 2))
qqnorm(res) # Los outliers desvían las colas
qqline(res, col = 2, lwd = 2)
hist(res, breaks = 30, freq = FALSE) # Outliers en los extremos del histograma
curve(dnorm(x, mean = mean(res), sd = sd(res)), col = 2, add = TRUE)
aplicar_estilo_base()

###   ACF y PACF de los residuos (Independencia)
par(mfrow = c(1, 2))
acf(res, ylim = c(-1, 1), lag.max = 40, main = "ACF residuos SARIMA")
pacf(res, ylim = c(-1, 1), lag.max = 40, main = "PACF residuos SARIMA")
par(mfrow = c(1, 1))

###   Test de Ljung-Box (Independencia conjunta hasta 2, 3 y 4 semanas)
for (lag_lb in c(14, 21, 28)) {
  print(Box.test(res, lag = lag_lb, type = "Ljung-Box", fitdf = length(coef(sarima))))
}

###   Comprobación de la librería forecast (mismos resultados)
checkresiduals(sarima)
if (exportar_pdf) dev.off()

# Predicción a 1 año (n_val = 365 días, correspondiente a df_val)
pred  <- predict(sarima, n.ahead = n_val)
pr_bc <- pred$pred
se_bc <- pred$se

##  Intervalos en escala Box-Cox
li_bc <- pr_bc - 1.96 * se_bc # límite inferior Box-Cox
ls_bc <- pr_bc + 1.96 * se_bc # límite superior Box-Cox
if (lambda > 0) {
  li_bc <- pmax(li_bc, -1 / lambda)
}

##  Deshacer transformación Box-Cox
li <- InvBoxCox(li_bc, lambda)
pr <- InvBoxCox(pr_bc, lambda)
ls <- InvBoxCox(ls_bc, lambda)

if (exportar_pdf) {
  pdf("output/TS_05_SARIMA7_Prediccion.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

##  Gráfico serie completa vs predicción
par(mfrow = c(1, 1))
ts.plot(visitors,
        li, ls, pr,
        lty  = c(1, 2, 2, 1),
        col  = c("black", "blue", "blue", "red"),
        main = "Predicción SARIMA(0,1,2)(1,1,1)[7] vs Serie Real",
        ylab = "Unique Visits")
legend("topleft",
       legend = c("Real", "Predicción", "IC 95%"),
       col = c("black", "red", "blue"),
       lty = c(1, 1, 2), bty = "n", cex = 1.3)

##  Comparación detallada con df_val
val_ts <- ts(df_val$Unique.Visits, start = start(pr), frequency = 7)
ts.plot(val_ts,
        li, ls, pr,
        lty  = c(1, 2, 2, 1),
        col  = c("black", "blue", "blue", "red"),
        main = "Validación: Real (df_val) vs Predicción (365 días)",
        ylab = "Unique Visits")
legend("topleft",
       legend = c("Real (df_val)", "Predicción", "IC 95%"),
       col = c("black", "red", "blue"),
       lty = c(1, 1, 2), bty = "n", cex = 1.3)
if (exportar_pdf) dev.off()

comparacion <- data.frame(
  Date      = df_val$Date,
  Real      = df_val$Unique.Visits,
  Pred      = round(as.numeric(pr), 2),
  LI_95     = round(as.numeric(li), 2),
  LS_95     = round(as.numeric(ls), 2),
  Error     = round(df_val$Unique.Visits - as.numeric(pr), 2),
  Error_Abs = round(abs(df_val$Unique.Visits - as.numeric(pr)), 2)
)

mae  <- mean(comparacion$Error_Abs)
rmse <- sqrt(mean(comparacion$Error^2))
mape <- mean(comparacion$Error_Abs / comparacion$Real) * 100
cov95 <- mean(comparacion$Real >= comparacion$LI_95 & comparacion$Real <= comparacion$LS_95) * 100

cat("\n--- Métricas de validación (df_val) ---\n")
cat(sprintf("MAE:  %.2f\nRMSE: %.2f\nMAPE: %.2f%%\nCobertura IC 95%%: %.2f%%\n",
            mae, rmse, mape, cov95))

# ==============================================================================
# SEGUNDA PARTE: MODELO SEMANAL SARIMA (period = 52) Y COMPARACIÓN DIARIA
# ==============================================================================

##  Agregación semanal (media diaria por semana completa de 7 días)
df$week <- as.Date(cut(df$Date, breaks = "week", start.on.monday = FALSE))
wk_mean <- aggregate(Unique.Visits ~ week, data = df, FUN = mean)
wk_n    <- aggregate(Unique.Visits ~ week, data = df, FUN = length)
df_weekly <- merge(wk_mean, wk_n, by = "week", suffixes = c("", "_n"))
df_weekly <- df_weekly[df_weekly$Unique.Visits_n == 7, c("week", "Unique.Visits")]
df_weekly <- df_weekly[order(df_weekly$week), ]

summary(df_weekly)

visitors_52 <- ts(df_weekly$Unique.Visits, start = 1, frequency = 52)

##  Descomposición, varianza vs media, boxplot y ACF/PACF semanales
if (exportar_pdf) {
  pdf("output/TS_06_EDA_Semanal_52.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

plot(decompose(visitors_52))
if (exportar_pdf) dev.off()

if (exportar_pdf) {
  pdf("output/TS_06b_Homocedasticidad_Semanal.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

periodos_52 <- ceiling(seq_along(df_weekly$Unique.Visits) / 26)
medias_52    <- tapply(df_weekly$Unique.Visits, periodos_52, mean)
varianzas_52 <- tapply(df_weekly$Unique.Visits, periodos_52, var)
plot(medias_52, varianzas_52,
     xlab = "Media", ylab = "Varianza",
     main = "Varianza vs Media semanal (Unique.Visits)",
     pch = 19)

boxplot(df_weekly$Unique.Visits ~ periodos_52,
        xlab = "Periodo (26 semanas)", ylab = "Unique Visits (media diaria)",
        main = "Unique Visits semanales en periodos de 26 semanas")
if (exportar_pdf) dev.off()

if (exportar_pdf) {
  pdf("output/TS_06c_ACF_PACF_Semanal.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}
par(mfrow = c(1, 2))
acf(visitors_52, ylim = c(-1, 1), lag.max = 60, main = "ACF semanal")
pacf(visitors_52, ylim = c(-1, 1), lag.max = 60, main = "PACF semanal")
par(mfrow = c(1, 1))
if (exportar_pdf) dev.off()

##  División entrenamiento / validación alineada con df_val
df_val_52   <- df_weekly[df_weekly$week >= min(df_val$Date), ]
df_train_52 <- df_weekly[df_weekly$week < min(df_val_52$week), ]
n_val_52    <- nrow(df_val_52)

train_52 <- ts(df_train_52$Unique.Visits, start = 1, frequency = 52)

##  Transformación Box-Cox sobre train_52
lambda_52  <- BoxCox.lambda(train_52)
bctrain_52 <- BoxCox(train_52, lambda_52)

if (exportar_pdf) {
  pdf("output/TS_07_SARIMA52_Transformacion_y_Dif.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

periodos_52_tr <- ceiling(seq_along(bctrain_52) / 26)
medias_52_bc    <- tapply(bctrain_52, periodos_52_tr, mean)
varianzas_52_bc <- tapply(bctrain_52, periodos_52_tr, var)
plot(medias_52_bc, varianzas_52_bc,
     xlab = "Media", ylab = "Varianza",
     main = "Varianza vs Media semanal (Box-Cox)",
     pch = 19)

par(mfrow = c(1, 2))
acf(bctrain_52, ylim = c(-1, 1), lag.max = 60, main = "ACF bctrain_52")
pacf(bctrain_52, ylim = c(-1, 1), lag.max = 60, main = "PACF bctrain_52")

##  Diferenciación estacional (lag 52) y regular (lag 1)
bctrain_52_d52 <- diff(bctrain_52, lag = 52)
par(mfrow = c(1, 2))
acf(bctrain_52_d52, ylim = c(-1, 1), lag.max = 60, main = "ACF diff lag 52")
pacf(bctrain_52_d52, ylim = c(-1, 1), lag.max = 60, main = "PACF diff lag 52")

bctrain_52_d52_1 <- diff(bctrain_52_d52, lag = 1)
par(mfrow = c(1, 2))
acf(bctrain_52_d52_1, ylim = c(-1, 1), lag.max = 60, main = "ACF diff lag 52 y 1")
pacf(bctrain_52_d52_1, ylim = c(-1, 1), lag.max = 60, main = "PACF diff lag 52 y 1")
par(mfrow = c(1, 1))
if (exportar_pdf) dev.off()

##  Ajuste del modelo SARIMA(0,1,2)(0,1,1)[52] sobre bctrain_52
sarima_52 <- arima(
  bctrain_52,
  order    = c(0, 1, 2),
  seasonal = list(order = c(0, 1, 1), period = 52)
)
print(sarima_52)
bic_sarima_52 <- BIC(sarima_52)
cat("BIC (period = 52):", bic_sarima_52, "\n")

##  T-ratios y test de significación (period = 52)
se_52      <- sqrt(diag(vcov(sarima_52)))
t_ratio_52 <- coef(sarima_52) / se_52
p_valor_52 <- 2 * (1 - pnorm(abs(t_ratio_52)))
signif_table_52 <- data.frame(
  coef = round(coef(sarima_52), 4),
  se = round(se_52, 4),
  t_ratio = round(t_ratio_52, 4),
  p_valor = signif(p_valor_52, 4),
  significativo = abs(t_ratio_52) > 1.96
)
print(signif_table_52)

##  Análisis de los residuos (period = 52)
res_52 <- residuals(sarima_52)

if (exportar_pdf) {
  pdf("output/TS_08_SARIMA52_Residuos.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

plot(res_52, main = "Residuos SARIMA(0,1,2)(0,1,1)[52]")

par(mfrow = c(1, 2), mar = c(4.5, 4.8, 3.5, 2))
qqnorm(res_52)
qqline(res_52, col = 2, lwd = 2)
hist(res_52, breaks = 30, freq = FALSE)
curve(dnorm(x, mean = mean(res_52), sd = sd(res_52)), col = 2, add = TRUE)
aplicar_estilo_base()

par(mfrow = c(1, 2))
acf(res_52, ylim = c(-1, 1), lag.max = 60, main = "ACF residuos SARIMA[52]")
pacf(res_52, ylim = c(-1, 1), lag.max = 60, main = "PACF residuos SARIMA[52]")
par(mfrow = c(1, 1))

for (lag_lb in c(12, 20, 52)) {
  print(Box.test(res_52, lag = lag_lb, type = "Ljung-Box", fitdf = length(coef(sarima_52))))
}

checkresiduals(sarima_52)
if (exportar_pdf) dev.off()

##  Comprobación: modelo SARIMA[52] restringido sin ma1 (fixed = c(0, NA, NA))
##  ma1 tenía p > 0.05; probamos fijarlo a 0 manteniendo ma2 y sma1.
##  Aunque mejora BIC y todos los parámetros son significativos, empeora AIC
##  y falla Ljung-Box en lag 20 (p < 0.05), por lo que mantenemos el modelo completo.
sarima_52_fixed <- arima(
  bctrain_52,
  order    = c(0, 1, 2),
  seasonal = list(order = c(0, 1, 1), period = 52),
  fixed    = c(0, NA, NA)
)
print(sarima_52_fixed)
cat("AIC completo:", AIC(sarima_52), "| AIC restringido:", AIC(sarima_52_fixed), "\n")
cat("BIC completo:", bic_sarima_52, "| BIC restringido:", BIC(sarima_52_fixed), "\n")

se_52_fixed      <- sqrt(diag(vcov(sarima_52_fixed)))
coef_52_fixed    <- coef(sarima_52_fixed)[names(se_52_fixed)]
t_ratio_52_fixed <- coef_52_fixed / se_52_fixed
p_valor_52_fixed <- 2 * (1 - pnorm(abs(t_ratio_52_fixed)))
print(data.frame(
  coef = round(coef_52_fixed, 4),
  se = round(se_52_fixed, 4),
  t_ratio = round(t_ratio_52_fixed, 4),
  p_valor = signif(p_valor_52_fixed, 4),
  significativo = abs(t_ratio_52_fixed) > 1.96
))

res_52_fixed <- residuals(sarima_52_fixed)
for (lag_lb in c(12, 20, 52)) {
  print(Box.test(res_52_fixed, lag = lag_lb, type = "Ljung-Box", fitdf = length(se_52_fixed)))
}

##  Predicción semanal a 1 año (n_val_52 semanas)
pred_52  <- predict(sarima_52, n.ahead = n_val_52)
pr_52_bc <- pred_52$pred
se_52_bc <- pred_52$se

li_52_bc <- pr_52_bc - 1.96 * se_52_bc
ls_52_bc <- pr_52_bc + 1.96 * se_52_bc
if (lambda_52 > 0) {
  li_52_bc <- pmax(li_52_bc, -1 / lambda_52)
}

li_52 <- InvBoxCox(li_52_bc, lambda_52)
pr_52 <- InvBoxCox(pr_52_bc, lambda_52)
ls_52 <- InvBoxCox(ls_52_bc, lambda_52)

if (exportar_pdf) {
  pdf("output/TS_09_SARIMA52_Prediccion.pdf", width = 11, height = 7)
  aplicar_estilo_base()
}

par(mfrow = c(1, 1))
ts.plot(visitors_52,
        li_52, ls_52, pr_52,
        lty  = c(1, 2, 2, 1),
        col  = c("black", "blue", "blue", "red"),
        main = "Predicción SARIMA(0,1,2)(0,1,1)[52] vs Serie Semanal",
        ylab = "Unique Visits (media diaria)")
legend("topleft",
       legend = c("Real", "Predicción", "IC 95%"),
       col = c("black", "red", "blue"),
       lty = c(1, 1, 2), bty = "n", cex = 1.3)

val_52_ts <- ts(df_val_52$Unique.Visits, start = start(pr_52), frequency = 52)
ts.plot(val_52_ts,
        li_52, ls_52, pr_52,
        lty  = c(1, 2, 2, 1),
        col  = c("black", "blue", "blue", "red"),
        main = "Validación semanal: Real vs Predicción [52]",
        ylab = "Unique Visits (media diaria)")
legend("topleft",
       legend = c("Real (df_val_52)", "Predicción", "IC 95%"),
       col = c("black", "red", "blue"),
       lty = c(1, 1, 2), bty = "n", cex = 1.3)

##  Validación diaria de SARIMA[52] sobre df_val
pred_52_df <- data.frame(
  week     = df_val_52$week,
  Pred_52  = as.numeric(pr_52),
  LI_95_52 = as.numeric(li_52),
  LS_95_52 = as.numeric(ls_52)
)

val_52_diario <- merge(
  transform(df_val, week = as.Date(cut(Date, breaks = "week", start.on.monday = FALSE))),
  pred_52_df,
  by = "week"
)
val_52_diario <- val_52_diario[order(val_52_diario$Date), ]

val_52_diario_ts <- ts(val_52_diario$Unique.Visits, frequency = 7)
li_52_diario_ts  <- ts(val_52_diario$LI_95_52, frequency = 7)
pr_52_diario_ts  <- ts(val_52_diario$Pred_52, frequency = 7)
ls_52_diario_ts  <- ts(val_52_diario$LS_95_52, frequency = 7)

ts.plot(val_52_diario_ts,
        li_52_diario_ts, ls_52_diario_ts, pr_52_diario_ts,
        lty  = c(1, 2, 2, 1),
        col  = c("black", "blue", "blue", "red"),
        main = "Validación diaria: Real (df_val) vs Predicción [52]",
        ylab = "Unique Visits")
legend("topleft",
       legend = c("Real (df_val)", "Predicción [52]", "IC 95%"),
       col = c("black", "red", "blue"),
       lty = c(1, 1, 2), bty = "n", cex = 1.3)
if (exportar_pdf) dev.off()

err_52_diario   <- val_52_diario$Unique.Visits - val_52_diario$Pred_52
mae_52_diario   <- mean(abs(err_52_diario))
rmse_52_diario  <- sqrt(mean(err_52_diario^2))
mape_52_diario  <- mean(abs(err_52_diario) / val_52_diario$Unique.Visits) * 100
cov95_52_diario <- mean(val_52_diario$Unique.Visits >= val_52_diario$LI_95_52 &
                        val_52_diario$Unique.Visits <= val_52_diario$LS_95_52) * 100

cat("\n--- Métricas de validación diaria SARIMA[52] (sobre df_val) ---\n")
cat(sprintf("MAE:  %.2f\nRMSE: %.2f\nMAPE: %.2f%%\nCobertura IC 95%%: %.2f%%\n",
            mae_52_diario, rmse_52_diario, mape_52_diario, cov95_52_diario))

##  Comparación a granularidad diaria: SARIMA[7] vs SARIMA[52]

comparacion_diaria <- merge(
  transform(comparacion, week = as.Date(cut(Date, breaks = "week", start.on.monday = FALSE))),
  pred_52_df,
  by = "week"
)
comparacion_diaria <- comparacion_diaria[order(comparacion_diaria$Date), ]

calc_metricas <- function(real, pred, li, ls) {
  err <- real - pred
  c(
    MAE = mean(abs(err)),
    RMSE = sqrt(mean(err^2)),
    MAPE = mean(abs(err) / real) * 100,
    Cov_95 = mean(real >= li & real <= ls) * 100
  )
}

resumen_modelos <- rbind(
  SARIMA_7  = calc_metricas(comparacion_diaria$Real, comparacion_diaria$Pred,
                            comparacion_diaria$LI_95, comparacion_diaria$LS_95),
  SARIMA_52 = calc_metricas(comparacion_diaria$Real, comparacion_diaria$Pred_52,
                            comparacion_diaria$LI_95_52, comparacion_diaria$LS_95_52)
)

cat("\n--- Comparación a granularidad diaria (mismos días de validación) ---\n")
print(round(resumen_modelos, 2))

##  Comparación a corto plazo (7 días) entre SARIMA[7] y SARIMA[52]
comparacion_7d <- head(comparacion_diaria, 7)

resumen_modelos_7d <- rbind(
  SARIMA_7  = calc_metricas(comparacion_7d$Real, comparacion_7d$Pred,
                            comparacion_7d$LI_95, comparacion_7d$LS_95),
  SARIMA_52 = calc_metricas(comparacion_7d$Real, comparacion_7d$Pred_52,
                            comparacion_7d$LI_95_52, comparacion_7d$LS_95_52)
)

cat("\n--- Comparación a corto plazo (primeros 7 días de validación) ---\n")
print(round(resumen_modelos_7d, 2))
print(comparacion_7d[, c("Date", "Real", "Pred", "Pred_52")])

if (exportar_pdf) pdf("output/TS_10_Comparacion_Diaria_SARIMA7_vs_52.pdf", width = 11, height = 6)
p_cmp_1y <- ggplot(comparacion_diaria, aes(x = Date)) +
  geom_line(aes(y = Real, color = "Real"), linewidth = 0.6) +
  geom_line(aes(y = Pred, color = "SARIMA[7]"), linewidth = 0.7) +
  geom_line(aes(y = Pred_52, color = "SARIMA[52] (media semanal)"), linewidth = 0.8) +
  theme_ts +
  labs(
    title = "Comparación diaria: Real vs SARIMA[7] vs SARIMA[52]",
    x = "Date",
    y = "Unique Visits",
    color = "Serie"
  )
print(p_cmp_1y)

p_cmp_7d <- ggplot(comparacion_7d, aes(x = Date)) +
  geom_line(aes(y = Real, color = "Real"), linewidth = 0.8) +
  geom_line(aes(y = Pred, color = "SARIMA[7]"), linewidth = 0.8) +
  geom_line(aes(y = Pred_52, color = "SARIMA[52] (media semanal)"), linewidth = 0.8) +
  theme_ts +
  labs(
    title = "Comparación diaria a corto plazo (7 días): Real vs SARIMA[7] vs SARIMA[52]",
    x = "Date",
    y = "Unique Visits",
    color = "Serie"
  )
print(p_cmp_7d)
if (exportar_pdf) dev.off()
