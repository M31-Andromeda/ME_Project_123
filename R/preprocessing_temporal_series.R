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

exportar_pdf <- FALSE

summary(df)

ggplot(df, aes(x = Date, y = Unique.Visits)) +
  geom_line(color = "steelblue") +
  theme_minimal() +
  labs(
    title = "Daily Unique Website Visits (2014-2020)",
    x = "Date",
    y = "Unique Visits"
  )

visitors <- ts(df$Unique.Visits, start = 1, frequency = 7)

# Hacemos un primer análisis para ver que la serie tenga un comportamiento
# interesante para la práctica
##  Dibujamos los componentes de la serie
plot(decompose(visitors))

##  Dibujamos varianza vs media y un boxplot en periodos de 90 muestras (~1 trimestre)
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

##  ACF y PACF para comprobar la estacionariedad de la serie temporal
par(mfrow = c(1, 2))
acf(visitors, ylim = c(-1, 1), lag.max = 40)
pacf(visitors, ylim = c(-1, 1), lag.max = 40)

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

##  Ajuste del modelo SARIMA(0,1,2)(1,1,1)[7] sobre bctrain
sarima <- arima(
  bctrain,
  order    = c(0, 1, 2),
  seasonal = list(order = c(1, 1, 1), period = 7)
)
print(sarima)

res <- residuals(sarima)
plot(res, main = "Residuos SARIMA(0,1,2)(1,1,1)[7]")

par(mfrow = c(1, 2))
acf(res, ylim = c(-1, 1), lag.max = 40, main = "ACF residuos SARIMA")
pacf(res, ylim = c(-1, 1), lag.max = 40, main = "PACF residuos SARIMA")

