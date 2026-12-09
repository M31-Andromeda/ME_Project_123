paquetes <- c("MASS", "mice", "tidyverse", "corrplot", "ranger", "plotly",
              "gplots", "rstatix", "rcompanion", "car", "forecast", "pROC",
              "ggplot2")
for (p in paquetes) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

df <- read.csv("data/raw/honor_code_violations.csv")

exportar_pdf <- FALSE

summary(df)

df_weekly <- aggregate(
  list(cases = df$date),
  by = list(week = as.Date(cut(as.Date(df$date), breaks = "week"))),
  FUN = length
)
# Eliminamos la primera y última semana al estar incompletas
df_weekly <- df_weekly[2:(nrow(df_weekly) - 1), ]

summary(df_weekly)

ggplot(df_weekly, aes(x = week, y = cases)) +
  geom_col(fill = "skyblue", color = "black") +
  theme_minimal() +
  labs(
    title = "Weekly Cheating Cases (2025-2026)",
    x = "Week",
    y = "Number of Cases"
  )

violations <- ts(df_weekly$cases, start=1, frequency=13)

# Dibujamos los componentes de la serie
plot(decompose(violations)) 

# Dibujamos un boxplot en periodos de 10 muestras para comprobar si la variancia es constante
periodos <- ceiling(seq_along(df_weekly$cases) / 10)

medias <- tapply(df_weekly$cases, periodos, mean)
varianzas <- tapply(df_weekly$cases, periodos, var)
plot(medias, varianzas,
     xlab = "Media", ylab = "Varianza",
     main = "Varianza vs Media de df_weekly",
     pch = 19)

boxplot(df_weekly$cases ~ periodos,
        xlab = "Periodo (10 muestras)", ylab = "cases",
        main = "Casos en periodos de 10 muestras")

##-- ACF y PACF para comprobar la estacionariedad de la serie temporal
par(mfrow=c(1,2))
acf(violations, ylim=c(-1,1), lag.max = 40)
pacf(violations, ylim=c(-1,1), lag.max = 40)

##-- División en conjunto de ajuste (entrenamiento) y validación (últimas 23 semanas)
n_val <- 23
n_total <- nrow(df_weekly)
df_train <- df_weekly[1:(n_total - n_val), ]
df_val <- df_weekly[(n_total - n_val + 1):n_total, ]

##-- Transformación a serie estacionaria
train <- ts(df_train$cases, start=1, frequency=13)

# Estacionalidad
par(mfrow=c(1,2))
acf(train, ylim=c(-1,1), lag.max = 40)
pacf(train, ylim=c(-1,1), lag.max = 40)

##-- Diferenciaciones (lag 9, luego lag 4, luego lag 1)
train_d9 <- diff(train, lag = 9)
par(mfrow=c(1,2))
acf(train_d9, ylim=c(-1,1), lag.max = 40, main = "ACF diff lag 9")
pacf(train_d9, ylim=c(-1,1), lag.max = 40, main = "PACF diff lag 9")

train_d9_4 <- diff(train_d9, lag = 4)
par(mfrow=c(1,2))
acf(train_d9_4, ylim=c(-1,1), lag.max = 40, main = "ACF diff lag 9 y 4")
pacf(train_d9_4, ylim=c(-1,1), lag.max = 40, main = "PACF diff lag 9 y 4")

train_d9_4_1 <- diff(train_d9_4, lag = 1)
par(mfrow=c(1,2))
acf(train_d9_4_1, ylim=c(-1,1), lag.max = 40, main = "ACF diff lag 9, 4 y 1")
pacf(train_d9_4_1, ylim=c(-1,1), lag.max = 40, main = "PACF diff lag 9, 4 y 1")

