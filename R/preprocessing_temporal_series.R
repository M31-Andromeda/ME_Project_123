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

summary(df_weekly)

ggplot(df_weekly, aes(x = week, y = cases)) +
  geom_col(fill = "skyblue", color = "black") +
  theme_minimal() +
  labs(
    title = "Weekly Cheating Cases (2025-2026)",
    x = "Week",
    y = "Number of Cases"
  )

violations <- ts(df_weekly$cases, start=1, end=105, frequency=2)

# Dibujamos los componentes de la serie
plot(decompose(violations)) 

# Dibujamos un boxplot en periodos de 10 muestras para comprobar si la variancia es constante
periodos <- ceiling(seq_along(df_weekly$cases) / 10)
boxplot(df_weekly$cases ~ periodos,
        xlab = "Periodo (10 muestras)", ylab = "cases",
        main = "Casos en periodos de 10 muestras")

##-- ACF y PACF de la serie temporal
par(mfrow=c(1,2))
acf(violations, ylim=c(-1,1), lagmax = 40)
pacf(violations, ylim=c(-1,1), lagmax = 40)