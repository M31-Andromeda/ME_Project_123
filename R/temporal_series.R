
paquetes <- c("MASS", "mice", "tidyverse", "corrplot", "ranger", "plotly",
              "gplots", "rstatix", "rcompanion", "car", "forecast", "pROC")
for (p in paquetes) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

# *** Ejecuta preprocessing_temporal_series.R primero para tener df_ts_final
#     en el Global Environment ***
violations <- ts(df_ts_final$cases, start=1, end=105, frequency=2)

# Dibujamos los componentes de la serie
plot(decompose(violations)) 

##-- Ajustamos SARIMA
sarima <- arima(violations,
                         order    = c(1,1,0), 
                         seasonal = list(order = c(1,1,0), 
                                         period = 89), include.mean = FALSE)
res <- residuals(sarima)

plot(res, main = 'sarima')

##-- ACF i PACF
par(mfrow=c(1,2))
acf(res, ylim=c(-1,1), lag.max = 40)
pacf(res, ylim=c(-1,1), lag.max = 40)
