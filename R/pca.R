# PCA de las variables numéricas
# Seguimos los mismos pasos que en los ejemplos de clase (vinos y heptatlón)

library(ggplot2)
library(FactoMineR)
library(factoextra)

# Cargamos los datos ya preprocesados
df_final <- readRDS("data/processed/cleaned.rds")

# Echamos un vistazo rápido a los datos
summary(df_final)

# Nos quedamos solo con las variables numéricas
numeric_data <- df_final[, sapply(df_final, is.numeric)]

# Quitamos la nota del examen para que no participe en el PCA.
# Más adelante la añadimos como variable suplementaria para ver cómo se relaciona
# con las componentes (igual que la puntuación total en el ejemplo del heptatlón)
score <- which(colnames(numeric_data) == "exam_score")
pca_data <- numeric_data[, -score]

# Correlaciones entre las variables
round(cor(pca_data), 2)


# Escalamos las variables, porque cada una está en una unidad distinta
# (horas, porcentajes, notas sobre 100, escalas de 1 a 10...)
pca_data_scaled <- scale(pca_data)

# Hacemos el PCA
pca_result <- prcomp(pca_data_scaled)

# Comprobamos que prcomp da lo mismo que calcular los valores y vectores propios a mano
pca_result$sdev
sqrt(eigen(cov(pca_data_scaled))$values)

# El signo de los vectores puede salir cambiado, eso no importa
pca_result$rotation[, 1]
eigen(cov(pca_data_scaled))$vec[, 1]


# Screeplot: cuánta varianza explica cada componente
plot(pca_result)
plot(pca_result, type = 'l')
fviz_screeplot(pca_result, addlabels = TRUE, ylim = c(0, 20)) +
  ggtitle("Scree Plot: Variance Explained by Each Component") +
  xlab("Principal Component") +
  ylab("Percentage of Variance Explained")

# Varianza explicada y acumulada de cada componente
summary(pca_result)

# Valores propios. Como las variables están escaladas, para el criterio de Kaiser
# miramos cuáles son mayores que 1
pca_result$sdev^2

# Nos quedamos con 5 componentes (por el codo del screeplot)
n_comp <- 5


# Mapa de los individuos (cada punto es un estudiante)
fviz_pca_ind(pca_result,
             repel = TRUE,
             geom = c("point"),
             col.ind = "red",
             title = "Individuals") +
  theme_minimal()

# Mapa de las variables (círculo de correlaciones)
fviz_pca_var(pca_result,
             repel = TRUE,
             col.var = "blue",
             title = "Variables") +
  theme_minimal()

# Biplot con las dos primeras componentes: estudiantes y variables juntos
fviz_pca_biplot(pca_result,
                repel = TRUE,
                geom = c("point"),
                col.var = "blue",
                col.ind = "red",
                alpha.ind = 0.4,
                title = "PCA Biplot") +
  theme_minimal()

# El mismo biplot pero con la primera y la tercera componente
fviz_pca_biplot(pca_result,
                axes = c(1, 3),
                repel = TRUE,
                geom = c("point"),
                col.var = "blue",
                col.ind = "red",
                alpha.ind = 0.4,
                title = "PCA Biplot (Axes 1 and 3)") +
  theme_minimal()

# Variables coloreadas según cuánto aportan a las componentes
fviz_pca_var(pca_result, col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             title = "Contribution of Variables to PCA Components") +
  theme_minimal()


# Loadings: el peso de cada variable en cada componente.
# Es lo que usamos para interpretar qué representa cada una
round(pca_result$rotation[, 1:n_comp], 3)

# Valores de cada estudiante en las componentes nuevas
head(pca_result$x)

# Correlación de cada variable original con cada componente
round(cor(pca_data, pca_result$x[, 1:n_comp]), 3)

# Las componentes no están correlacionadas entre ellas (todo 0 fuera de la diagonal)
round(cor(pca_result$x[, 1:n_comp]), 3)

# ¿La primera componente va de la mano con la nota del examen?
pc1.scores <- pca_result$x[, 1]
plot(df_final$exam_score, pc1.scores)
cor(df_final$exam_score, pc1.scores)


# Variables suplementarias: no se usan para construir las componentes,
# solo se proyectan después para ver cómo encajan.
# exam_score es numérica y pass_status es categórica
sup_data <- data.frame(pca_data,
                       exam_score  = df_final$exam_score,
                       pass_status = df_final$pass_status)

result <- PCA(sup_data,
              quanti.sup = which(colnames(sup_data) == "exam_score"),
              quali.sup  = which(colnames(sup_data) == "pass_status"),
              graph = FALSE)

# Dónde quedan la nota y los grupos de aprobado/suspendido en las componentes
result$quanti.sup$coord
result$quali.sup$coord

# Ojo: FactoMineR puede dar algún eje al revés que prcomp.
# Se interpreta igual, solo está girado
fviz_pca_var(result, repel = TRUE, title = "Variables + exam_score (suplementaria)") +
  theme_minimal()

fviz_pca_ind(result, geom = c("point"), title = "Individuals + pass_status (suplementaria)") +
  theme_minimal()
