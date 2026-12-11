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
# con las componentes (igual que la puntuación total en el ejemplo del heptatlón).
# También quitamos questions_correct, que es prácticamente la propia nota
# (r = 0.975, ver sección 3.2 del informe), y la tratamos igual que la nota
score <- which(colnames(numeric_data) %in% c("exam_score", "questions_correct"))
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
# exam_score y questions_correct son numéricas y pass_status es categórica
sup_data <- data.frame(pca_data,
                       exam_score        = df_final$exam_score,
                       questions_correct = df_final$questions_correct,
                       pass_status       = df_final$pass_status)

result <- PCA(sup_data,
              quanti.sup = which(colnames(sup_data) %in% c("exam_score", "questions_correct")),
              quali.sup  = which(colnames(sup_data) == "pass_status"),
              graph = FALSE)

# Dónde quedan la nota, las preguntas acertadas y los grupos de aprobado/suspendido
result$quanti.sup$coord
result$quali.sup$coord

# Ojo: FactoMineR puede dar algún eje al revés que prcomp.
# Se interpreta igual, solo está girado
fviz_pca_var(result, repel = TRUE, title = "Variables + suplementarias") +
  theme_minimal()

fviz_pca_ind(result, geom = c("point"), title = "Individuals + pass_status (suplementaria)") +
  theme_minimal()


# Gráficos del informe
# Son los mismos gráficos de arriba pero con los nombres en castellano, colores
# y las elipses de aprobados y suspendidos, para que se lean mejor en el informe.
# Se guardan en la carpeta output/

if (!dir.exists("output")) dir.create("output")

# Nombres de las variables en castellano
nombres <- c(age = "edad", previous_exam_score = "nota previa", previous_gpa = "GPA previo",
             attendance_percentage = "asistencia", assignment_completion_rate = "tareas entregadas",
             study_hours_per_day = "horas de estudio", self_study_hours = "estudio autónomo",
             online_learning_hours = "horas online", practice_tests_completed = "exámenes de práctica",
             sleep_hours = "horas de sueño", daily_screen_time = "horas de pantalla",
             physical_activity_hours = "actividad física", stress_level = "estrés",
             online_course_hours = "cursos online", exam_preparation_days = "días de preparación",
             questions_attempted = "preguntas intentadas", time_management_score = "gestión del tiempo",
             exam_anxiety_level = "ansiedad")

datos_informe <- pca_data
colnames(datos_informe) <- nombres[colnames(pca_data)]
datos_informe$`NOTA DEL EXAMEN` <- df_final$exam_score
datos_informe$aprobado <- factor(ifelse(df_final$pass_status == "Pass", "Aprueba", "Suspende"),
                                 levels = c("Suspende", "Aprueba"))

res_informe <- PCA(datos_informe,
                   quanti.sup = which(colnames(datos_informe) == "NOTA DEL EXAMEN"),
                   quali.sup  = which(colnames(datos_informe) == "aprobado"),
                   graph = FALSE)

varianza <- format(round(res_informe$eig[, 2], 1), decimal.mark = ",")
eje1 <- paste0("PC1 · esfuerzo de estudio (", varianza[1], " %)")
eje2 <- paste0("PC2 · historial académico (", varianza[2], " %)")
tema <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))

# Figura 6.1 del informe. Screeplot con las componentes que nos quedamos
fig1 <- fviz_screeplot(res_informe, addlabels = TRUE, ncp = 10, ylim = c(0, 16),
                       barfill = "#2b6cb0", barcolor = "#2b6cb0", linecolor = "#1a202c") +
  geom_vline(xintercept = n_comp + 0.5, linetype = "dashed", colour = "#c53030", linewidth = 0.8) +
  annotate("text", x = n_comp + 0.6, y = 14.5, label = "Nos quedamos con estas 5",
           hjust = 0, colour = "#c53030", size = 4.5) +
  labs(title = "Cuánta información recoge cada componente",
       x = "Componente principal", y = "% de la varianza total") + tema
ggsave("output/pca_fig1_screeplot.png", fig1, width = 8, height = 4.8, dpi = 200, bg = "white")

# Figura 6.2 del informe. Mapa de variables con la nota como suplementaria (flecha roja)
fig2 <- fviz_pca_var(res_informe, col.var = "contrib",
                     gradient.cols = c("#90cdf4", "#ecc94b", "#2b6cb0"),
                     col.quanti.sup = "#c53030", repel = TRUE, labelsize = 4) +
  labs(title = "Mapa de las variables y de la nota del examen (en rojo)",
       colour = "Aporte (%)", x = eje1, y = eje2) + tema
ggsave("output/pca_fig2_variables.png", fig2, width = 8.5, height = 7.5, dpi = 200, bg = "white")

# Figura 6.3 del informe. Mapa factorial de los estudiantes según si aprueban o suspenden
fig3 <- fviz_pca_biplot(res_informe, geom.ind = "point", habillage = "aprobado",
                        addEllipses = TRUE, ellipse.level = 0.95,
                        alpha.ind = 0.07, pointsize = 0.8,
                        select.var = list(contrib = 8), col.var = "#1a202c",
                        labelsize = 4, repel = TRUE, invisible = "quali") +
  scale_colour_manual(values = c(Suspende = "#c53030", Aprueba = "#2b6cb0")) +
  scale_fill_manual(values = c(Suspende = "#c53030", Aprueba = "#2b6cb0")) +
  labs(title = "Mapa factorial de los estudiantes", x = eje1, y = eje2,
       colour = NULL, fill = NULL, shape = NULL) + tema
ggsave("output/pca_fig3_biplot.png", fig3, width = 8.5, height = 6.8, dpi = 200, bg = "white")
