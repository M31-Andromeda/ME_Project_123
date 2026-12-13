# =============================================================================
# PERFILADO DE CLUSTERS (K-Means, k = 5)
# Teoría: 5.1_Profiling.pdf (descriptiva, gráficos, tests, tamaños del efecto,
#         valores-test con catdes, CART y síntesis en fichas por cluster)
# Entrada: data/processed/data_clustering.rds  (generado por R/Clustering.R)
# Salidas: output/Perfilado_*.pdf y output/Perfilado_*.csv
# =============================================================================

paquetes <- c("ggplot2", "dplyr", "tidyr", "FactoMineR", "FSA", "rpart", "rpart.plot")

for (p in paquetes) {
  if (!require(p, character.only = TRUE, quietly = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

SEED <- 123
set.seed(SEED)

df <- readRDS("data/processed/data_clustering.rds")
df$cluster <- factor(df$cluster_id)

# Misma paleta que R/Clustering.R para que los colores coincidan entre figuras
paleta_clusters <- c("#1F4E78", "#2E7D32", "#D95F02", "#7570B3", "#B2182B")
names(paleta_clusters) <- levels(df$cluster)

# =============================================================================
# SECCIÓN 0: VARIABLES ACTIVAS E ILUSTRATIVAS
# =============================================================================
# Activas: las 10 usadas para construir los clusters (R/Clustering.R).
# Los tests sobre ellas son circulares (double dipping): solo sirven como
# ranking descriptivo de cuánto separa cada variable, no como inferencia.
vars_activas <- c(
  "previous_exam_score", "study_hours_per_day", "practice_tests_completed",
  "assignment_completion_rate", "exam_preparation_days", "attendance_percentage",
  "sleep_hours", "time_management_score", "stress_level", "exam_anxiety_level"
)

# Excluidas por el mismo criterio de la Sección 3.5 del informe:
# colineales con una activa (r = 0.95) y derivadas de la nota.
vars_excluidas <- c(
  "previous_gpa", "self_study_hours",                             # colineales
  "questions_correct", "performance_grade", "performance_level",  # derivadas de la nota
  "cluster_id", "cluster"
)

# Ilustrativas: el resto. Sobre ellas los tests sí son inferencia válida.
vars_ilus     <- setdiff(names(df), c(vars_activas, vars_excluidas))
vars_ilus_num <- vars_ilus[sapply(df[vars_ilus], is.numeric)]
vars_ilus_cat <- vars_ilus[!sapply(df[vars_ilus], is.numeric)]

cat("Ilustrativas numéricas:", vars_ilus_num, "\n")
cat("Ilustrativas categóricas:", vars_ilus_cat, "\n")

# =============================================================================
# SECCIÓN 1: TAMAÑO DE LOS CLUSTERS
# =============================================================================
tabla_tamanos <- df %>%
  count(cluster, name = "n") %>%
  mutate(pct = round(100 * n / sum(n), 2))
print(tabla_tamanos)

# =============================================================================
# SECCIÓN 2: DESCRIPTIVA POR CLUSTER
# =============================================================================

# 2.1 Variables continuas: media, sd, mediana, RIC, mínimo y máximo
vars_num <- c(vars_activas, vars_ilus_num)

descr_larga <- df %>%
  select(cluster, all_of(vars_num)) %>%
  mutate(cluster = as.character(cluster))
descr_larga <- bind_rows(descr_larga, mutate(descr_larga, cluster = "Global")) %>%
  pivot_longer(-cluster, names_to = "variable", values_to = "valor")

tabla_descr_num <- descr_larga %>%
  group_by(variable, cluster) %>%
  summarise(
    media   = mean(valor),
    sd      = sd(valor),
    mediana = median(valor),
    q1      = quantile(valor, 0.25),
    q3      = quantile(valor, 0.75),
    min     = min(valor),
    max     = max(valor),
    .groups = "drop"
  ) %>%
  mutate(
    tipo     = ifelse(variable %in% vars_activas, "activa", "ilustrativa"),
    variable = factor(variable, levels = vars_num)
  ) %>%
  arrange(variable, cluster) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

write.csv(tabla_descr_num, "output/Perfilado_descriptiva_numericas.csv", row.names = FALSE)

# Vista compacta "media (sd)" para el informe: activas + exam_score
tabla_medias <- tabla_descr_num %>%
  filter(variable %in% c(vars_activas, "exam_score")) %>%
  mutate(celda = sprintf("%.2f (%.2f)", media, sd)) %>%
  select(variable, cluster, celda) %>%
  pivot_wider(names_from = cluster, values_from = celda)
print(as.data.frame(tabla_medias), row.names = FALSE)
write.csv(tabla_medias, "output/Perfilado_tabla_medias.csv", row.names = FALSE)

# 2.2 Variables categóricas: frecuencias y proporciones por cluster
tabla_descr_cat <- lapply(vars_ilus_cat, function(v) {
  tab      <- table(df$cluster, df[[v]])
  prop_cl  <- prop.table(tab, 1)
  prop_pob <- prop.table(table(df[[v]]))
  data.frame(
    variable      = v,
    cluster       = rep(rownames(tab), times = ncol(tab)),
    categoria     = rep(colnames(tab), each = nrow(tab)),
    n             = as.vector(tab),
    pct_cluster   = round(100 * as.vector(prop_cl), 2),
    pct_global    = round(100 * rep(as.vector(prop_pob), each = nrow(tab)), 2)
  )
}) %>% bind_rows()

write.csv(tabla_descr_cat, "output/Perfilado_descriptiva_categoricas.csv", row.names = FALSE)

# =============================================================================
# SECCIÓN 3: GRÁFICOS DE PERFILADO
# =============================================================================

# 3.1 Boxplots múltiples de las variables activas por cluster
datos_box <- df %>%
  select(cluster, all_of(vars_activas)) %>%
  pivot_longer(-cluster, names_to = "variable", values_to = "valor") %>%
  mutate(variable = factor(variable, levels = vars_activas))

grafico_box_activas <- ggplot(datos_box, aes(x = cluster, y = valor, fill = cluster)) +
  geom_boxplot(outlier.size = 0.3, outlier.alpha = 0.3) +
  facet_wrap(~ variable, scales = "free_y", ncol = 5) +
  scale_fill_manual(values = paleta_clusters) +
  labs(title = "Variables activas por cluster", x = "Cluster", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

ggsave("output/Perfilado_01_Boxplots_Activas.pdf", grafico_box_activas, width = 14, height = 6)

# 3.2 Heatmap de medias estandarizadas (alternativa al radar plot)
# z = (media del cluster - media global) / sd global; 0 = media de la población
vars_heatmap <- c(vars_activas, "exam_score")

zmedias <- df %>%
  mutate(across(all_of(vars_heatmap), ~ as.numeric(scale(.x)))) %>%
  group_by(cluster) %>%
  summarise(across(all_of(vars_heatmap), mean), .groups = "drop") %>%
  pivot_longer(-cluster, names_to = "variable", values_to = "z") %>%
  mutate(
    tipo     = ifelse(variable %in% vars_activas, "Activas", "Ilustrativa"),
    variable = factor(variable, levels = vars_heatmap)
  )

grafico_heatmap <- ggplot(zmedias, aes(x = variable, y = cluster, fill = z)) +
  geom_tile(color = "grey85") +
  geom_text(aes(label = sprintf("%.2f", z)), size = 3.2) +
  facet_grid(~ tipo, scales = "free_x", space = "free_x") +
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                       midpoint = 0, name = "z") +
  scale_y_discrete(limits = rev) +
  labs(title = "Medias estandarizadas por cluster", x = NULL, y = "Cluster") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())

ggsave("output/Perfilado_02_Heatmap_Medias_Z.pdf", grafico_heatmap, width = 11, height = 5)

# 3.3 Nota del examen (ilustrativa) por cluster: violín + boxplot
grafico_nota <- ggplot(df, aes(x = cluster, y = exam_score, fill = cluster)) +
  geom_violin(alpha = 0.6) +
  geom_boxplot(width = 0.15, outlier.size = 0.3, outlier.alpha = 0.3, fill = "white") +
  scale_fill_manual(values = paleta_clusters) +
  labs(title = "Nota del examen por cluster", x = "Cluster", y = "exam_score") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

ggsave("output/Perfilado_03_ExamScore_por_Cluster.pdf", grafico_nota, width = 8, height = 5)

# 3.4 Barras apiladas (proporciones) de las ilustrativas categóricas clave:
#     la respuesta binaria y las dos categóricas candidatas de la Sección 3.5
vars_barras <- c("pass_status", "family_income", "exam_difficulty")

pdf("output/Perfilado_04_Barras_Ilustrativas.pdf", width = 8, height = 5)
for (v in vars_barras) {
  g <- ggplot(df, aes(x = cluster, fill = .data[[v]])) +
    geom_bar(position = "fill") +
    labs(title = paste(v, "por cluster"), x = "Cluster", y = "Proporción", fill = v) +
    theme_minimal(base_size = 11)
  print(g)
}
dev.off()

# =============================================================================
# SECCIÓN 4: TESTS ESTADÍSTICOS Y TAMAÑOS DEL EFECTO
# =============================================================================
# Con n = 99 994 casi todo sale significativo: ordenamos por tamaño del efecto
# (eta2 para ANOVA, epsilon2 para Kruskal-Wallis, V de Cramér para chi-cuadrado).

# 4.1 Continuas: ANOVA, Bartlett (homocedasticidad) y Kruskal-Wallis
tests_num <- lapply(vars_num, function(v) {
  x   <- df[[v]]
  aov_tab <- summary(aov(x ~ df$cluster))[[1]]
  kw  <- kruskal.test(x ~ df$cluster)
  data.frame(
    variable   = v,
    tipo       = ifelse(v %in% vars_activas, "activa", "ilustrativa"),
    F          = aov_tab[1, "F value"],
    p_anova    = aov_tab[1, "Pr(>F)"],
    eta2       = aov_tab[1, "Sum Sq"] / sum(aov_tab[, "Sum Sq"]),
    p_bartlett = bartlett.test(x ~ df$cluster)$p.value,
    H          = unname(kw$statistic),
    p_kw       = kw$p.value,
    eps2       = unname(kw$statistic) / (nrow(df) - 1)
  )
}) %>% bind_rows()

# Corrección por comparaciones múltiples (Holm)
tests_num$p_anova_holm <- p.adjust(tests_num$p_anova, method = "holm")
tests_num$p_kw_holm    <- p.adjust(tests_num$p_kw, method = "holm")
tests_num <- tests_num %>% arrange(tipo, desc(eta2))

print(tests_num %>% mutate(across(c(eta2, eps2), ~ round(.x, 4))) %>%
        select(variable, tipo, F, eta2, H, eps2, p_kw_holm, p_bartlett),
      row.names = FALSE)
write.csv(tests_num, "output/Perfilado_tests_numericas.csv", row.names = FALSE)

# 4.2 Categóricas (ilustrativas): chi-cuadrado y V de Cramér
tests_cat <- lapply(vars_ilus_cat, function(v) {
  tab <- table(df[[v]], df$cluster)
  chi <- chisq.test(tab)
  data.frame(
    variable     = v,
    chi2         = unname(chi$statistic),
    gl           = unname(chi$parameter),
    p_chi2       = chi$p.value,
    min_esperado = min(chi$expected),   # validez: todas las esperadas >= 5
    V_cramer     = unname(sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1))))
  )
}) %>% bind_rows()

tests_cat$p_chi2_holm <- p.adjust(tests_cat$p_chi2, method = "holm")
tests_cat <- tests_cat %>% arrange(desc(V_cramer))

print(tests_cat %>% mutate(V_cramer = round(V_cramer, 4)), row.names = FALSE)
write.csv(tests_cat, "output/Perfilado_tests_categoricas.csv", row.names = FALSE)

# 4.3 exam_score (ilustrativa principal): supuestos y comparaciones por pares
# Normalidad: shapiro.test() solo admite n <= 5000 y hay ~20 000 por cluster,
# así que usamos la alternativa gráfica de la teoría (QQ-plots por cluster).
grafico_qq <- ggplot(df, aes(sample = exam_score)) +
  geom_qq(size = 0.3, alpha = 0.3) +
  geom_qq_line(color = "firebrick") +
  facet_wrap(~ cluster, nrow = 1, labeller = label_both) +
  labs(title = "QQ-plot de exam_score por cluster", x = "Cuantiles teóricos", y = "exam_score") +
  theme_minimal(base_size = 11)

ggsave("output/Perfilado_05_QQ_ExamScore.pdf", grafico_qq, width = 14, height = 4)

print(bartlett.test(exam_score ~ cluster, data = df))

# Post-hoc paramétrico (Tukey) y no paramétrico (Dunn con Holm)
anova_nota <- aov(exam_score ~ cluster, data = df)
tukey_nota <- TukeyHSD(anova_nota)$cluster
print(round(tukey_nota, 4))

dunn_nota <- dunnTest(exam_score ~ cluster, data = df, method = "holm")$res
print(dunn_nota)

posthoc_nota <- data.frame(
  comparacion = rownames(tukey_nota),
  tukey_diff  = tukey_nota[, "diff"],
  tukey_lwr   = tukey_nota[, "lwr"],
  tukey_upr   = tukey_nota[, "upr"],
  tukey_p_adj = tukey_nota[, "p adj"],
  row.names   = NULL
)
write.csv(posthoc_nota, "output/Perfilado_posthoc_exam_score_tukey.csv", row.names = FALSE)
write.csv(dunn_nota, "output/Perfilado_posthoc_exam_score_dunn.csv", row.names = FALSE)

# =============================================================================
# SECCIÓN 5: CARACTERIZACIÓN DE CADA CLUSTER CON VALORES-TEST (catdes)
# =============================================================================
# v-test: compara la media (o frecuencia) del cluster con la global en escala
# N(0, 1). |v| > 2 => la variable caracteriza el cluster. Con n tan grande casi
# todo supera 2, así que lo útil es el orden por |v|.
df_catdes <- df[, c("cluster", vars_activas, vars_ilus)]
cd <- catdes(df_catdes, num.var = 1, proba = 0.05, html.table = FALSE)

# Eta2 global por variable continua y chi-cuadrado global por categórica
print(cd$quanti.var)
print(cd$test.chi2)

catdes_cuanti <- lapply(names(cd$quanti), function(k) {
  q <- as.data.frame(cd$quanti[[k]])
  data.frame(cluster = k, variable = rownames(q),
             tipo = ifelse(rownames(q) %in% vars_activas, "activa", "ilustrativa"),
             q, row.names = NULL, check.names = FALSE)
}) %>% bind_rows()

catdes_categ <- lapply(names(cd$category), function(k) {
  q <- as.data.frame(cd$category[[k]])
  data.frame(cluster = k, categoria = rownames(q), q, row.names = NULL, check.names = FALSE)
}) %>% bind_rows()

# catdes no corrige por comparaciones múltiples a nivel de categoría: solo damos
# por características las categorías de variables cuyo chi-cuadrado global es
# significativo tras Holm (Sección 4.2). Las demás con |v| ~ 2 son falsos positivos.
# Nota: v.test = Inf / -Inf significa p-valor por debajo de la precisión numérica.
vars_cat_signif <- tests_cat$variable[tests_cat$p_chi2_holm < 0.05]
catdes_categ$variable_global_signif <- sub("=.*", "", catdes_categ$categoria) %in% vars_cat_signif

write.csv(catdes_cuanti, "output/Perfilado_catdes_cuantitativas.csv", row.names = FALSE)
write.csv(catdes_categ, "output/Perfilado_catdes_categorias.csv", row.names = FALSE)

# =============================================================================
# SECCIÓN 6: CART PARA ORDENAR LA IMPORTANCIA DE LAS VARIABLES
# =============================================================================
# El cluster es la respuesta y el resto de variables los predictores.
set.seed(SEED)
arbol <- rpart(cluster ~ ., data = df_catdes, method = "class")

print(arbol)    # reglas con los umbrales exactos de cada corte
printcp(arbol)  # xerror: error relativo por validación cruzada (10 folds)

importancia <- data.frame(
  variable    = names(arbol$variable.importance),
  importancia = round(arbol$variable.importance, 2),
  pct         = round(100 * arbol$variable.importance / sum(arbol$variable.importance), 2),
  tipo        = ifelse(names(arbol$variable.importance) %in% vars_activas, "activa", "ilustrativa"),
  row.names   = NULL
)
print(importancia, row.names = FALSE)
write.csv(importancia, "output/Perfilado_importancia_CART.csv", row.names = FALSE)

pdf("output/Perfilado_06_Arbol_CART.pdf", width = 12, height = 7)
rpart.plot(arbol, extra = 104, box.palette = as.list(paleta_clusters), main = "CART: cluster ~ variables")
dev.off()

# =============================================================================
# SECCIÓN 7: SÍNTESIS, UNA FICHA POR CLUSTER
# =============================================================================
# Tamaño, 3-5 rasgos activos con mayor |v| y lo que se observa en las
# ilustrativas (nota, aprobado y categorías sobrerrepresentadas).
fichas <- lapply(levels(df$cluster), function(k) {
  q  <- catdes_cuanti[catdes_cuanti$cluster == k, ]
  qa <- q[q$tipo == "activa", ]
  qa <- head(qa[order(-abs(qa$v.test)), ], 5)

  ca <- catdes_categ[catdes_categ$cluster == k & catdes_categ$v.test > 2 &
                       catdes_categ$variable_global_signif, ]
  ca <- head(ca[order(-ca$v.test), ], 3)

  sub <- df[df$cluster == k, ]
  data.frame(
    cluster          = k,
    n                = nrow(sub),
    pct              = round(100 * nrow(sub) / nrow(df), 2),
    rasgos_activos   = paste0(qa$variable, ifelse(qa$v.test > 0, " (+)", " (-)"), collapse = ", "),
    media_exam_score = round(mean(sub$exam_score), 2),
    pct_aprobados    = round(100 * mean(sub$pass_status == "Pass"), 2),
    categorias_sobrerrepresentadas = paste(ca$categoria, collapse = ", ")
  )
}) %>% bind_rows()

print(fichas, row.names = FALSE)
write.csv(fichas, "output/Perfilado_fichas_clusters.csv", row.names = FALSE)
