paquetes <- c(
  "tidyverse", "corrplot", "cluster", "factoextra", "hopkins",
  "mclust", "rcompanion", "clusterCrit", "StatMatch", "clValid", "ggplot2"
)

for (p in paquetes) {
  if (!require(p, character.only = TRUE, quietly = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

SEED  <- 123
K_OPT <- 5
set.seed(SEED)

df_final <- readRDS("data/processed/cleaned.rds")

vars_num <- c(
  "previous_exam_score", "study_hours_per_day", "practice_tests_completed",
  "assignment_completion_rate", "exam_preparation_days", "attendance_percentage",
  "sleep_hours", "time_management_score", "stress_level", "exam_anxiety_level"
)

vars_cat <- c("family_income", "exam_difficulty")
glimpse(df_final[, c(vars_num, vars_cat)])
stopifnot(sum(is.na(df_final[, c(vars_num, vars_cat)])) == 0)

# =============================================================================
# SECCIÓN 1: PREPARACIÓN DE VARIABLES, ESCALADO Y DIAGNÓSTICO PREVIO
# =============================================================================

# 1.1 Selección de variables activas y estandarización Z
X_num        <- df_final[, vars_num]
X_scaled_mat <- scale(X_num, center = TRUE, scale = TRUE)
X_scaled     <- as.data.frame(X_scaled_mat)
tss_orig     <- sum(scale(X_scaled, scale = FALSE)^2)

parametros_escalado <- data.frame(
  variable   = vars_num,
  media_orig = round(attr(X_scaled_mat, "scaled:center"), 4),
  sd_orig    = round(attr(X_scaled_mat, "scaled:scale"), 4),
  media_z    = round(colMeans(X_scaled), 6),
  sd_z       = round(apply(X_scaled, 2, sd), 6),
  row.names  = NULL
)

stopifnot(max(abs(colMeans(X_scaled))) < 1e-12)
stopifnot(max(abs(apply(X_scaled, 2, sd) - 1)) < 1e-12)
print(parametros_escalado, row.names = FALSE)


# 1.2 valores atípicos (outliers) y multicolinealidad

extremas_por_fila <- rowSums(abs(X_scaled) > 3)

auditoria_outliers <- data.frame(
  variable     = vars_num,
  min_z        = round(apply(X_scaled, 2, min), 2),
  max_z        = round(apply(X_scaled, 2, max), 2),
  pct_mayor_3z = round(colMeans(abs(X_scaled) > 3) * 100, 3),
  pct_mayor_4z = round(colMeans(abs(X_scaled) > 4) * 100, 3),
  row.names    = NULL
)
print(auditoria_outliers, row.names = FALSE)

resumen_outliers_global <- data.frame(
  filas_totales          = nrow(X_scaled),
  pct_filas_con_extremos = round(mean(extremas_por_fila > 0) * 100, 2)
)
print(resumen_outliers_global, row.names = FALSE)

cor_mat   <- cor(X_scaled)
idx_pares <- which(upper.tri(cor_mat) & abs(cor_mat) >= 0.40, arr.ind = TRUE)

pares_cor <- data.frame(
  var_1 = rownames(cor_mat)[idx_pares[, 1]],
  var_2 = colnames(cor_mat)[idx_pares[, 2]],
  r     = round(cor_mat[idx_pares], 4)
)
pares_cor <- pares_cor[order(-abs(pares_cor$r)), ]
print(pares_cor, row.names = FALSE)


# 2. Graficar

mat <- cor_mat
mat[upper.tri(mat, diag = TRUE)] <- NA
df <- na.omit(as.data.frame(as.table(mat)))

grafico_cor <- ggplot(df, aes(x = Var2, y = Var1, fill = Freq)) +
  geom_tile(color = "grey85") +
  geom_text(aes(label = sprintf("%.2f", Freq)), size = 3.2) +
  scale_fill_gradient2(
    low = "#B2182B", mid = "white", high = "#2166AC",
    midpoint = 0, limits = c(-1, 1), name = "Correlación"
  ) +
  scale_y_discrete(limits = rev) +
  coord_fixed() +
  labs(title = "Matriz de Correlaciones (Variables Activas)") +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title  = element_blank(),
    panel.grid  = element_blank()
  )

ggsave(
  filename = "output/matriz_correlaciones.pdf",
  plot     = grafico_cor,
  width    = 9,
  height   = 7
)
# 1.3 Test de tendencia de clustering: Estadístico de Hopkins

# Evaluamos 5 repeticiones sobre X_scaled usando m = 500 puntos aleatorios
# por iteración (evita saturar RAM en N = 100.000 y mide estabilidad)
set.seed(SEED)
hopkins_vals <- replicate(5, hopkins::hopkins(X_scaled, m = 500))

resumen_hopkins <- data.frame(
  iteraciones = 5,
  m_puntos    = 500,
  media_H     = round(mean(hopkins_vals), 4),
  sd_H        = round(sd(hopkins_vals), 4),
  diagnostico = ifelse(mean(hopkins_vals) > 0.75, "Fuerte tendencia al agrupamiento", "Tendencia baja/nula")
)
print(resumen_hopkins, row.names = FALSE)

# =============================================================================
# SECCIÓN 2: DETERMINACIÓN DEL NÚMERO ÓPTIMO DE CLUSTERS (k)
# =============================================================================

# 2.1 Método del Codo (WCSS y varianza explicada para k = 1..10)
set.seed(SEED)
k_rango      <- 1:10
modelos_codo <- vector("list", length(k_rango))

for (k in k_rango) {
  modelos_codo[[k]] <- kmeans(X_scaled, centers = k, nstart = 25, iter.max = 50)
}

tabla_codo <- data.frame(
  k                 = k_rango,
  WCSS              = round(sapply(modelos_codo, `[[`, "tot.withinss"), 2),
  var_explicada_pct = round((sapply(modelos_codo, `[[`, "betweenss") / sapply(modelos_codo, `[[`, "totss")) * 100, 2)
)
tabla_codo$reduccion_WCSS_pct <- c(
  NA,
  round(-diff(tabla_codo$WCSS) / tabla_codo$WCSS[-nrow(tabla_codo)] * 100, 2)
)
print(tabla_codo, row.names = FALSE)

#grafico
grafico_codo <- ggplot(tabla_codo, aes(x = k, y = WCSS)) +
  geom_line(color = "#1F4E78", linewidth = 1) +
  geom_point(color = "#1F4E78", size = 3) +
  scale_x_continuous(breaks = k_rango) +
  scale_y_continuous(
    labels = function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE)
  ) +
  labs(
    title = "Método del Codo (N = 99.994)",
    x     = "Número de Clusters (k)",
    y     = "Inercia Intra-Cluster (WCSS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

print(grafico_codo)

ggsave(
  filename = "output/metodo_codo_clustering_k.pdf",
  plot     = grafico_codo,
  width    = 8,
  height   = 5
)

# 2.2 Análisis de Silueta sobre 5 submuestras fijas de N = 5.000
set.seed(SEED)
k_eval            <- 2:10
lista_submuestras <- replicate(5, sample(seq_len(nrow(X_scaled)), size = 5000), simplify = FALSE)
dists_val         <- lapply(lista_submuestras, function(idx) dist(X_scaled[idx, ], method = "euclidean"))
tabla_silueta     <- data.frame(k = k_eval, silueta_media = NA_real_, silueta_sd = NA_real_)

for (pos in seq_along(k_eval)) {
  k     <- k_eval[pos]
  asig  <- modelos_codo[[k]]$cluster
  s_sub <- numeric(length(lista_submuestras))
  
  for (i in seq_along(lista_submuestras)) {
    idx      <- lista_submuestras[[i]]
    s_sub[i] <- mean(cluster::silhouette(asig[idx], dists_val[[i]])[, "sil_width"])
  }
  
  tabla_silueta$silueta_media[pos] <- round(mean(s_sub), 4)
  tabla_silueta$silueta_sd[pos]    <- round(sd(s_sub), 4)
}
print(tabla_silueta, row.names = FALSE)

k_opt_sil <- tabla_silueta$k[which.max(tabla_silueta$silueta_media)]

#grafico
grafico_silueta <- ggplot(tabla_silueta, aes(x = k, y = silueta_media)) +
  geom_line(color = "#1F4E78", linewidth = 1) +
  geom_point(color = "#1F4E78", size = 3) +
  geom_vline(xintercept = k_opt_sil, linetype = "dashed", color = "#B2182B", linewidth = 0.8) +
  scale_x_continuous(breaks = k_eval) +
  scale_y_continuous(
    limits = c(0, max(tabla_silueta$silueta_media) * 1.15),
    labels = function(x) format(x, decimal.mark = ",", scientific = FALSE)
  ) +
  labs(
    title = "Índice de Silueta por Número de Clusters",
    x     = "Número de Clusters (k)",
    y     = "Ancho Medio de Silueta"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

print(grafico_silueta)

ggsave(
  filename = "output/indice_silueta_clustering_k.pdf",
  plot     = grafico_silueta,
  width    = 8,
  height   = 5
)
# 2.3 Estadístico Gap (B = 50 simulaciones Monte Carlo)
set.seed(SEED)
idx_gap <- sample(seq_len(nrow(X_scaled)), size = 5000, replace = FALSE)
X_gap   <- X_scaled[idx_gap, ]

gap_stat <- cluster::clusGap(
  x        = X_gap,
  FUN      = kmeans,
  nstart   = 10,
  iter.max = 50,
  K.max    = 10,
  B        = 50,
  verbose  = FALSE
)

tabla_gap <- as.data.frame(gap_stat$Tab)
tabla_gap$k <- 1:10
tabla_gap <- tabla_gap[, c("k", "logW", "E.logW", "gap", "SE.sim")]
tabla_gap[, 2:5] <- round(tabla_gap[, 2:5], 4)
print(tabla_gap, row.names = FALSE)

k_opt_gap <- cluster::maxSE(gap_stat$Tab[, "gap"], gap_stat$Tab[, "SE.sim"], method = "firstSEmax", SE.factor = 1)

grafico_gap <- ggplot(tabla_gap, aes(x = k, y = gap)) +
  geom_line(color = "#1F4E78", linewidth = 1) +
  geom_errorbar(aes(ymin = gap - SE.sim, ymax = gap + SE.sim), width = 0.2, color = "#1F4E78", linewidth = 0.6) +
  geom_point(color = "#1F4E78", size = 3) +
  geom_vline(xintercept = k_opt_gap, linetype = "dashed", color = "#B2182B", linewidth = 0.8) +
  scale_x_continuous(breaks = tabla_gap$k) +
  scale_y_continuous(
    labels = function(x) format(x, decimal.mark = ",", scientific = FALSE)
  ) +
  labs(
    title = "Estadístico Gap (B = 50)",
    x     = "Número de Clusters (k)",
    y     = "Gap(k)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

print(grafico_gap)

ggsave(
  filename = "output/estadistico_gap.pdf",
  plot     = grafico_gap,
  width    = 8,
  height   = 5
)

#Decision final k=5 

# =============================================================================
# SECCIÓN 3: ENTRENAMIENTO DE MODELOS CANDIDATOS ESCALABLES
# =============================================================================
modelos_candidatos <- list()

# 3.1 Modelo 1: K-Means Estándar (Hartigan-Wong)
set.seed(SEED)
t_ini       <- Sys.time()
km_estandar <- kmeans(X_scaled, centers = K_OPT, iter.max = 100, nstart = 30, algorithm = "Hartigan-Wong")
t_fin       <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)

modelos_candidatos$kmeans_estandar <- list(
  nombre      = "1. K-Means Estándar",
  codigo      = "M1_KM",
  cluster     = km_estandar$cluster,
  centros_z   = km_estandar$centers,
  wcss        = km_estandar$tot.withinss,
  var_exp_pct = round((km_estandar$betweenss / km_estandar$totss) * 100, 2),
  tiempo_seg  = t_fin
)

resumen_m1 <- data.frame(
  cluster   = 1:K_OPT,
  n_obs     = as.numeric(table(km_estandar$cluster)),
  pct_total = round(as.numeric(prop.table(table(km_estandar$cluster))) * 100, 2),
  within_ss = round(km_estandar$withinss, 2)
)
print(resumen_m1, row.names = FALSE)

# 3.2 Modelo 2 y 2b: PCA + K-Means (5 PCs Kaiser vs. 7 PCs 85% varianza)
pca_res     <- prcomp(X_scaled, center = FALSE, scale. = FALSE)
autovalores <- pca_res$sdev^2
var_pct     <- (autovalores / sum(autovalores)) * 100

tabla_pca <- data.frame(
  componente   = paste0("PC", seq_along(autovalores)),
  autovalor    = round(autovalores, 4),
  var_pct      = round(var_pct, 2),
  var_acum_pct = round(cumsum(var_pct), 2)
)
print(tabla_pca, row.names = FALSE)

for (n_pc in c(sum(autovalores > 1), 7)) {
  set.seed(SEED)
  t_ini  <- Sys.time()
  km_p   <- kmeans(pca_res$x[, 1:n_pc, drop = FALSE], centers = K_OPT, iter.max = 100, nstart = 30)
  t_fin  <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)
  wcss_p <- clusterCrit::intCriteria(X_scaled_mat, as.integer(km_p$cluster), "Trace_W")$trace_w
  
  clave <- if (n_pc == 5) "pca_kmeans_5pc" else "pca_kmeans_7pc"
  etiq  <- if (n_pc == 5) "2. PCA (5 PCs) + K-Means" else "2b. PCA (7 PCs) + K-Means"
  cod   <- if (n_pc == 5) "M2_PCA5" else "M2b_PCA7"
  
  modelos_candidatos[[clave]] <- list(
    nombre      = etiq,
    codigo      = cod,
    cluster     = km_p$cluster,
    wcss        = wcss_p,
    var_exp_pct = round((1 - wcss_p / tss_orig) * 100, 2),
    tiempo_seg  = t_fin
  )
}

# 3.3 Modelo 3: Enfoque Híbrido (100 Micro-clusters K-Means + Jerárquico de Ward)
set.seed(SEED)
t_ini        <- Sys.time()
km_micro     <- kmeans(X_scaled, centers = 100, iter.max = 100, nstart = 10)
dist_centros <- dist(km_micro$centers, method = "euclidean")
hc_ward      <- hclust(dist_centros, method = "ward.D2")
cluster_m3   <- as.integer(cutree(hc_ward, k = K_OPT)[km_micro$cluster])
t_fin        <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)

cor_cofen <- round(cor(cophenetic(hc_ward), dist_centros), 4)
wcss_m3   <- clusterCrit::intCriteria(X_scaled_mat, cluster_m3, "Trace_W")$trace_w

modelos_candidatos$hibrido_ward <- list(
  nombre      = "3. Híbrido (K-Means 100 + Ward)",
  codigo      = "M3_Ward",
  cluster     = cluster_m3,
  cor_cofen   = cor_cofen,
  wcss        = wcss_m3,
  var_exp_pct = round((1 - wcss_m3 / tss_orig) * 100, 2),
  tiempo_seg  = t_fin
)

#grafico
grafico_dend <- fviz_dend(
  hc_ward,
  k                 = K_OPT,
  show_labels       = FALSE,
  palette           = c("#1F4E78", "#2E7D32", "#D95F02", "#7570B3", "#B2182B"),
  color_labels_by_k = FALSE,
  rect              = TRUE,
  rect_border       = "grey65",
  rect_fill         = TRUE,
  lwd               = 0.6,
  main              = "Dendrograma de Ward sobre 100 Micro-Clusters",
  xlab              = "",
  ylab              = "Altura (Distancia de Ward)",
  ggtheme           = theme_minimal(base_size = 12)
) +
  theme(
    plot.title         = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    axis.text.x        = element_blank()
  )

print(grafico_dend)

ggsave(
  filename = "output/dendrograma_ward_clustering.pdf",
  plot     = grafico_dend,
  width    = 9,
  height   = 5.5
)

# 3.4a Modelo 4A: CLARA Numérico (10 variables)
set.seed(SEED)
t_ini     <- Sys.time()
clara_num <- cluster::clara(X_scaled, k = K_OPT, metric = "euclidean", samples = 30, sampsize = 1000, pamLike = TRUE)
t_fin     <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)
wcss_m4a  <- clusterCrit::intCriteria(X_scaled_mat, as.integer(clara_num$clustering), "Trace_W")$trace_w

modelos_candidatos$clara_numerico <- list(
  nombre      = "4a. CLARA Numérico (10 vars)",
  codigo      = "M4a_CLARA",
  cluster     = clara_num$clustering,
  wcss        = wcss_m4a,
  var_exp_pct = round((1 - wcss_m4a / tss_orig) * 100, 2),
  tiempo_seg  = t_fin
)

# 3.4b Modelo 4B: Contraste Mixto con Distancia de Gower (12 variables)
set.seed(SEED)
t_ini    <- Sys.time()
df_mixto <- df_final[, c(vars_num, vars_cat)]
for (col in vars_cat) df_mixto[[col]] <- as.factor(df_mixto[[col]])

mejor_disim <- Inf
mejor_asig  <- NULL

for (s in 1:15) {
  idx_s     <- sample(seq_len(nrow(df_mixto)), size = 800)
  d_gower   <- cluster::daisy(df_mixto[idx_s, ], metric = "gower")
  pam_s     <- cluster::pam(d_gower, k = K_OPT, diss = TRUE)
  medoids_s <- df_mixto[idx_s[pam_s$id.med], , drop = FALSE]
  
  dist_mat  <- StatMatch::gower.dist(data.x = df_mixto, data.y = medoids_s)
  disim_tot <- sum(do.call(pmin, as.data.frame(dist_mat)))
  
  if (!is.na(disim_tot) && disim_tot < mejor_disim) {
    mejor_disim <- disim_tot
    mejor_asig  <- max.col(-dist_mat, ties.method = "first")
  }
}

t_fin    <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)
wcss_m4b <- clusterCrit::intCriteria(X_scaled_mat, as.integer(mejor_asig), "Trace_W")$trace_w

modelos_candidatos$clara_gower_mixto <- list(
  nombre      = "4b. CLARA Gower Mixto (12 vars)",
  codigo      = "M4b_Gower",
  cluster     = mejor_asig,
  wcss        = wcss_m4b,
  var_exp_pct = round((1 - wcss_m4b / tss_orig) * 100, 2),
  tiempo_seg  = t_fin
)

# 3.5 Modelo 5: Contraste de Mezclas Gaussianas (GMM)
set.seed(SEED)
t_ini    <- Sys.time()
gmm_fit  <- Mclust(X_gap, G = K_OPT, modelNames = c("VVV", "VVE", "EEV", "EEE"), verbose = FALSE)
gmm_pred <- predict(gmm_fit, newdata = as.matrix(X_scaled))
t_fin    <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 2)
wcss_m5  <- clusterCrit::intCriteria(X_scaled_mat, as.integer(gmm_pred$classification), "Trace_W")$trace_w

modelos_candidatos$gmm <- list(
  nombre      = paste0("5. GMM (", gmm_fit$modelName, ")"),
  codigo      = "M5_GMM",
  cluster     = gmm_pred$classification,
  wcss        = wcss_m5,
  var_exp_pct = round((1 - wcss_m5 / tss_orig) * 100, 2),
  tiempo_seg  = t_fin
)

# =============================================================================
# SECCIÓN 4: AUDITORÍA COMPARATIVA Y SELECCIÓN DEL MODELO GANADOR
# =============================================================================

# 4.1 Tabla comparativa de calidad interna
n_mod                    <- length(modelos_candidatos)
tabla_validacion_interna <- data.frame(
  modelo          = character(n_mod),
  var_exp_pct     = numeric(n_mod),
  silueta_media   = numeric(n_mod),
  silueta_sd      = numeric(n_mod),
  dunn_medio      = numeric(n_mod),
  min_cluster_pct = numeric(n_mod),
  max_cluster_pct = numeric(n_mod),
  tiempo_seg      = numeric(n_mod),
  stringsAsFactors = FALSE
)

for (m in seq_len(n_mod)) {
  mod       <- modelos_candidatos[[m]]
  asig      <- mod$cluster
  props     <- as.numeric(prop.table(table(asig))) * 100
  sil_vals  <- numeric(length(lista_submuestras))
  dunn_vals <- numeric(length(lista_submuestras))
  
  for (i in seq_along(lista_submuestras)) {
    idx          <- lista_submuestras[[i]]
    sil_vals[i]  <- mean(cluster::silhouette(asig[idx], dists_val[[i]])[, "sil_width"])
    dunn_vals[i] <- clValid::dunn(distance = dists_val[[i]], clusters = asig[idx])
  }
  
  tabla_validacion_interna$modelo[m]          <- mod$nombre
  tabla_validacion_interna$var_exp_pct[m]     <- mod$var_exp_pct
  tabla_validacion_interna$silueta_media[m]   <- round(mean(sil_vals), 4)
  tabla_validacion_interna$silueta_sd[m]      <- round(sd(sil_vals), 4)
  tabla_validacion_interna$dunn_medio[m]      <- round(mean(dunn_vals, na.rm = TRUE), 4)
  tabla_validacion_interna$min_cluster_pct[m] <- round(min(props), 2)
  tabla_validacion_interna$max_cluster_pct[m] <- round(max(props), 2)
  tabla_validacion_interna$tiempo_seg[m]      <- mod$tiempo_seg
}
print(tabla_validacion_interna, row.names = FALSE)

# 4.2 Concordancia inter-modelos (ARI) y estabilidad ante semillas
etiq_cortas <- sapply(modelos_candidatos, `[[`, "codigo")
matriz_ari  <- matrix(1, nrow = n_mod, ncol = n_mod, dimnames = list(etiq_cortas, etiq_cortas))

for (i in seq_len(n_mod - 1)) {
  for (j in (i + 1):n_mod) {
    val_ari <- round(adjustedRandIndex(modelos_candidatos[[i]]$cluster, modelos_candidatos[[j]]$cluster), 4)
    matriz_ari[i, j] <- val_ari
    matriz_ari[j, i] <- val_ari
  }
}
print(matriz_ari)

semillas_test   <- c(101, 202, 303, 404, 505)
ari_estabilidad <- numeric(length(semillas_test))

for (idx_s in seq_along(semillas_test)) {
  set.seed(semillas_test[idx_s])
  km_rep <- kmeans(X_scaled, centers = K_OPT, iter.max = 100, nstart = 15)
  ari_estabilidad[idx_s] <- round(adjustedRandIndex(modelos_candidatos$kmeans_estandar$cluster, km_rep$cluster), 4)
}

tabla_estabilidad <- data.frame(
  replica        = paste0("Semilla_", semillas_test),
  ARI_vs_Modelo1 = ari_estabilidad
)
print(tabla_estabilidad, row.names = FALSE)


# =============================================================================
# SECCIÓN 5: INSPECCIÓN VISUAL 
# =============================================================================

# 5.1 Proyección 2D y perfil de Silueta sobre submuestra (N = 3.000)
set.seed(SEED)

idx_vis <- sample(seq_len(nrow(X_scaled)), size = 3000, replace = FALSE)

# 1. Calcular PCA sobre la muestra de visualización 
pca_vis <- prcomp(X_scaled[idx_vis, ], scale. = FALSE)
var_exp <- round(100 * (pca_vis$sdev^2 / sum(pca_vis$sdev^2)), 1)

df_vis <- data.frame(
  Dim1    = pca_vis$x[, 1],
  Dim2    = pca_vis$x[, 2],
  Cluster = factor(modelo_ganador$cluster[idx_vis])
)

# Calcular centroides en el espacio 2D
centroides <- aggregate(cbind(Dim1, Dim2) ~ Cluster, data = df_vis, FUN = mean)

# 2. Graficar con estética limpia
paleta_clusters <- c("#1F4E78", "#2E7D32", "#D95F02", "#7570B3", "#B2182B")

grafico_clusters <- ggplot(df_vis, aes(x = Dim1, y = Dim2, color = Cluster, fill = Cluster)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey80", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey80", linewidth = 0.4) +
  geom_point(size = 1.4, alpha = 0.35, shape = 16) +
  stat_ellipse(geom = "polygon", level = 0.75, alpha = 0.14, linewidth = 0.7) +
  geom_point(
    data = centroides, aes(x = Dim1, y = Dim2, fill = Cluster),
    shape = 21, size = 4.5, color = "black", stroke = 1.1, show.legend = FALSE
  ) +
  geom_text(
    data = centroides, aes(x = Dim1, y = Dim2, label = Cluster),
    color = "white", fontface = "bold", size = 2.6, show.legend = FALSE
  ) +
  scale_color_manual(values = paleta_clusters) +
  scale_fill_manual(values = paleta_clusters) +
  guides(color = guide_legend(override.aes = list(size = 3.5, alpha = 1))) +
  labs(
    title    = "Proyección 2D de Clusters (K-Means, k = 5)",
    subtitle = "Componentes principales con elipses de dispersión (75%) y centroides",
    x        = paste0("Dim1 (", var_exp[1], "%)"),
    y        = paste0("Dim2 (", var_exp[2], "%)"),
    color    = "Cluster",
    fill     = "Cluster"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", hjust = 0.5),
    plot.subtitle    = element_text(hjust = 0.5, color = "grey40", size = 10),
    panel.grid.minor = element_blank(),
    legend.position  = "right"
  )

print(grafico_clusters)

ggsave(
  filename = "output/proyeccion_clusters_2d.pdf",
  plot     = grafico_clusters,
  width    = 8.5,
  height   = 6
)
d_vis   <- dist(X_scaled[idx_vis, ], method = "euclidean")
sil_vis <- cluster::silhouette(modelo_ganador$cluster[idx_vis], d_vis)

#grafico
df_sil <- as.data.frame(sil_vis[, 1:3])
colnames(df_sil) <- c("cluster", "neighbor", "sil_width")
df_sil <- df_sil[order(df_sil$cluster, -df_sil$sil_width), ]
df_sil$cluster <- factor(df_sil$cluster)

espacio <- 40
df_sil$x <- seq_len(nrow(df_sil)) + (as.numeric(df_sil$cluster) - 1) * espacio
media_sil <- mean(df_sil$sil_width)
etiquetas_x <- aggregate(x ~ cluster, data = df_sil, FUN = mean)

paleta_clusters <- c("#1F4E78", "#2E7D32", "#D95F02", "#7570B3", "#B2182B")

grafico_silueta_perfil <- ggplot(df_sil, aes(x = x, y = sil_width, fill = cluster, color = cluster)) +
  geom_col(width = 1, alpha = 0.9) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.5) +
  geom_hline(yintercept = media_sil, linetype = "dashed", color = "grey20", linewidth = 0.8) +
  annotate(
    "label",
    x = max(df_sil$x), y = media_sil,
    label = sprintf("Media global: %.3f", media_sil),
    hjust = 1, vjust = -0.35,
    color = "grey15", fill = alpha("white", 0.9),
    label.size = 0.25, fontface = "bold", size = 3.5
  ) +
  scale_x_continuous(
    breaks = etiquetas_x$x,
    labels = paste("Cluster", etiquetas_x$cluster)
  ) +
  scale_y_continuous(
    limits = c(min(df_sil$sil_width) * 1.15, max(df_sil$sil_width) * 1.15),
    labels = function(x) format(round(x, 2), decimal.mark = ",", scientific = FALSE)
  ) +
  scale_fill_manual(values = paleta_clusters) +
  scale_color_manual(values = paleta_clusters) +
  labs(
    title    = "Perfil de Silueta por Cluster (N = 3.000)",
    subtitle = "Coeficiente individual ordenado por grupo respecto a la media global",
    x        = NULL,
    y        = "Ancho de Silueta (Si)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", hjust = 0.5),
    plot.subtitle      = element_text(hjust = 0.5, color = "grey40", size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    axis.text.x        = element_text(face = "bold", color = "grey20"),
    legend.position    = "none"
  )

print(grafico_silueta_perfil)

ggsave(
  filename = "output/perfil_silueta.pdf",
  plot     = grafico_silueta_perfil,
  width    = 9,
  height   = 5.5
)
# =============================================================================
# SECCIÓN 6: EXPORTACIÓN DE RESULTADOS Y ARTEFACTO REPRODUCIBLE
# =============================================================================
df_export            <- df_final
df_export$cluster_id <- as.integer(modelo_ganador$cluster)

saveRDS(df_export, file = "data/processed/data_clustering.rds")
write.csv(df_export, "output/dataset_estudiantes_clusters.csv", row.names = FALSE)

trazabilidad <- data.frame(
  parametro = c(
    "fecha_ejecucion", "semilla", "n_observaciones", "k_optimo",
    "modelo_ganador", "algoritmo", "var_explicada_pct",
    "silueta_media", "dunn_medio", "ari_estabilidad"
  ),
  valor = c(
    as.character(Sys.time()), SEED, nrow(X_scaled), K_OPT,
    modelo_ganador$nombre, "Hartigan-Wong (nstart = 30, iter.max = 100)",
    modelo_ganador$var_exp_pct, tabla_validacion_interna$silueta_media[1],
    tabla_validacion_interna$dunn_medio[1], round(mean(ari_estabilidad), 4)
  )
)

write.csv(tabla_validacion_interna, "output/comparativa_modelos_validacion.csv", row.names = FALSE)
write.csv(trazabilidad, "output/trazabilidad_modelo.csv", row.names = FALSE)
#
