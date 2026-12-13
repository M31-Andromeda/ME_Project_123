# Borrador — Perfilado de clusters (para el informe final)

Generado con `R/profiling.R` (rama `perfilado-clusters`). Todas las cifras salen de
los CSV de `output/Perfilado_*.csv`. Teoría seguida: `5.1_Profiling.pdf`.

> Numeración propuesta: nueva **Sección 9** (la guía pone el perfilado como apartado
> propio después del clustering), así que *Conclusiones* pasaría a ser la 10 y
> *Limitaciones* la 11. Las figuras y tablas siguen desde la Figura 15 y la Tabla 16
> de la Sección 8: revisad la numeración al pegarlo en el documento.

---

# 9. Perfilado de los clusters

En la Sección 8 dividimos a los 99 994 estudiantes en cinco grupos con K-Means.
Ahora toca describirlos: qué tiene cada grupo de propio, qué lo distingue de los
demás y si los grupos se diferencian también en la nota del examen, que no
intervino en su construcción.

## 9.1 Cómo lo hacemos

Separamos las variables en dos tipos, porque no se pueden leer igual:

- **Activas**: las 10 numéricas con las que se formaron los clusters. Sus tests
  salen significativos por construcción, porque el algoritmo ha formado los grupos
  precisamente separándolas (*double dipping*). Por eso solo las usamos como un
  ranking descriptivo de cuánto separa cada una, no como inferencia.
- **Ilustrativas**: el resto de variables, que no intervinieron en el clustering.
  Sobre estas los tests sí son válidos. Las más importantes son la nota
  (`exam_score`), el aprobado (`pass_status`) y las dos categóricas candidatas
  (`family_income` y `exam_difficulty`). Dejamos fuera, con el mismo criterio de
  la Sección 3.5, las colineales con una activa (`previous_gpa` y
  `self_study_hours`) y las derivadas de la nota (`questions_correct`,
  `performance_grade` y `performance_level`).

Con casi 100 000 estudiantes, cualquier diferencia mínima sale significativa. Por
eso ordenamos las variables por **tamaño del efecto**: η² (ANOVA) y ε²
(Kruskal-Wallis) para las numéricas, y V de Cramér (chi-cuadrado) para las
categóricas. Además, corregimos los p-valores por comparaciones múltiples con
Holm.

## 9.2 Qué separa a los grupos (variables activas)

La Figura 16 resume los cinco perfiles: cada casilla es la media del cluster en
desviaciones típicas respecto a la media global (0 = media de todos los
estudiantes).

*Figura 16. Medias estandarizadas por cluster (z) de las 10 variables activas y de
la nota (ilustrativa).* → `output/Perfilado_02_Heatmap_Medias_Z.pdf`

*Tabla 17. Variables activas ordenadas por cuánto separan los clusters.*

| Variable | η² (ANOVA) | ε² (Kruskal-Wallis) | Importancia CART (%) |
| :-- | :-: | :-: | :-: |
| stress_level | 0.680 | 0.555 | 25.2 |
| exam_anxiety_level | 0.475 | 0.330 | 7.2 |
| study_hours_per_day | 0.428 | 0.322 | 16.9 |
| assignment_completion_rate | 0.365 | 0.373 | 7.6 |
| attendance_percentage | 0.331 | 0.340 | 17.9 |
| time_management_score | 0.309 | 0.299 | 18.9 |
| practice_tests_completed | 0.219 | 0.188 | 0.3 |
| sleep_hours | 0.193 | 0.190 | 3.6 |
| previous_exam_score | 0.008 | 0.008 | 0.0 |
| exam_preparation_days | 0.001 | 0.001 | — |

Ocho de las diez variables separan los grupos con claridad. Las dos excepciones
son la nota previa y los días de preparación, que apenas cambian de un cluster a
otro (η² < 0.01). Esto significa que los grupos no reflejan el nivel previo de los
estudiantes, sino su forma de estudiar y su estado. Los boxplots de las 10
variables por cluster están en la Figura 17 (`output/Perfilado_01_Boxplots_Activas.pdf`).

El estrés tiene el η² más alto, pero hay que leerlo con cuidado: el 70 % de los
estudiantes está en el máximo de la escala (10). En los clusters 1 a 4 más del
79 % marca un 10, mientras que en el cluster 5 solo el 0.7 %. Por tanto, el
estrés distingue sobre todo al cluster 5 del resto, no a los demás entre sí.

**Reglas del árbol de clasificación.** Para ver qué decide la pertenencia a cada
grupo, ajustamos un árbol CART con el cluster como respuesta y todas las demás
variables como predictoras (Figura 18, `output/Perfilado_06_Arbol_CART.pdf`). Con
solo 8 cortes acierta el cluster del 73 % de los estudiantes (validación cruzada
de 10 particiones) y únicamente usa variables activas. Las reglas principales son:

1. Estrés de 8 o menos → cluster 5 (el 74 % de esa hoja es del cluster 5).
2. Si no, 4.4 horas o más de estudio diario → cluster 2 (74 %).
3. Si no, asistencia por debajo del 83 % → cluster 4 (73 %), salvo que la gestión
   del tiempo baje de 69 → cluster 3 (62 %).
4. Con asistencia del 83 % o más: buena gestión del tiempo (≥ 75) → cluster 1
   (78 %); mala gestión del tiempo y menos de 7.1 h de sueño → cluster 3 (86 %).

## 9.3 Relación con la nota, el aprobado y el contexto (variables ilustrativas)

*Tabla 18. Asociación de las variables ilustrativas con el cluster.*

| Variable | Test | Tamaño del efecto | p (Holm) |
| :-- | :-: | :-: | :-: |
| exam_score | ANOVA / Kruskal-Wallis | η² = 0.132 / ε² = 0.128 | < 0.001 |
| pass_status | Chi-cuadrado (gl = 4) | V = 0.239 | < 0.001 |
| family_income | Chi-cuadrado (gl = 16) | V = 0.059 | < 0.001 |
| exam_difficulty | Chi-cuadrado (gl = 8) | V = 0.005 | 1 |
| Otras 18 categóricas y 6 numéricas | Chi-cuadrado / ANOVA | V ≤ 0.008 / η² ≤ 0.0001 | > 0.1 |

**La nota.** Los clusters explican el 13 % de la variabilidad de la nota, aunque
la nota no se usó para formarlos (Figura 19,
`output/Perfilado_03_ExamScore_por_Cluster.pdf`). El orden es claro:

| Cluster | 2 | 5 | 1 | 3 | 4 | Global |
| :-- | :-: | :-: | :-: | :-: | :-: | :-: |
| Nota media | 71.7 | 66.7 | 62.7 | 56.4 | 56.4 | 62.0 |
| % aprobados | 92.5 | 86.3 | 80.8 | 67.3 | 66.9 | 77.4 |

Tanto Tukey (ANOVA) como Dunn con corrección de Holm (Kruskal-Wallis) encuentran
diferencias entre todos los pares de clusters menos uno: el 3 y el 4 tienen la
misma nota media (diferencia de 0.01 puntos; p = 1 en Tukey y p = 0.90 en Dunn).

Sobre los supuestos del ANOVA: el test de Shapiro-Wilk no se puede aplicar con
más de 5000 observaciones, así que comprobamos la normalidad con QQ-plots por
cluster (Anexo, `output/Perfilado_05_QQ_ExamScore.pdf`). Son rectos salvo en la
cola superior, donde la nota está topada en 100. El test de Bartlett rechaza la
igualdad de varianzas (p = 0.0005), pero las desviaciones típicas solo van de
14.6 a 15.1. Con este tamaño muestral detecta diferencias irrelevantes, y en
cualquier caso el ANOVA y Kruskal-Wallis llevan a la misma conclusión.

**El aprobado.** La proporción de suspensos va del 7.5 % en el cluster 2 al 33 %
en los clusters 3 y 4 (Figura 20, `output/Perfilado_04_Barras_Ilustrativas.pdf`,
página 1).

**El contexto.** Los ingresos familiares tienen una asociación débil (V = 0.06).
El cluster 4 tiene más estudiantes de ingresos bajos (25.2 % frente al 19.8 %
global) y el cluster 1 más de ingresos altos (13.2 % frente al 10.1 %). La
dificultad del examen no tiene ninguna relación con los grupos (V = 0.005). Así,
las diferencias de nota entre clusters no se explican porque a unos les tocaran
exámenes más difíciles. Tampoco hay diferencias en el resto de variables
sociodemográficas o de estilo de vida: género, tipo de escuela, educación de los
padres, pantallas, actividad física, etc.

## 9.4 Fichas de los clusters

Cada ficha recoge el tamaño del grupo, los rasgos activos que más lo distinguen
(z de la Figura 16 y v-test de `catdes`) y lo que se observa en las ilustrativas.
Para las categorías solo tenemos en cuenta las de variables con chi-cuadrado
global significativo tras Holm (`pass_status` y `family_income`). Las demás que
`catdes` marca con |v| ≈ 2 son falsos positivos por la cantidad de comparaciones.

*Tabla 19. Fichas de los cinco clusters.*

| Cluster | Tamaño | Rasgos que lo definen | Nota media / % aprobados | Etiqueta propuesta |
| :-: | :-: | :-- | :-: | :-- |
| 1 | 23 009 (23.0 %) | Asistencia muy alta (90.4 % vs 84.6 %; z = +0.73), buena gestión del tiempo (+0.54), entrega más tareas (+0.40) y duerme algo más (+0.34), aunque estudia menos horas (−0.30) y hace menos exámenes de práctica (−0.35). Algo más de ingresos altos. | 62.7 / 80.8 % | *Constantes y organizados* |
| 2 | 16 319 (16.3 %) | Muchas horas de estudio (5.5 h/día vs 3.0; z = +1.47), muchos exámenes de práctica (8.1 vs 5.5; +1.04) y entrega más tareas (80.5 % vs 69.7 %; +0.89). | 71.7 / 92.5 % | *Estudio intensivo* |
| 3 | 21 335 (21.3 %) | Peor gestión del tiempo (64.1 vs 78.4; z = −1.01) y menos sueño (6.0 h vs 7.0; −0.79), con algo menos de estudio (−0.30). | 56.4 / 67.3 % | *Desorganizados y con poco sueño* |
| 4 | 23 585 (23.6 %) | Baja asistencia (77.3 % vs 84.6 %; z = −0.93), entrega menos tareas (58.6 % vs 69.7 %; −0.92) y estudia menos (−0.39). Más ingresos bajos. | 56.4 / 66.9 % | *Poco implicados* |
| 5 | 15 746 (15.7 %) | Estrés y ansiedad mucho más bajos (estrés 7.3 vs 9.4; z = −1.90; ansiedad 6.8 vs 8.9; −1.59) y duerme más (+0.45). El resto de hábitos, en la media. | 66.7 / 86.3 % | *Tranquilos* |

## 9.5 Conclusiones del perfilado

- Los cinco grupos se definen por **cómo estudian y en qué estado llegan al
  examen**, no por su nivel previo (la nota previa apenas varía entre clusters)
  ni por su contexto socioeconómico (asociación débil con los ingresos y nula con
  el resto).
- Aunque la nota no participó en el clustering, los grupos la separan bien: hay
  15 puntos de diferencia entre el cluster con más horas de estudio (2) y los dos
  con peores hábitos (3 y 4), y la tasa de suspensos se multiplica por 4.
- Los clusters 3 y 4 sacan exactamente la misma nota por caminos distintos: unos
  por desorganización y falta de sueño, otros por baja asistencia y pocas
  entregas.
- El cluster 5 tiene hábitos de estudio normales y aun así es el segundo con
  mejor nota. Esto encaja con el efecto negativo del estrés y la ansiedad que ya
  vimos en los modelos de las Secciones 4 y 5.
- Estas relaciones son asociaciones, no efectos causales: el perfilado describe
  los grupos, no demuestra que cambiar un hábito cambie la nota.

---

# Notas para el equipo (no van al informe)

**Decisiones tomadas y avisos**

1. **Variables excluidas del perfilado**: `previous_gpa`, `self_study_hours`,
   `questions_correct`, `performance_grade` y `performance_level`. Seguimos el
   criterio de la Sección 3.5 (colineales y derivadas de la nota).
2. **`catdes` y falsos positivos**: `catdes` marca como características
   `notes_quality=Excellent` (cluster 2), `urban_rural=Rural` (cluster 3) y
   `break_frequency=Rarely` (cluster 5), con |v| ≈ 2. El chi-cuadrado global de esas
   variables tiene p (Holm) = 1, así que no las usamos. El CSV completo las
   conserva, con la columna `variable_global_signif`.
3. **v-test = ±Inf** en `output/Perfilado_catdes_categorias.csv` (`pass_status` en
   los clusters 2, 3 y 4) significa que el p-valor está por debajo de la precisión
   numérica, no que sea un error.
4. **Estrés topado**: el 70 % de los estudiantes tiene `stress_level = 10`. El
   cluster 5 es, en la práctica, «los que no tienen el estrés al máximo» (el árbol
   lo corta en estrés ≤ 8). Conviene decírselo a quien defienda el clustering.
5. **Dos activas casi sin peso**: `previous_exam_score` (η² = 0.008) y
   `exam_preparation_days` (η² = 0.001) apenas intervienen en la separación.
   Puede servir en la discusión del clustering (Sección 8).
6. **Elementos de la teoría que no hemos hecho, y por qué**:
   - El radar plot no está porque la propia teoría recomienda el heatmap de
     medias estandarizadas en su lugar.
   - La proyección PCA de los clusters ya está en la Sección 8 (Figura 15).
   - La estabilidad ya la comprobó Santiago (ARI con varias semillas).
   - Las distancias entre distribuciones (Wasserstein, KS) y DataExplorer son
     opcionales en la teoría y no aportan nada que no esté ya.
   - La razón cluster/población equivale a Mod/Cla frente a Global de `catdes`, y
     está en `output/Perfilado_descriptiva_categoricas.csv` (`pct_cluster`
     frente a `pct_global`).
7. **Las etiquetas de los clusters son una propuesta**: decididlas en grupo.

**Figuras y tablas generadas**

| Propuesta en el informe | Archivo |
| :-- | :-- |
| Figura 16 (heatmap z) | `output/Perfilado_02_Heatmap_Medias_Z.pdf` |
| Figura 17 (boxplots activas) | `output/Perfilado_01_Boxplots_Activas.pdf` |
| Figura 18 (árbol CART) | `output/Perfilado_06_Arbol_CART.pdf` |
| Figura 19 (nota por cluster) | `output/Perfilado_03_ExamScore_por_Cluster.pdf` |
| Figura 20 (aprobado, ingresos y dificultad) | `output/Perfilado_04_Barras_Ilustrativas.pdf` (3 páginas) |
| Anexo (QQ-plots) | `output/Perfilado_05_QQ_ExamScore.pdf` |
| Tabla 17 | `output/Perfilado_tests_numericas.csv` + `output/Perfilado_importancia_CART.csv` |
| Tabla 18 | `output/Perfilado_tests_numericas.csv` + `output/Perfilado_tests_categoricas.csv` |
| Tabla 19 | `output/Perfilado_fichas_clusters.csv` + `output/Perfilado_tabla_medias.csv` |
| Post-hoc de la nota | `output/Perfilado_posthoc_exam_score_tukey.csv` y `..._dunn.csv` |
| v-tests por cluster | `output/Perfilado_catdes_cuantitativas.csv` y `..._categorias.csv` |
