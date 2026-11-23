# =====================================================================
#  DETECCIÓN DE ANOMALÍAS EN EL MERCADO LABORAL DE BOLIVIA
#  Aplicación de GMM, LOF y distancia de Mahalanobis robusta (MCD)
#  sobre la Encuesta de Hogares del INE (base Persona)
# ---------------------------------------------------------------------
#  Cómo usarlo:
#    1) Crear una carpeta de proyecto con esta estructura:
#           proyecto_anomalias/
#             data/persona.csv        <- base original del INE
#             R/proyecto_anomalias_bolivia.R   <- este archivo
#    2) Abrir el proyecto en RStudio (o hacer setwd() a esa carpeta).
#    3) Ejecutar:  source("R/proyecto_anomalias_bolivia.R")
#       (tarda unos 3 a 6 minutos, casi todo es el ajuste del GMM)
#
#  El script está dividido en secciones que siguen el índice del informe:
#    0. Configuración                      -> Cap. III (3.5)
#    1. Preprocesamiento + bitácora        -> Cap. III (3.2, 3.3, 3.4)
#    2. Análisis exploratorio              -> Cap. IV  (4.1)
#    3. GMM                                -> Cap. IV  (4.2)
#    4. LOF                                -> Cap. IV  (4.3)
#    5. Mahalanobis robusta (MCD)          -> Cap. IV  (4.4)
#    6. Comparación de resultados          -> Cap. IV  (4.5)
#    7. Interpretación de las anomalías    -> Cap. IV  (4.6)
#    8. Exportación de resultados
#
#  Salidas:  output/figuras/*.png   output/tablas/*.csv
#            output/bitacora_ejecucion.txt   data/persona_limpia.csv
# =====================================================================


# =====================================================================
# 0. CONFIGURACIÓN
# =====================================================================

# ---- 0.1 Directorio de trabajo --------------------------------------
# Si se ejecuta desde dentro de la carpeta R/, subimos un nivel.
if (!file.exists("data/persona.csv") && file.exists("../data/persona.csv")) setwd("..")
if (!file.exists("data/persona.csv"))
  stop("No encuentro data/persona.csv. Coloca la base del INE en la carpeta 'data/' ",
       "y fija el directorio de trabajo en la raíz del proyecto.")

# ---- 0.2 Paquetes ---------------------------------------------------
paquetes <- c("readr", "dplyr", "tidyr", "ggplot2", "scales", "patchwork",
              "mclust", "dbscan", "robustbase", "MASS")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(ggplot2)
  library(scales); library(patchwork); library(mclust); library(dbscan)
})
# MASS y robustbase se llaman con '::' para no pisar a dplyr::select()

# ---- 0.3 Carpetas ---------------------------------------------------
for (d in c("output/figuras", "output/tablas", "data", "dashboard"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---- 0.4 Parámetros del proyecto ------------------------------------
SEMILLA        <- 2026      # para que los resultados sean reproducibles
CONTAMINACION  <- 0.03      # se asume que ~3 % de las personas son atípicas
G_GMM          <- 1:9       # número de componentes que prueba el GMM
MIN_PTS_LOF    <- 30        # vecinos (k) que mira LOF en el modelo final
K_LOF_PRUEBA   <- c(10, 20, 30, 50, 100)   # para el análisis de estabilidad
ALPHA_MCD      <- 0.75      # fracción de datos "buenos" que usa el MCD
set.seed(SEMILLA)

# ---- 0.5 Estilo de los gráficos (colores de Bolivia) ----------------
rojo <- "#D52B1E"; amarillo <- "#F2B705"; verde <- "#007934"; gris <- "#C9D1D9"
naranja <- "#E8702A"
col_consenso <- c("0" = gris, "1" = amarillo, "2" = naranja, "3" = rojo)

tema <- theme_minimal(base_size = 12) +
  theme(plot.title      = element_text(face = "bold", size = 14),
        plot.subtitle   = element_text(color = "grey35"),
        panel.grid.minor = element_blank(),
        strip.text      = element_text(face = "bold"),
        legend.position = "right")
theme_set(tema)

guardar <- function(grafico, nombre, ancho = 8, alto = 5) {
  ggsave(file.path("output/figuras", nombre), grafico,
         width = ancho, height = alto, dpi = 200, bg = "white")
  invisible(nombre)
}

# ---- 0.6 Bitácora de ejecución (texto con hora) ----------------------
ARCHIVO_LOG <- "output/bitacora_ejecucion.txt"
cat("BITÁCORA DE EJECUCIÓN - Detección de anomalías en el mercado laboral de Bolivia\n",
    "Inicio: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n",
    strrep("=", 78), "\n", file = ARCHIVO_LOG, sep = "")
log_msg <- function(...) {
  linea <- paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", paste0(..., collapse = ""))
  cat(linea, "\n"); cat(linea, "\n", file = ARCHIVO_LOG, append = TRUE)
}
t_inicio <- Sys.time()
log_msg("Parámetros: semilla=", SEMILLA, " | contaminación=", CONTAMINACION * 100, "% | ",
        "GMM G=", min(G_GMM), ":", max(G_GMM), " | LOF k=", MIN_PTS_LOF,
        " | MCD alpha=", ALPHA_MCD)


# =====================================================================
# 1. PREPROCESAMIENTO Y BITÁCORA DE LIMPIEZA
#    (Cap. III: 3.2 conjunto de datos, 3.3 variables, 3.4 preprocesamiento)
# =====================================================================
log_msg("=== 1. PREPROCESAMIENTO ===")

# ---- 1.1 Bitácora de limpieza (tabla) --------------------------------
# Cada paso anota cuántas filas había antes, cuántas quedaron y por qué.
bitacora <- tibble(paso = character(), descripcion = character(),
                   filas_antes = integer(), filas_despues = integer(),
                   filas_removidas = integer(), columnas = integer())

registrar <- function(paso, descripcion, antes, despues) {
  bitacora <<- bind_rows(bitacora, tibble(
    paso = paso, descripcion = descripcion,
    filas_antes = nrow(antes), filas_despues = nrow(despues),
    filas_removidas = nrow(antes) - nrow(despues), columnas = ncol(despues)))
  log_msg(sprintf("[%s] %s -> %s filas (%s removidas), %s columnas", paso, descripcion,
                  format(nrow(despues), big.mark = ","),
                  format(nrow(antes) - nrow(despues), big.mark = ","), ncol(despues)))
}

# ---- 1.2 Carga -------------------------------------------------------
# El archivo del INE viene separado por barras verticales "|".
crudo <- read_delim("data/persona.csv", delim = "|", show_col_types = FALSE,
                    guess_max = 50000, progress = FALSE)
registrar("P1", "Carga del archivo original persona.csv", crudo, crudo)

# ---- 1.3 Selección de variables -------------------------------------
#  s01a_02 = sexo | s01a_03 = edad | aestudio = años de estudio
#  condact = condición de actividad (1 = ocupado) | tothrs = horas/semana
#  ylab = ingreso laboral mensual (Bs) | factor = factor de expansión
datos <- crudo %>%
  select(folio, nro, area, depto, sexo = s01a_02, edad = s01a_03,
         aestudio, niv_ed, condact, tothrs, ylab, factor)
registrar("P2", "Selección de las 12 variables de interés (de 275)", crudo, datos)

# ---- 1.4 Duplicados ---------------------------------------------------
# Una persona se identifica con folio (hogar) + nro (número en el hogar).
n_dup <- sum(duplicated(datos[, c("folio", "nro")]))
antes <- datos
datos <- datos %>% distinct(folio, nro, .keep_all = TRUE)
registrar("P3", paste0("Eliminación de duplicados (encontrados: ", n_dup, ")"), antes, datos)

# ---- 1.5 Población de estudio ----------------------------------------
# Personas ocupadas (condact = 1) que declararon ingreso laboral.
antes <- datos
n_ocup <- sum(datos$condact == 1, na.rm = TRUE)
datos  <- datos %>% filter(condact == 1)
registrar("P4a", paste0("Solo personas ocupadas (condact = 1): ", format(n_ocup, big.mark = ",")),
          antes, datos)
antes <- datos
datos <- datos %>% filter(!is.na(ylab))
registrar("P4b", "Solo ocupadas que declararon ingreso laboral (ylab no vacío)", antes, datos)

# ---- 1.6 Valores faltantes en las variables del modelo ---------------
vars_modelo <- c("edad", "aestudio", "ylab", "tothrs")
faltantes   <- colSums(is.na(datos[, vars_modelo]))
log_msg("Faltantes por variable del modelo: ",
        paste(names(faltantes), faltantes, sep = "=", collapse = ", "))
antes <- datos
datos <- datos %>% filter(if_all(all_of(vars_modelo), ~ !is.na(.x)))
registrar("P5", paste0("Eliminación de filas con faltantes (", sum(faltantes), " valores)"),
          antes, datos)

# ---- 1.7 Valores imposibles ------------------------------------------
# OJO: aquí NO se eliminan los valores extremos, porque justamente esos
# pueden ser las anomalías que se quieren detectar. Solo se saca lo que
# es físicamente imposible: una semana tiene 168 horas, y el ingreso y
# las horas deben ser positivos.
antes  <- datos
n_imp  <- sum(datos$tothrs > 168 | datos$ylab <= 0 | datos$tothrs <= 0)
datos  <- datos %>% filter(tothrs <= 168, tothrs > 0, ylab > 0)
registrar("P6", paste0("Eliminación de valores imposibles (>168 h/semana, horas <= 0 o ingreso <= 0: ",
                       n_imp, ")"), antes, datos)

# ---- 1.8 Nuevas variables y etiquetas --------------------------------
antes <- datos
datos <- datos %>%
  mutate(
    log_ylab     = log(ylab),                 # el ingreso es muy asimétrico
    ingreso_hora = ylab / (tothrs * 4.33),    # Bs por hora (4.33 semanas/mes)
    depto_nombre = factor(depto, levels = 1:9,
                          labels = c("Chuquisaca", "La Paz", "Cochabamba", "Oruro",
                                     "Potosí", "Tarija", "Santa Cruz", "Beni", "Pando")),
    area_nombre  = factor(area, levels = 1:2, labels = c("Urbana", "Rural")),
    sexo_nombre  = factor(sexo, levels = 1:2, labels = c("Hombre", "Mujer")))
registrar("P7", "Creación de log_ylab, ingreso_hora y etiquetas legibles", antes, datos)

# ---- 1.9 Guardado de la base limpia y de la bitácora -----------------
write_csv(datos, "data/persona_limpia.csv")
write_csv(bitacora, "output/tablas/bitacora_limpieza.csv")

# Decisiones de preprocesamiento (para justificar en el informe)
decisiones <- tribble(
  ~decision, ~justificacion,
  "No eliminar valores extremos", "Son justamente las posibles anomalías; quitarlos antes de detectar sería circular.",
  "Usar log(ingreso)", "El ingreso tiene una cola muy larga a la derecha; el logaritmo estabiliza la escala y evita que 2-3 personas dominen las distancias.",
  "Estandarizar las 4 variables (z-score)", "Edad, años, log-ingreso y horas están en escalas distintas; sin estandarizar, la variable de mayor escala pesaría más.",
  "Filtrar ocupados con ingreso", "Sin ingreso declarado no se puede evaluar el perfil económico de la persona.",
  "Eliminar solo imposibles", "Más de 168 horas/semana, horas <= 0 o ingreso <= 0 no pueden ser reales.",
  "ingreso_hora fuera del modelo", "Se calcula solo para interpretar; ya depende de ingreso y horas y duplicaría información.")
write_csv(decisiones, "output/tablas/decisiones_preprocesamiento.csv")

# Figura 0: filas que quedan en cada paso
bit_g <- bitacora %>% filter(paso != "P2") %>%
  mutate(etiqueta = paste0(paso, ". ", vapply(descripcion, function(x) paste(strwrap(x, 38), collapse = "\n"), "")),
         etiqueta = factor(etiqueta, levels = rev(etiqueta)))
g00 <- ggplot(bit_g, aes(etiqueta, filas_despues)) +
  geom_col(fill = verde) +
  geom_text(aes(label = comma(filas_despues)), hjust = -0.1, size = 3.4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = comma) +
  labs(title = "Bitácora de limpieza: filas que quedan en cada paso",
       subtitle = "De 39,497 personas en la base original a la población de estudio",
       x = NULL, y = "Filas (personas)")
guardar(g00, "00_bitacora_filas.png", 9, 5)

# ---- 1.10 Matriz de trabajo estandarizada ----------------------------
vars <- c("edad", "aestudio", "log_ylab", "tothrs")
etiquetas <- c(edad = "Edad (años)", aestudio = "Años de estudio",
               log_ylab = "Ingreso laboral (log)", tothrs = "Horas por semana")
X <- scale(as.matrix(datos[, vars]))     # media 0, desviación 1
n <- nrow(datos)
z <- as.data.frame(X)
log_msg("Población de estudio final: ", format(n, big.mark = ","), " personas, ",
        length(vars), " variables en el modelo")


# =====================================================================
# 2. ANÁLISIS EXPLORATORIO (4.1)
# =====================================================================
log_msg("=== 2. ANÁLISIS EXPLORATORIO ===")

asimetria <- function(x) mean(((x - mean(x)) / sd(x))^3)
curtosis  <- function(x) mean(((x - mean(x)) / sd(x))^4) - 3
n_atip_iqr <- function(x) {
  q <- quantile(x, c(.25, .75)); i <- diff(q)
  sum(x < q[1] - 1.5 * i | x > q[2] + 1.5 * i)
}

vars_desc <- c(edad = "Edad (años)", aestudio = "Años de estudio",
               ylab = "Ingreso laboral (Bs/mes)", log_ylab = "log(Ingreso laboral)",
               tothrs = "Horas por semana")
descriptivas <- bind_rows(lapply(names(vars_desc), function(v) {
  x <- datos[[v]]
  tibble(variable = vars_desc[[v]], n = length(x), media = mean(x), desv_est = sd(x),
         mediana = median(x), q1 = quantile(x, .25), q3 = quantile(x, .75),
         minimo = min(x), maximo = max(x), asimetria = asimetria(x),
         curtosis_exceso = curtosis(x), atipicos_iqr = n_atip_iqr(x),
         pct_atipicos_iqr = 100 * n_atip_iqr(x) / length(x))
})) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
write_csv(descriptivas, "output/tablas/estadisticas_descriptivas.csv")
print(as.data.frame(descriptivas[, 1:9]))

# ---- Fig 1: histogramas (ingreso en escala original y en log) ---------
dist_long <- datos %>%
  select(edad, aestudio, ylab, log_ylab, tothrs) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "valor") %>%
  mutate(variable = factor(vars_desc[variable], levels = vars_desc))
g01 <- ggplot(dist_long, aes(valor)) +
  geom_histogram(bins = 40, fill = verde, color = "white") +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Distribución de las variables del análisis",
       subtitle = "El ingreso tiene una cola muy larga a la derecha; su logaritmo es mucho más simétrico",
       x = NULL, y = "Personas")
guardar(g01, "01_distribuciones.png", 11, 6)

# ---- Fig 2: diagramas de caja (atípicos univariados, regla del IQR) ---
box_long <- pivot_longer(z, everything(), names_to = "variable", values_to = "z") %>%
  mutate(variable = factor(etiquetas[variable], levels = etiquetas))
g02 <- ggplot(box_long, aes(variable, z)) +
  geom_boxplot(fill = "#BFE3CC", color = verde, outlier.color = rojo,
               outlier.size = 0.7, outlier.alpha = 0.5) +
  labs(title = "Valores atípicos univariados (regla del rango intercuartílico)",
       subtitle = "Variables estandarizadas. Los puntos rojos están fuera de Q1 - 1.5·IQR y Q3 + 1.5·IQR",
       x = NULL, y = "Desviaciones estándar")
guardar(g02, "02_boxplots_univariados.png", 9, 5)

# ---- Fig 3: correlaciones (Pearson y Spearman) ------------------------
cor_larga <- function(metodo) {
  m <- cor(datos[, vars], method = metodo)
  colnames(m) <- rownames(m) <- etiquetas[vars]
  as.data.frame(as.table(m)) %>% mutate(metodo = ifelse(metodo == "pearson", "Pearson", "Spearman"))
}
cor_df <- bind_rows(cor_larga("pearson"), cor_larga("spearman"))
write_csv(cor_df %>% pivot_wider(names_from = Var2, values_from = Freq) %>%
            mutate(across(where(is.numeric), ~ round(.x, 3))),
          "output/tablas/correlaciones.csv")
g03 <- ggplot(cor_df, aes(Var1, Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Freq)), size = 3.6) +
  facet_wrap(~ metodo) +
  scale_fill_gradient2(low = rojo, mid = "white", high = verde, midpoint = 0,
                       limits = c(-1, 1), name = "Correlación") +
  labs(title = "Correlación entre las variables del modelo", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid = element_blank())
guardar(g03, "03_correlaciones.png", 10, 4.8)

# ---- Fig 4: relaciones de a pares (muestra de 4,000 personas) ---------
mu <- datos[sample(n, 4000), ]
p1 <- ggplot(mu, aes(aestudio, log_ylab)) + geom_point(alpha = .25, size = .7, color = verde) +
  geom_smooth(method = "loess", se = FALSE, color = rojo, linewidth = .9, formula = y ~ x) +
  labs(x = "Años de estudio", y = "log(Ingreso)")
p2 <- ggplot(mu, aes(edad, log_ylab)) + geom_point(alpha = .25, size = .7, color = verde) +
  geom_smooth(method = "loess", se = FALSE, color = rojo, linewidth = .9, formula = y ~ x) +
  labs(x = "Edad (años)", y = "log(Ingreso)")
p3 <- ggplot(mu, aes(tothrs, log_ylab)) + geom_point(alpha = .25, size = .7, color = verde) +
  geom_smooth(method = "loess", se = FALSE, color = rojo, linewidth = .9, formula = y ~ x) +
  labs(x = "Horas por semana", y = "log(Ingreso)")
p4 <- ggplot(mu, aes(edad, aestudio)) + geom_point(alpha = .25, size = .7, color = verde) +
  geom_smooth(method = "loess", se = FALSE, color = rojo, linewidth = .9, formula = y ~ x) +
  labs(x = "Edad (años)", y = "Años de estudio")
g04 <- (p1 + p2) / (p3 + p4) +
  plot_annotation(title = "Relaciones entre pares de variables (muestra de 4,000 personas)",
                  subtitle = "Línea roja: tendencia suavizada. Las relaciones no son lineales ni normales: conviene probar varios métodos",
                  theme = theme(plot.title = element_text(face = "bold", size = 14),
                                plot.subtitle = element_text(color = "grey35")))
guardar(g04, "04_relaciones_pares.png", 10, 7.5)

# ---- Fig 5: ingreso por área y sexo -----------------------------------
g05 <- ggplot(datos, aes(area_nombre, ylab, fill = sexo_nombre)) +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.3) +
  scale_y_log10(labels = label_comma()) +
  scale_fill_manual(values = c(Hombre = verde, Mujer = amarillo), name = NULL) +
  labs(title = "Ingreso laboral por área y sexo",
       subtitle = "Escala logarítmica. El ingreso rural es claramente menor y más disperso hacia abajo",
       x = NULL, y = "Ingreso laboral mensual (Bs, escala log)")
guardar(g05, "05_ingreso_area_sexo.png", 8, 5)

# Resumen por departamento (para el capítulo de datos)
resumen_depto <- datos %>% group_by(depto_nombre) %>%
  summarise(personas = n(), edad_media = mean(edad), anios_estudio = mean(aestudio),
            ingreso_mediano = median(ylab), horas_media = mean(tothrs), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
write_csv(resumen_depto, "output/tablas/resumen_por_departamento.csv")


# =====================================================================
# 3. MÉTODO 1: GAUSSIAN MIXTURE MODEL (4.2)
#    Idea: los datos vienen de una mezcla de G "nubes" gaussianas.
#    Una persona es anómala si su densidad bajo la mezcla es muy baja.
#    Puntaje = -log(densidad). Más alto = más raro.
# =====================================================================
log_msg("=== 3. GMM ===")
t0 <- Sys.time()
gmm <- Mclust(X, G = G_GMM, verbose = FALSE)
log_msg("GMM listo en ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s | ",
        "modelo ", gmm$modelName, " con ", gmm$G, " componentes | BIC = ", round(gmm$bic))

log_dens        <- dens(data = X, modelName = gmm$modelName,
                        parameters = gmm$parameters, logarithm = TRUE)
datos$score_gmm <- -log_dens
datos$comp_gmm  <- gmm$classification
datos$incert_gmm <- gmm$uncertainty

# ---- Tabla BIC y figura ------------------------------------------------
bic <- as.data.frame(as.table(unclass(gmm$BIC)))
names(bic) <- c("componentes", "modelo", "BIC")
bic <- bic %>% filter(!is.na(BIC)) %>%
  mutate(componentes = as.integer(as.character(componentes)))
write_csv(bic %>% arrange(desc(BIC)) %>% head(15) %>% mutate(BIC = round(BIC, 1)),
          "output/tablas/gmm_top_modelos_bic.csv")

g_bic1 <- ggplot(bic, aes(componentes, BIC, color = modelo, group = modelo)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.5) +
  geom_vline(xintercept = gmm$G, linetype = "dashed", color = "grey40") +
  scale_x_continuous(breaks = G_GMM) + scale_y_continuous(labels = label_comma()) +
  labs(title = "Selección del GMM con el criterio BIC",
       subtitle = paste0("Mejor modelo: ", gmm$modelName, " con ", gmm$G,
                         " componentes (línea punteada). Mayor BIC = mejor"),
       x = "Número de componentes", y = "BIC", color = "Estructura\nde covarianza")
guardar(g_bic1, "10_gmm_bic.png", 9, 5.5)

# ---- Perfil de los componentes ------------------------------------------
perfil_comp <- datos %>% group_by(componente = comp_gmm) %>%
  summarise(personas = n(), porcentaje = 100 * n() / n,
            edad = mean(edad), anios_estudio = mean(aestudio),
            ingreso_mediano = median(ylab), horas = mean(tothrs),
            score_medio = mean(score_gmm), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
write_csv(perfil_comp, "output/tablas/gmm_perfil_componentes.csv")
print(as.data.frame(perfil_comp))

z_comp <- cbind(componente = factor(datos$comp_gmm), z) %>%
  group_by(componente) %>% summarise(across(everything(), mean), .groups = "drop") %>%
  pivot_longer(-componente, names_to = "variable", values_to = "z_medio") %>%
  mutate(variable = factor(etiquetas[variable], levels = etiquetas))
tam <- datos %>% count(comp_gmm) %>% mutate(etq = paste0("C", comp_gmm, " (", comma(n), ")"))
z_comp$componente <- factor(z_comp$componente, labels = tam$etq)
g_comp <- ggplot(z_comp, aes(variable, componente, fill = z_medio)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.1f", round(z_medio, 1) + 0)), size = 3.6) +
  scale_fill_gradient2(low = rojo, mid = "white", high = verde, midpoint = 0,
                       name = "Media\nestandarizada") +
  labs(title = "¿Qué grupo representa cada componente del GMM?",
       subtitle = "Media de cada variable estandarizada, por componente (entre paréntesis: personas)",
       x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 20, hjust = 1))
guardar(g_comp, "11_gmm_componentes.png", 9, 5.5)

# ---- Umbral y distribución del puntaje -----------------------------------
marcar <- function(s, cont = CONTAMINACION) s >= quantile(s, 1 - cont)
umbral_gmm <- quantile(datos$score_gmm, 1 - CONTAMINACION)
g_gmm_s <- ggplot(datos, aes(score_gmm)) +
  geom_histogram(bins = 60, fill = verde, color = "white") +
  geom_vline(xintercept = umbral_gmm, color = rojo, linetype = "dashed", linewidth = 0.9) +
  scale_y_continuous(labels = label_comma()) +
  annotate("text", x = umbral_gmm, y = Inf, label = paste0(" Corte ", CONTAMINACION * 100, "%"),
           hjust = 0, vjust = 1.8, color = rojo, fontface = "bold") +
  labs(title = "GMM: distribución del puntaje de anomalía (-log densidad)",
       subtitle = "A la derecha de la línea roja están las personas con menor densidad (más raras)",
       x = "Puntaje GMM", y = "Personas")
guardar(g_gmm_s, "12_gmm_puntaje.png", 8, 5)

# ---- Incertidumbre de la clasificación ---------------------------------------
g_gmm_u <- ggplot(datos, aes(incert_gmm)) +
  geom_histogram(bins = 50, fill = amarillo, color = "white") +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "GMM: incertidumbre de pertenencia a un componente",
       subtitle = "Valores altos = la persona está entre dos grupos (frontera). No es lo mismo que ser anómala",
       x = "Incertidumbre (1 - probabilidad máxima)", y = "Personas")
guardar(g_gmm_u, "13_gmm_incertidumbre.png", 8, 5)

# ---- PCA (para graficar en 2D) -------------------------------------------------
pca <- prcomp(X)
datos$PC1 <- pca$x[, 1]; datos$PC2 <- pca$x[, 2]
var_pca <- round(100 * pca$sdev^2 / sum(pca$sdev^2), 1)
cargas <- as.data.frame(round(pca$rotation, 3)) %>%
  tibble::rownames_to_column("variable") %>% mutate(variable = etiquetas[variable])
write_csv(cargas, "output/tablas/pca_cargas.csv")

g_gmm_pca <- ggplot(datos, aes(PC1, PC2, color = factor(comp_gmm))) +
  geom_point(alpha = 0.5, size = 0.8) +
  scale_color_viridis_d(name = "Componente\nGMM", option = "turbo") +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 3))) +
  labs(title = "Componentes del GMM sobre el mapa PCA",
       subtitle = paste0("PC1 y PC2 resumen el ", sum(var_pca[1:2]), "% de la variabilidad"),
       x = paste0("Componente 1 (", var_pca[1], "%)"),
       y = paste0("Componente 2 (", var_pca[2], "%)"))
guardar(g_gmm_pca, "14_gmm_mapa_pca.png", 8.5, 5.5)


# =====================================================================
# 4. MÉTODO 2: LOCAL OUTLIER FACTOR (4.3)
#    Idea: compara la densidad local de cada persona con la de sus k
#    vecinos más cercanos. LOF ~ 1 es normal; LOF >> 1 es atípico local.
# =====================================================================
log_msg("=== 4. LOF ===")
t0 <- Sys.time()
lof_k <- lapply(K_LOF_PRUEBA, function(k) lof(X, minPts = k))
names(lof_k) <- as.character(K_LOF_PRUEBA)
datos$score_lof <- lof_k[[as.character(MIN_PTS_LOF)]]
log_msg("LOF listo para k = ", paste(K_LOF_PRUEBA, collapse = ", "), " en ",
        round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s")

# ---- Estabilidad respecto al número de vecinos --------------------------------
base_lof <- marcar(lof_k[[as.character(MIN_PTS_LOF)]])
estab_lof <- bind_rows(lapply(K_LOF_PRUEBA, function(k) {
  f <- marcar(lof_k[[as.character(k)]])
  tibble(k = k, marcadas = sum(f),
         jaccard_vs_k30 = sum(f & base_lof) / sum(f | base_lof),
         spearman_vs_k30 = cor(lof_k[[as.character(k)]], datos$score_lof, method = "spearman"),
         lof_maximo = max(lof_k[[as.character(k)]]))
})) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
write_csv(estab_lof, "output/tablas/lof_estabilidad_k.csv")
print(as.data.frame(estab_lof))

g_lof_k <- ggplot(estab_lof, aes(factor(k), jaccard_vs_k30)) +
  geom_col(fill = verde) +
  geom_text(aes(label = sprintf("%.2f", jaccard_vs_k30)), vjust = -0.4, size = 3.8) +
  scale_y_continuous(limits = c(0, 1.08), expand = c(0, 0)) +
  labs(title = "LOF: estabilidad al cambiar el número de vecinos (k)",
       subtitle = paste0("Coincidencia (Jaccard) del 3% marcado con k = ", MIN_PTS_LOF,
                         ". Cerca de 1 = resultado estable"),
       x = "Vecinos (minPts)", y = "Índice de Jaccard")
guardar(g_lof_k, "20_lof_estabilidad_k.png", 8, 5)

# ---- Distribución del puntaje LOF ------------------------------------------------
umbral_lof <- quantile(datos$score_lof, 1 - CONTAMINACION)
g_lof_s <- ggplot(datos, aes(score_lof)) +
  geom_histogram(bins = 80, fill = verde, color = "white") +
  geom_vline(xintercept = 1, color = "grey30", linetype = "dotted") +
  geom_vline(xintercept = umbral_lof, color = rojo, linetype = "dashed", linewidth = 0.9) +
  coord_cartesian(xlim = c(0.5, quantile(datos$score_lof, 0.999))) +
  scale_y_continuous(labels = label_comma()) +
  annotate("text", x = umbral_lof, y = Inf, label = paste0(" Corte ", CONTAMINACION * 100, "% (LOF = ",
                                                           round(umbral_lof, 2), ")"),
           hjust = 0, vjust = 1.8, color = rojo, fontface = "bold") +
  labs(title = paste0("LOF (k = ", MIN_PTS_LOF, "): distribución del puntaje"),
       subtitle = "LOF ≈ 1: densidad parecida a la de sus vecinos. LOF alto: más aislada que sus vecinos",
       x = "Puntaje LOF", y = "Personas")
guardar(g_lof_s, "21_lof_puntaje.png", 8, 5)

# ---- Mapa PCA con el puntaje LOF -----------------------------------------------------
g_lof_pca <- ggplot(datos %>% arrange(score_lof), aes(PC1, PC2, color = pmin(score_lof, 2.5))) +
  geom_point(alpha = 0.6, size = 0.8) +
  scale_color_gradient(low = gris, high = rojo, name = "LOF\n(tope 2.5)") +
  labs(title = "LOF sobre el mapa PCA",
       subtitle = "Las anomalías locales aparecen en zonas poco densas, no solo en los bordes",
       x = paste0("Componente 1 (", var_pca[1], "%)"), y = paste0("Componente 2 (", var_pca[2], "%)"))
guardar(g_lof_pca, "22_lof_mapa_pca.png", 8.5, 5.5)


# =====================================================================
# 5. MÉTODO 3: DISTANCIA DE MAHALANOBIS ROBUSTA (MCD) (4.4)
#    Idea: distancia de cada persona al centro, teniendo en cuenta la
#    forma de la nube (correlaciones). Se calcula con el estimador MCD
#    (Minimum Covariance Determinant), que no se deja arrastrar por las
#    propias anomalías (a diferencia de la media y covarianza clásicas).
# =====================================================================
log_msg("=== 5. MAHALANOBIS ROBUSTA (MCD) ===")
t0 <- Sys.time()
ajustar_mcd <- function(alpha) {
  tryCatch(robustbase::covMcd(X, alpha = alpha),
           error = function(e) {
             log_msg("covMcd falló (", conditionMessage(e), "); uso MASS::cov.rob")
             MASS::cov.rob(X, method = "mcd")
           })
}
mcd      <- ajustar_mcd(ALPHA_MCD)
mcd_50   <- ajustar_mcd(0.50)     # para el análisis de sensibilidad
log_msg("MCD listo en ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s")

d2_rob   <- mahalanobis(X, center = mcd$center, cov = mcd$cov)
d2_cla   <- mahalanobis(X, center = colMeans(X), cov = cov(X))   # versión clásica
datos$score_mcd <- sqrt(d2_rob)
datos$d_clasica <- sqrt(d2_cla)

# Corte teórico: si los datos fueran normales, d^2 ~ chi-cuadrado con p = 4 g.l.
p <- length(vars)
corte_975 <- sqrt(qchisq(0.975, df = p)); corte_999 <- sqrt(qchisq(0.999, df = p))
tabla_mcd <- tibble(
  criterio = c("Clásica > chi2 (97.5%)", "Robusta > chi2 (97.5%)",
               "Clásica > chi2 (99.9%)", "Robusta > chi2 (99.9%)",
               paste0("Robusta, 3% con mayor distancia (usado en el proyecto)")),
  corte = c(corte_975, corte_975, corte_999, corte_999,
            as.numeric(quantile(datos$score_mcd, 1 - CONTAMINACION))),
  marcadas = c(sum(datos$d_clasica > corte_975), sum(datos$score_mcd > corte_975),
               sum(datos$d_clasica > corte_999), sum(datos$score_mcd > corte_999),
               sum(marcar(datos$score_mcd)))) %>%
  mutate(porcentaje = round(100 * marcadas / n, 2), corte = round(corte, 3))
write_csv(tabla_mcd, "output/tablas/mcd_criterios_corte.csv")
print(as.data.frame(tabla_mcd))

centro_mcd <- tibble(variable = etiquetas[vars],
                     centro_clasico_z = colMeans(X), centro_robusto_z = mcd$center,
                     media_original = attr(X, "scaled:center"),
                     centro_robusto_original = mcd$center * attr(X, "scaled:scale") +
                       attr(X, "scaled:center")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
write_csv(centro_mcd, "output/tablas/mcd_centros.csv")

# ---- Fig: distancia clásica vs robusta (distance-distance plot) -----------------
datos$marca_mcd <- marcar(datos$score_mcd)
g_mcd_dd <- ggplot(datos %>% arrange(marca_mcd), aes(d_clasica, score_mcd, color = marca_mcd)) +
  geom_point(alpha = 0.5, size = 0.8) +
  geom_abline(slope = 1, intercept = 0, color = "grey40", linetype = "dotted") +
  geom_hline(yintercept = corte_975, color = verde, linetype = "dashed") +
  geom_vline(xintercept = corte_975, color = verde, linetype = "dashed") +
  scale_color_manual(values = c(`FALSE` = gris, `TRUE` = rojo),
                     labels = c("Normal", "Marcada (3% mayor)"), name = NULL) +
  labs(title = "Distancia clásica vs. distancia robusta (MCD)",
       subtitle = "Por encima de la diagonal: la distancia robusta es mayor. Líneas verdes: corte chi-cuadrado 97.5%",
       x = "Distancia de Mahalanobis clásica", y = "Distancia de Mahalanobis robusta (MCD)")
guardar(g_mcd_dd, "30_mcd_clasica_vs_robusta.png", 8.5, 5.5)

# ---- Fig: gráfico cuantil-cuantil chi-cuadrado ------------------------------------
qq <- tibble(teorico = qchisq(ppoints(n), df = p), observado = sort(d2_rob))
g_mcd_qq <- ggplot(qq, aes(teorico, observado)) +
  geom_point(alpha = 0.5, size = 0.7, color = verde) +
  geom_abline(slope = 1, intercept = 0, color = rojo, linetype = "dashed") +
  scale_x_log10(labels = label_number(drop0trailing = TRUE)) +
  scale_y_log10(labels = label_number(drop0trailing = TRUE)) +
  labs(title = "QQ-plot: distancias robustas al cuadrado vs. chi-cuadrado (4 g.l.)",
       subtitle = "Escala log-log. Con datos normales, los puntos seguirían la línea roja.\nLa cola que se despega indica más atípicos de los que predice la normalidad",
       x = "Cuantiles teóricos (chi-cuadrado)", y = "Distancia robusta al cuadrado")
guardar(g_mcd_qq, "31_mcd_qqplot.png", 8, 5.5)

# ---- Fig: distribución de la distancia robusta ---------------------------------------
umbral_mcd <- quantile(datos$score_mcd, 1 - CONTAMINACION)
g_mcd_s <- ggplot(datos, aes(score_mcd)) +
  geom_histogram(bins = 70, fill = verde, color = "white") +
  geom_vline(xintercept = corte_975, color = "grey30", linetype = "dotted", linewidth = 0.8) +
  geom_vline(xintercept = umbral_mcd, color = rojo, linetype = "dashed", linewidth = 0.9) +
  coord_cartesian(xlim = c(0, quantile(datos$score_mcd, 0.999))) +
  scale_y_continuous(labels = label_comma()) +
  annotate("text", x = umbral_mcd, y = Inf, label = paste0(" Corte 3% (d = ", round(umbral_mcd, 2), ")"),
           hjust = 0, vjust = 1.8, color = rojo, fontface = "bold") +
  annotate("text", x = corte_975, y = Inf, label = "chi2 97.5% ", hjust = 1, vjust = 1.8, color = "grey30") +
  labs(title = "Distancia de Mahalanobis robusta (MCD): distribución",
       subtitle = "Línea punteada gris: corte teórico bajo normalidad. Línea roja: 3% más lejano (el usado aquí)",
       x = "Distancia robusta", y = "Personas")
guardar(g_mcd_s, "32_mcd_puntaje.png", 8, 5)


# =====================================================================
# 6. COMPARACIÓN DE LOS TRES MÉTODOS (4.5)
# =====================================================================
log_msg("=== 6. COMPARACIÓN ===")

datos <- datos %>%
  mutate(flag_gmm = marcar(score_gmm),
         flag_lof = marcar(score_lof),
         flag_mcd = marcar(score_mcd),
         n_metodos = as.integer(flag_gmm) + as.integer(flag_lof) + as.integer(flag_mcd),
         consenso  = n_metodos >= 2)

resumen_metodos <- tibble(
  metodo = c("GMM", "LOF", "Mahalanobis robusta (MCD)", "Consenso (>= 2 métodos)",
             "Los 3 métodos a la vez"),
  marcadas = c(sum(datos$flag_gmm), sum(datos$flag_lof), sum(datos$flag_mcd),
               sum(datos$consenso), sum(datos$n_metodos == 3)),
  porcentaje = round(100 * marcadas / n, 2),
  umbral = round(c(umbral_gmm, umbral_lof, umbral_mcd, NA, NA), 3))
write_csv(resumen_metodos, "output/tablas/resumen_metodos.csv")
print(as.data.frame(resumen_metodos))

# ---- 6.1 Coincidencia entre métodos (Jaccard) y correlación de rangos ------------
banderas <- datos %>% select(GMM = flag_gmm, LOF = flag_lof, MCD = flag_mcd)
jaccard <- outer(names(banderas), names(banderas), Vectorize(function(a, b)
  sum(banderas[[a]] & banderas[[b]]) / sum(banderas[[a]] | banderas[[b]])))
dimnames(jaccard) <- list(names(banderas), names(banderas))
write_csv(as.data.frame(round(jaccard, 3)) %>% tibble::rownames_to_column("metodo"),
          "output/tablas/coincidencia_jaccard.csv")

puntajes <- datos %>% select(GMM = score_gmm, LOF = score_lof, MCD = score_mcd)
spear <- cor(puntajes, method = "spearman")
write_csv(as.data.frame(round(spear, 3)) %>% tibble::rownames_to_column("metodo"),
          "output/tablas/correlacion_rangos_spearman.csv")

mat_larga <- function(m, tipo) as.data.frame(as.table(m)) %>% mutate(tipo = tipo)
g_jac <- ggplot(bind_rows(mat_larga(jaccard, "Coincidencia de las marcas (Jaccard)"),
                          mat_larga(spear, "Correlación de rangos de los puntajes (Spearman)")),
                aes(Var1, Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Freq)), size = 4.2) +
  facet_wrap(~ tipo) +
  scale_fill_gradient(low = "white", high = verde, limits = c(0, 1), name = NULL) +
  labs(title = "¿Qué tanto se parecen los tres métodos?",
       subtitle = "Los métodos miran el problema desde ángulos distintos: se parecen, pero no son lo mismo",
       x = NULL, y = NULL) + theme(panel.grid = element_blank())
guardar(g_jac, "40_coincidencia_metodos.png", 10, 4.5)

# ---- 6.2 Combinaciones de métodos ------------------------------------------------------
combinaciones <- datos %>% filter(n_metodos > 0) %>%
  mutate(combo = paste0(ifelse(flag_gmm, "GMM + ", ""), ifelse(flag_lof, "LOF + ", ""),
                        ifelse(flag_mcd, "MCD + ", "")),
         combo = sub(" \\+ $", "", combo)) %>%
  count(combo, n_metodos) %>% arrange(desc(n))
write_csv(combinaciones, "output/tablas/combinaciones_metodos.csv")
g_comb <- ggplot(combinaciones, aes(reorder(combo, n), n, fill = factor(n_metodos))) +
  geom_col() + geom_text(aes(label = comma(n)), hjust = -0.15, size = 3.6) +
  coord_flip() + scale_fill_manual(values = col_consenso, name = "Métodos") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "¿Qué combinaciones de métodos marcan a las mismas personas?",
       subtitle = "Naranja y rojo = anomalías de consenso (2 o 3 métodos)", x = NULL, y = "Personas")
guardar(g_comb, "41_combinaciones_metodos.png", 8.5, 5)

# ---- 6.3 Confirmación cruzada: ¿cada método es respaldado por los otros dos? -----------
confirmacion <- bind_rows(lapply(c("gmm", "lof", "mcd"), function(m) {
  otros <- setdiff(c("gmm", "lof", "mcd"), m)
  f <- datos[[paste0("flag_", m)]]
  o1 <- datos[[paste0("flag_", otros[1])]]; o2 <- datos[[paste0("flag_", otros[2])]]
  tibble(metodo = toupper(m), marcadas = sum(f),
         confirmadas_por_otro = sum(f & (o1 | o2)),
         pct_confirmadas_por_otro = round(100 * sum(f & (o1 | o2)) / sum(f), 1),
         pct_confirmadas_por_ambos = round(100 * sum(f & o1 & o2) / sum(f), 1))
}))
write_csv(confirmacion, "output/tablas/confirmacion_cruzada.csv")
print(as.data.frame(confirmacion))

# ---- 6.4 ¿Las anomalías multivariadas se verían con reglas univariadas? ----------------
atip_uni <- function(x) { q <- quantile(x, c(.25, .75)); i <- diff(q); x < q[1] - 1.5*i | x > q[2] + 1.5*i }
datos$atip_univariado <- Reduce(`|`, lapply(vars, function(v) atip_uni(datos[[v]])))
tab_uni <- datos %>% filter(consenso) %>%
  summarise(anomalias_consenso = n(),
            tambien_atipicas_univariadas = sum(atip_univariado),
            solo_visibles_en_conjunto = sum(!atip_univariado)) %>%
  mutate(pct_solo_en_conjunto = round(100 * solo_visibles_en_conjunto / anomalias_consenso, 1))
write_csv(tab_uni, "output/tablas/univariado_vs_multivariado.csv")
print(as.data.frame(tab_uni))

# ---- 6.5 Sensibilidad ----------------------------------------------------------------------
log_msg("Análisis de sensibilidad...")
sens_cont <- bind_rows(lapply(c(0.01, 0.03, 0.05), function(cc) {
  k <- marcar(datos$score_gmm, cc) + marcar(datos$score_lof, cc) + marcar(datos$score_mcd, cc)
  tibble(escenario = paste0("Contaminación ", cc * 100, "%"),
         marcadas_por_metodo = sum(marcar(datos$score_gmm, cc)),
         consenso = sum(k >= 2), los_tres_a_la_vez = sum(k == 3), jaccard = NA_real_)
}))

# GMM más simple (6 componentes)
gmm6 <- Mclust(X, G = 6, verbose = FALSE)
s_gmm6 <- -dens(data = X, modelName = gmm6$modelName, parameters = gmm6$parameters, logarithm = TRUE)
f6 <- marcar(s_gmm6)
sens_gmm <- tibble(escenario = paste0("GMM ", gmm$G, " comp. vs GMM 6 comp. (Jaccard)"),
                   marcadas_por_metodo = sum(datos$flag_gmm), consenso = NA_integer_,
                   los_tres_a_la_vez = NA_integer_,
                   jaccard = sum(datos$flag_gmm & f6) / sum(datos$flag_gmm | f6))
# LOF con k = 10 y k = 100
sens_lof <- estab_lof %>% filter(k %in% c(10, 100)) %>%
  transmute(escenario = paste0("LOF k=30 vs k=", k, " (Jaccard)"), marcadas_por_metodo = marcadas,
            consenso = NA_integer_, los_tres_a_la_vez = NA_integer_, jaccard = jaccard_vs_k30)
# MCD con alpha = 0.5
s_mcd50 <- sqrt(mahalanobis(X, center = mcd_50$center, cov = mcd_50$cov))
f50 <- marcar(s_mcd50)
sens_mcd <- tibble(escenario = paste0("MCD alpha=", ALPHA_MCD, " vs alpha=0.5 (Jaccard)"),
                   marcadas_por_metodo = sum(datos$flag_mcd), consenso = NA_integer_,
                   los_tres_a_la_vez = NA_integer_,
                   jaccard = sum(datos$flag_mcd & f50) / sum(datos$flag_mcd | f50))
sensibilidad <- bind_rows(sens_cont, sens_gmm, sens_lof, sens_mcd) %>%
  mutate(jaccard = round(jaccard, 3))
write_csv(sensibilidad, "output/tablas/sensibilidad.csv")
print(as.data.frame(sensibilidad))

g_sens <- sensibilidad %>% filter(!is.na(jaccard)) %>%
  ggplot(aes(reorder(escenario, jaccard), jaccard)) +
  geom_col(fill = verde) + geom_text(aes(label = sprintf("%.2f", jaccard)), hjust = -0.2, size = 3.8) +
  coord_flip() + scale_y_continuous(limits = c(0, 1.08), expand = c(0, 0)) +
  labs(title = "Sensibilidad: ¿cambia mucho el resultado si cambio un parámetro?",
       subtitle = "Jaccard entre la configuración final y una alternativa (cerca de 1 = más estable)",
       x = NULL, y = "Índice de Jaccard")
guardar(g_sens, "42_sensibilidad.png", 10, 4.8)

# ---- 6.6 Curvas de puntajes ordenados y mapa PCA con consenso ---------------------------
curvas <- datos %>% select(GMM = score_gmm, LOF = score_lof, `Mahalanobis (MCD)` = score_mcd) %>%
  pivot_longer(everything(), names_to = "metodo", values_to = "puntaje") %>%
  group_by(metodo) %>% arrange(desc(puntaje), .by_group = TRUE) %>%
  mutate(posicion = row_number()) %>% ungroup()
umbrales_pos <- tibble(metodo = c("GMM", "LOF", "Mahalanobis (MCD)"),
                       posicion = ceiling(CONTAMINACION * n))
g_curvas <- ggplot(curvas %>% filter(posicion <= 2500), aes(posicion, puntaje)) +
  geom_line(color = verde, linewidth = 0.9) +
  geom_vline(data = umbrales_pos, aes(xintercept = posicion), color = rojo, linetype = "dashed") +
  facet_wrap(~ metodo, scales = "free_y") +
  scale_x_continuous(labels = label_comma()) +
  labs(title = "Puntaje de anomalía de cada método (las 2,500 personas más raras)",
       subtitle = paste0("Línea roja: corte del ", CONTAMINACION * 100, "% (unas ", ceiling(CONTAMINACION * n),
                         " personas). Los puntajes caen rápido y luego se aplanan"),
       x = "Posición (de más a menos anómala)", y = "Puntaje")
guardar(g_curvas, "43_curvas_puntajes.png", 11, 4.5)

g_pca_cons <- ggplot(datos %>% arrange(n_metodos),
                     aes(PC1, PC2, color = factor(n_metodos), size = n_metodos > 0)) +
  geom_point(alpha = 0.6) +
  scale_color_manual(values = col_consenso, name = "Métodos que\nla marcan") +
  scale_size_manual(values = c(`FALSE` = 0.6, `TRUE` = 1.7), guide = "none") +
  labs(title = "Mapa de las personas (PCA) y anomalías por consenso",
       subtitle = "Resumen en 2 dimensiones de 4 variables: algunas anomalías parecen estar dentro de la nube\nporque se alejan en dimensiones que este gráfico no muestra",
       x = paste0("Componente 1 (", var_pca[1], "% de la varianza)"),
       y = paste0("Componente 2 (", var_pca[2], "% de la varianza)"))
guardar(g_pca_cons, "44_mapa_pca_consenso.png", 8.5, 5.8)

# Mapa PCA de cada método por separado (3 paneles)
pca_met <- datos %>% select(PC1, PC2, GMM = flag_gmm, LOF = flag_lof, `MCD` = flag_mcd) %>%
  pivot_longer(c(GMM, LOF, MCD), names_to = "metodo", values_to = "marcada")
g_pca_met <- ggplot(pca_met %>% arrange(marcada), aes(PC1, PC2, color = marcada, size = marcada)) +
  geom_point(alpha = 0.6) + facet_wrap(~ metodo) +
  scale_color_manual(values = c(`FALSE` = gris, `TRUE` = rojo), guide = "none") +
  scale_size_manual(values = c(`FALSE` = 0.4, `TRUE` = 1.3), guide = "none") +
  labs(title = "Qué marca cada método sobre el mismo mapa PCA",
       subtitle = "Cada método marca zonas distintas de la nube: por eso se combinan en un consenso",
       x = "Componente 1", y = "Componente 2")
guardar(g_pca_met, "45_mapa_pca_por_metodo.png", 11, 4.5)


# =====================================================================
# 7. INTERPRETACIÓN DE LAS ANOMALÍAS DETECTADAS (4.6)
# =====================================================================
log_msg("=== 7. INTERPRETACIÓN ===")

# ---- 7.1 Rasgo dominante: en qué variable se aleja más del promedio --------------------
rasgo_lab <- c(edad_alto = "Edad muy alta", edad_bajo = "Edad muy baja",
               aestudio_alto = "Muchos años de estudio", aestudio_bajo = "Pocos años de estudio",
               log_ylab_alto = "Ingreso muy alto", log_ylab_bajo = "Ingreso muy bajo",
               tothrs_alto = "Jornada excesiva", tothrs_bajo = "Jornada muy corta")
dominante <- apply(abs(z), 1, which.max)
signo     <- z[cbind(seq_len(n), dominante)] > 0
clave     <- paste0(vars[dominante], ifelse(signo, "_alto", "_bajo"))
datos$rasgo <- ifelse(datos$n_metodos == 0, "Sin anomalía", unname(rasgo_lab[clave]))

# ---- 7.2 Tablas por grupo ---------------------------------------------------------------
resumir <- function(df, var) df %>% group_by({{ var }}) %>%
  summarise(personas = n(), anomalias = sum(consenso),
            porcentaje = round(100 * mean(consenso), 2), .groups = "drop")

por_depto <- resumir(datos, depto_nombre) %>% arrange(desc(porcentaje))
por_area  <- resumir(datos, area_nombre)
por_sexo  <- resumir(datos, sexo_nombre)
write_csv(por_depto, "output/tablas/anomalias_por_departamento.csv")
write_csv(por_area,  "output/tablas/anomalias_por_area.csv")
write_csv(por_sexo,  "output/tablas/anomalias_por_sexo.csv")

# Pruebas estadísticas: ¿las diferencias son reales o ruido?
p_area  <- prop.test(table(datos$area_nombre, datos$consenso)[, c("TRUE", "FALSE")])$p.value
p_sexo  <- prop.test(table(datos$sexo_nombre, datos$consenso)[, c("TRUE", "FALSE")])$p.value
p_depto <- suppressWarnings(chisq.test(table(datos$depto_nombre, datos$consenso))$p.value)
pruebas <- tibble(comparacion = c("Urbana vs Rural", "Hombre vs Mujer", "Entre los 9 departamentos"),
                  prueba = c("Prueba de proporciones", "Prueba de proporciones", "Chi-cuadrado de independencia"),
                  p_valor = c(p_area, p_sexo, p_depto),
                  conclusion = ifelse(c(p_area, p_sexo, p_depto) < 0.05,
                                      "Diferencia significativa (p < 0.05)", "Sin evidencia de diferencia")) %>%
  mutate(p_valor = signif(p_valor, 3))
write_csv(pruebas, "output/tablas/pruebas_estadisticas.csv")
print(as.data.frame(pruebas))

perfiles <- datos %>% filter(consenso) %>% count(rasgo, name = "personas") %>%
  mutate(porcentaje = round(100 * personas / sum(personas), 1)) %>% arrange(desc(personas))
write_csv(perfiles, "output/tablas/perfiles_consenso.csv")

comparacion <- datos %>%
  group_by(grupo = ifelse(consenso, "Anomalía (consenso)", "Normal")) %>%
  summarise(personas = n(), edad = mean(edad), anios_estudio = mean(aestudio),
            ingreso_mediano = median(ylab), ingreso_promedio = mean(ylab),
            horas_promedio = mean(tothrs), ingreso_hora_mediano = median(ingreso_hora),
            pct_rural = 100 * mean(area_nombre == "Rural"), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
write_csv(comparacion, "output/tablas/comparacion_normal_vs_anomalo.csv")
print(as.data.frame(comparacion))

top20 <- datos %>% filter(consenso) %>%
  mutate(score_total = rank(score_gmm) + rank(score_lof) + rank(score_mcd)) %>%
  arrange(desc(score_total)) %>% head(20) %>%
  transmute(depto = depto_nombre, area = area_nombre, sexo = sexo_nombre, edad, aestudio,
            ingreso_bs = round(ylab, 1), horas = tothrs, ingreso_hora = round(ingreso_hora, 1),
            rasgo, n_metodos)
write_csv(top20, "output/tablas/top20_anomalias.csv")

# Perfil medio (z) de cada tipo de anomalía
perfil_z <- cbind(rasgo = datos$rasgo, z)[datos$consenso, ] %>%
  group_by(rasgo) %>% summarise(across(everything(), mean), personas = n(), .groups = "drop")
write_csv(perfil_z %>% mutate(across(where(is.numeric), ~ round(.x, 2))),
          "output/tablas/perfil_z_por_tipo_anomalia.csv")

# ---- 7.3 Figuras de interpretación -----------------------------------------------------------
# Fig 50: ingreso vs horas
g50 <- ggplot(datos %>% arrange(n_metodos), aes(tothrs, ylab, color = factor(n_metodos))) +
  geom_point(alpha = 0.55, size = 0.9) +
  scale_y_log10(labels = label_comma()) +
  scale_color_manual(values = col_consenso, name = "Métodos que\nla marcan") +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 3))) +
  labs(title = "Ingreso laboral vs. horas trabajadas",
       subtitle = "Los ingresos muy bajos y las jornadas excesivas concentran a las anomalías",
       x = "Horas trabajadas por semana", y = "Ingreso laboral mensual (Bs, escala log)")
guardar(g50, "50_ingreso_vs_horas.png", 8.5, 5.5)

# Fig 51: edad vs años de estudio
g51 <- ggplot(datos %>% arrange(n_metodos), aes(edad, aestudio, color = factor(n_metodos))) +
  geom_jitter(alpha = 0.5, size = 0.9, width = 0.3, height = 0.3) +
  scale_color_manual(values = col_consenso, name = "Métodos que\nla marcan") +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 3))) +
  labs(title = "Edad vs. años de estudio", subtitle = "Las anomalías por edad aparecen en los extremos de la pirámide",
       x = "Edad (años)", y = "Años de estudio")
guardar(g51, "51_edad_vs_estudio.png", 8.5, 5.5)

# Fig 52: por departamento
g52 <- ggplot(por_depto, aes(reorder(depto_nombre, porcentaje), porcentaje)) +
  geom_col(fill = verde) +
  geom_hline(yintercept = 100 * mean(datos$consenso), color = rojo, linetype = "dashed") +
  geom_text(aes(label = paste0(porcentaje, "%  (", anomalias, ")")), hjust = -0.1, size = 3.5) +
  coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Anomalías (consenso) por departamento",
       subtitle = "Línea roja: porcentaje promedio nacional. Entre paréntesis: número de personas",
       x = NULL, y = "% de personas ocupadas del departamento")
guardar(g52, "52_anomalias_departamento.png", 8.5, 5)

# Fig 53: área y sexo
area_sexo <- bind_rows(por_area %>% transmute(grupo = as.character(area_nombre), porcentaje, tipo = "Área"),
                       por_sexo %>% transmute(grupo = as.character(sexo_nombre), porcentaje, tipo = "Sexo"))
g53 <- ggplot(area_sexo, aes(grupo, porcentaje, fill = tipo)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(porcentaje, "%")), vjust = -0.4, size = 4) +
  facet_wrap(~ tipo, scales = "free_x") +
  scale_fill_manual(values = c(Área = verde, Sexo = amarillo), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Anomalías (consenso) según área y sexo",
       subtitle = paste0("Área: ", tolower(pruebas$conclusion[1]), ". Sexo: ", tolower(pruebas$conclusion[2])),
       x = NULL, y = "% de personas ocupadas")
guardar(g53, "53_anomalias_area_sexo.png", 8, 4.8)

# Fig 54: tipos de anomalía
g54 <- ggplot(perfiles, aes(reorder(rasgo, personas), personas)) +
  geom_col(fill = rojo) +
  geom_text(aes(label = paste0(personas, "  (", porcentaje, "%)")), hjust = -0.1, size = 3.6) +
  coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "¿Por qué son anómalas estas personas?",
       subtitle = "Rasgo en el que más se alejan del promedio (solo anomalías de consenso)",
       x = NULL, y = "Personas")
guardar(g54, "54_tipos_anomalia.png", 8.5, 5)

# Fig 55: normales vs anomalías
comp_long <- cbind(consenso = datos$consenso, z) %>%
  pivot_longer(-consenso, names_to = "variable", values_to = "z") %>%
  mutate(grupo = ifelse(consenso, "Anomalía", "Normal"),
         variable = factor(etiquetas[variable], levels = etiquetas))
g55 <- ggplot(comp_long, aes(grupo, z, fill = grupo)) +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.3) +
  facet_wrap(~ variable, nrow = 1) +
  scale_fill_manual(values = c(Normal = gris, Anomalía = rojo), guide = "none") +
  labs(title = "Normales vs. anomalías en las cuatro variables",
       subtitle = "Valores estandarizados (0 = promedio)", x = NULL, y = "Desviaciones estándar")
guardar(g55, "55_normal_vs_anomalia.png", 11, 4.8)

# Fig 56: mapa de calor del perfil de cada tipo de anomalía
pz_long <- perfil_z %>% select(-personas) %>%
  pivot_longer(-rasgo, names_to = "variable", values_to = "z_medio") %>%
  mutate(variable = factor(etiquetas[variable], levels = etiquetas))
g56 <- ggplot(pz_long, aes(variable, reorder(rasgo, z_medio), fill = z_medio)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.1f", round(z_medio, 1) + 0)), size = 3.5) +
  scale_fill_gradient2(low = rojo, mid = "white", high = verde, midpoint = 0, name = "Media\nestandarizada") +
  labs(title = "Perfil medio de cada tipo de anomalía",
       subtitle = "Filas: tipo de anomalía de consenso. Columnas: variables (0 = promedio)",
       x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 20, hjust = 1))
guardar(g56, "56_perfil_tipos_anomalia.png", 9, 5)

# Fig 57: ingreso por hora, normales vs anomalías
g57 <- ggplot(datos, aes(ingreso_hora, fill = ifelse(consenso, "Anomalía", "Normal"))) +
  geom_density(alpha = 0.6, color = NA) +
  scale_x_log10(labels = label_comma()) +
  scale_fill_manual(values = c(Normal = verde, Anomalía = rojo), name = NULL) +
  labs(title = "Ingreso por hora trabajada: normales vs. anomalías",
       subtitle = "Escala logarítmica. Las anomalías se concentran en ingresos por hora extremadamente bajos",
       x = "Bs por hora trabajada (escala log)", y = "Densidad")
guardar(g57, "57_ingreso_hora.png", 8.5, 5)


# =====================================================================
# 8. EXPORTACIÓN DE RESULTADOS
# =====================================================================
log_msg("=== 8. EXPORTACIÓN ===")

resultados <- datos %>%
  mutate(id = row_number()) %>%
  select(id, folio, nro, depto_nombre, area_nombre, sexo_nombre, edad, aestudio,
         ylab, tothrs, ingreso_hora, score_gmm, score_lof, score_mcd,
         flag_gmm, flag_lof, flag_mcd, n_metodos, consenso, rasgo, PC1, PC2, factor,
         comp_gmm, incert_gmm, d_clasica, atip_univariado)
write_csv(resultados, "output/resultados_anomalias.csv")
write_csv(resultados, "dashboard/resultados_anomalias.csv")   # lo lee el dashboard

saveRDS(list(gmm_modelo = gmm$modelName, gmm_G = gmm$G, gmm_bic = gmm$bic,
             contaminacion = CONTAMINACION, minPts = MIN_PTS_LOF, alpha_mcd = ALPHA_MCD,
             varianza_pca = var_pca, n = n, semilla = SEMILLA),
        "output/parametros_modelo.rds")

capture.output(sessionInfo(), file = "output/session_info.txt")

# ---- Resumen final en consola y en la bitácora ----------------------------------------------
log_msg(strrep("-", 60))
log_msg("RESUMEN FINAL")
log_msg("Personas analizadas: ", format(n, big.mark = ","))
log_msg("GMM: ", gmm$modelName, " con ", gmm$G, " componentes")
log_msg("Marcadas por método (3%): GMM=", sum(datos$flag_gmm), " LOF=", sum(datos$flag_lof),
        " MCD=", sum(datos$flag_mcd))
log_msg("Anomalías de consenso (>= 2 métodos): ", sum(datos$consenso),
        " (", round(100 * mean(datos$consenso), 2), "%)")
log_msg("Marcadas por los 3 métodos: ", sum(datos$n_metodos == 3))
log_msg("Rural: ", por_area$porcentaje[por_area$area_nombre == "Rural"], "% | Urbana: ",
        por_area$porcentaje[por_area$area_nombre == "Urbana"], "%")
log_msg("Figuras generadas: ", length(list.files("output/figuras", pattern = "png$")),
        " | Tablas: ", length(list.files("output/tablas", pattern = "csv$")))
log_msg("Tiempo total: ", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 1), " min")
cat("\nListo. Revisa las carpetas output/figuras, output/tablas y el archivo ",
    ARCHIVO_LOG, "\n", sep = "")
