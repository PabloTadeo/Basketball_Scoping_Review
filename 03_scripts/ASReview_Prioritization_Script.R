# =============================================================================
# SCRIPT DE PRIORIZACIÓN DE ARTÍCULOS PARA SCOPING REVIEW
# Tema: IA y Sensores en Rendimiento Físico y Prevención de Lesiones en Baloncesto
# Autor: Pablo Tadeo Ríos-Gallardi
# =============================================================================

# -----------------------------------------------------------------------------
# 1. CARGAR LIBRERÍAS
# -----------------------------------------------------------------------------
if (!require("tidyverse")) install.packages("tidyverse", repos = "https://cran.rstudio.com/")
library(tidyverse)

# -----------------------------------------------------------------------------
# 2. DEFINIR PALABRAS CLAVE Y PUNTAJES
# -----------------------------------------------------------------------------

# Criterios de INCLUSIÓN (suman puntos)
# Formato: lista con palabra clave y puntaje asociado

keywords_inclusion <- list(
  # --- Inteligencia Artificial y Machine Learning (Alto peso: +3) ---
  list(pattern = "machine learning", score = 3),
  list(pattern = "aprendizaje automático", score = 3),
  list(pattern = "deep learning", score = 3),
  list(pattern = "aprendizaje profundo", score = 3),
  list(pattern = "artificial intelligence", score = 3),
  list(pattern = "inteligencia artificial", score = 3),
  list(pattern = "neural network", score = 3),
  list(pattern = "red neuronal", score = 3),
  list(pattern = "\\byolo\\b", score = 3),
  list(pattern = "\\blstm\\b", score = 3),
  list(pattern = "\\bcnn\\b", score = 3),
  list(pattern = "convolutional neural", score = 3),
  list(pattern = "recurrent neural", score = 3),
  list(pattern = "random forest", score = 2),
  list(pattern = "support vector", score = 2),
  list(pattern = "\\bsvm\\b", score = 2),
  list(pattern = "gradient boosting", score = 2),
  list(pattern = "\\bxgboost\\b", score = 2),
  
  # --- Computer Vision y Pose Estimation (Alto peso: +3) ---
  list(pattern = "computer vision", score = 3),
  list(pattern = "visión por computador", score = 3),
  list(pattern = "pose estimation", score = 3),
  list(pattern = "estimación de pose", score = 3),
  list(pattern = "markerless", score = 3),
  list(pattern = "marker-less", score = 3),
  list(pattern = "sin marcadores", score = 3),
  list(pattern = "motion capture", score = 3),
  list(pattern = "captura de movimiento", score = 3),
  list(pattern = "\\bopencap\\b", score = 3),
  list(pattern = "deeplabcut", score = 3),
  list(pattern = "\\bopenpose\\b", score = 3),
  list(pattern = "mediapipe", score = 3),
  list(pattern = "skeleton tracking", score = 3),
  list(pattern = "body tracking", score = 3),
  list(pattern = "joint angle", score = 2),
  list(pattern = "ángulo articular", score = 2),
  list(pattern = "kinematics", score = 2),
  list(pattern = "cinemática", score = 2),
  
  # --- Wearables y Sensores (Peso medio-alto: +2 a +3) ---
  list(pattern = "\\bwearable", score = 3),
  list(pattern = "\\bimu\\b", score = 3),
  list(pattern = "inertial measurement", score = 3),
  list(pattern = "unidad de medición inercial", score = 3),
  list(pattern = "acceleromet", score = 2),
  list(pattern = "acelerómetro", score = 2),
  list(pattern = "gyroscop", score = 2),
  list(pattern = "giroscopio", score = 2),
  list(pattern = "\\bgps\\b", score = 2),
  list(pattern = "global positioning", score = 2),
  list(pattern = "heart rate monitor", score = 2),
  list(pattern = "monitor de frecuencia", score = 2),
  list(pattern = "force plate", score = 2),
  list(pattern = "plataforma de fuerza", score = 2),
  list(pattern = "pressure sensor", score = 2),
  list(pattern = "sensor de presión", score = 2),
  list(pattern = "smart insole", score = 2),
  list(pattern = "plantilla inteligente", score = 2),
  list(pattern = "\\bsensor", score = 2),
  
  # --- Biomecánica (Peso medio: +2) ---
  list(pattern = "biomechanic", score = 2),
  list(pattern = "biomecánica", score = 2),
  list(pattern = "kinetic", score = 2),
  list(pattern = "cinética", score = 2),
  list(pattern = "ground reaction force", score = 2),
  list(pattern = "fuerza de reacción", score = 2),
  list(pattern = "\\bgrf\\b", score = 2),
  list(pattern = "joint moment", score = 2),
  list(pattern = "momento articular", score = 2),
  list(pattern = "muscle activation", score = 2),
  list(pattern = "activación muscular", score = 2),
  list(pattern = "\\bemg\\b", score = 2),
  list(pattern = "electromyograph", score = 2),
  list(pattern = "electromiografía", score = 2),
  
  # --- Carga de Entrenamiento (Peso medio-alto: +2 a +3) ---
  list(pattern = "training load", score = 3),
  list(pattern = "carga de entrenamiento", score = 3),
  list(pattern = "\\bworkload\\b", score = 3),
  list(pattern = "carga de trabajo", score = 3),
  list(pattern = "load monitoring", score = 3),
  list(pattern = "monitorización de carga", score = 3),
  list(pattern = "external load", score = 2),
  list(pattern = "carga externa", score = 2),
  list(pattern = "internal load", score = 2),
  list(pattern = "carga interna", score = 2),
  list(pattern = "player load", score = 2),
  list(pattern = "\\brpe\\b", score = 2),
  list(pattern = "perceived exertion", score = 2),
  list(pattern = "esfuerzo percibido", score = 2),
  list(pattern = "acute:chronic", score = 2),
  list(pattern = "\\bacwr\\b", score = 2),
  
  # --- Baloncesto y Contexto Deportivo (Peso alto: +3) ---
  list(pattern = "basketball", score = 3),
  list(pattern = "baloncesto", score = 3),
  list(pattern = "\\bnba\\b", score = 2),
  list(pattern = "\\bncaa\\b", score = 2),
  list(pattern = "\\bfiba\\b", score = 2),
  
  # --- Prevención de Lesiones (Peso alto: +3) ---
  list(pattern = "injury prevention", score = 3),
  list(pattern = "prevención de lesiones", score = 3),
  list(pattern = "injury risk", score = 3),
  list(pattern = "riesgo de lesión", score = 3),
  list(pattern = "injury prediction", score = 3),
  list(pattern = "predicción de lesiones", score = 3),
  list(pattern = "\\bacl\\b", score = 2),
  list(pattern = "anterior cruciate", score = 2),
  list(pattern = "ligamento cruzado", score = 2),
  list(pattern = "ankle sprain", score = 2),
  list(pattern = "esguince de tobillo", score = 2),
  list(pattern = "hamstring", score = 2),
  list(pattern = "isquiotibial", score = 2),
  list(pattern = "patellar", score = 2),
  list(pattern = "rotuliano", score = 2),
  list(pattern = "overuse injury", score = 2),
  list(pattern = "lesión por sobreuso", score = 2),
  
  # --- Análisis de Salto y Aterrizaje (Peso alto: +3) ---
  list(pattern = "jump performance", score = 3),
  list(pattern = "rendimiento de salto", score = 3),
  list(pattern = "vertical jump", score = 3),
  list(pattern = "salto vertical", score = 3),
  list(pattern = "countermovement jump", score = 3),
  list(pattern = "\\bcmj\\b", score = 3),
  list(pattern = "drop jump", score = 2),
  list(pattern = "landing mechanic", score = 3),
  list(pattern = "mecánica de aterrizaje", score = 3),
  list(pattern = "landing technique", score = 3),
  list(pattern = "técnica de aterrizaje", score = 3),
  list(pattern = "jump-landing", score = 3),
  list(pattern = "cutting maneuver", score = 2),
  list(pattern = "change of direction", score = 2),
  list(pattern = "cambio de dirección", score = 2),
  list(pattern = "\\bcod\\b", score = 2),
  
  # --- Fuerza y Acondicionamiento (Peso medio: +2) ---
  list(pattern = "strength and conditioning", score = 2),
  list(pattern = "\\bs&c\\b", score = 2),
  list(pattern = "fuerza y acondicionamiento", score = 2),
  list(pattern = "resistance training", score = 2),
  list(pattern = "entrenamiento de fuerza", score = 2),
  list(pattern = "neuromuscular training", score = 2),
  list(pattern = "entrenamiento neuromuscular", score = 2),
  list(pattern = "plyometric", score = 2),
  list(pattern = "pliométrico", score = 2),
  list(pattern = "physical performance", score = 2),
  list(pattern = "rendimiento físico", score = 2),
  list(pattern = "athletic performance", score = 2),
  list(pattern = "rendimiento atlético", score = 2)
)

# Criterios de EXCLUSIÓN (restan puntos)
keywords_exclusion <- list(
  # --- Tecnología no relevante (Alto peso negativo: -5) ---
  list(pattern = "\\bdrone", score = -5),
  list(pattern = "\\buav\\b", score = -5),
  list(pattern = "unmanned aerial", score = -5),
  list(pattern = "satellite", score = -5),
  list(pattern = "satélite", score = -5),
  list(pattern = "remote sensing", score = -5),
  list(pattern = "teledetección", score = -5),
  list(pattern = "military surveillance", score = -5),
  list(pattern = "vigilancia militar", score = -5),
  list(pattern = "border security", score = -5),
  list(pattern = "seguridad fronteriza", score = -5),
  list(pattern = "autonomous vehicle", score = -4),
  list(pattern = "vehículo autónomo", score = -4),
  list(pattern = "self-driving", score = -4),
  list(pattern = "traffic monitoring", score = -4),
  list(pattern = "monitoreo de tráfico", score = -4),
  
  # --- Economía y Finanzas (Alto peso negativo: -5) ---
  list(pattern = "stock market", score = -5),
  list(pattern = "mercado de valores", score = -5),
  list(pattern = "financial prediction", score = -5),
  list(pattern = "predicción financiera", score = -5),
  list(pattern = "cryptocurrency", score = -5),
  list(pattern = "criptomoneda", score = -5),
  list(pattern = "blockchain", score = -4),
  list(pattern = "trading algorithm", score = -5),
  list(pattern = "algoritmo de trading", score = -5),
  list(pattern = "economic forecast", score = -5),
  list(pattern = "pronóstico económico", score = -5),
  
  # --- Baloncesto sin componente físico/tecnológico (Peso negativo: -3) ---
  list(pattern = "game strategy", score = -3),
  list(pattern = "estrategia de juego", score = -3),
  list(pattern = "tactical analysis", score = -3),
  list(pattern = "análisis táctico", score = -3),
  list(pattern = "play-by-play", score = -3),
  list(pattern = "jugada por jugada", score = -3),
  list(pattern = "scoring prediction", score = -3),
  list(pattern = "predicción de puntuación", score = -3),
  list(pattern = "win probability", score = -3),
  list(pattern = "probabilidad de victoria", score = -3),
  list(pattern = "fantasy basketball", score = -4),
  list(pattern = "fantasy sports", score = -4),
  list(pattern = "betting", score = -4),
  list(pattern = "apuestas", score = -4),
  list(pattern = "box score", score = -2),
  list(pattern = "player ranking", score = -2),
  list(pattern = "draft prediction", score = -3),
  
  # --- Otros temas no relevantes ---
  list(pattern = "agriculture", score = -4),
  list(pattern = "agricultura", score = -4),
  list(pattern = "crop yield", score = -4),
  list(pattern = "rendimiento de cultivos", score = -4),
  list(pattern = "\\bsoil\\b", score = -3),
  list(pattern = "\\bsuelo\\b", score = -3),
  list(pattern = "wildlife", score = -4),
  list(pattern = "vida silvestre", score = -4),
  list(pattern = "marine biology", score = -4),
  list(pattern = "biología marina", score = -4),
  list(pattern = "ocean", score = -3),
  list(pattern = "océano", score = -3),
  list(pattern = "climate change", score = -3),
  list(pattern = "cambio climático", score = -3),
  list(pattern = "weather forecast", score = -3),
  list(pattern = "pronóstico del tiempo", score = -3)
)

# -----------------------------------------------------------------------------
# 3. FUNCIÓN DE SCORING
# -----------------------------------------------------------------------------

calculate_score <- function(text, keywords_list) {
  total_score <- 0
  
  for (kw in keywords_list) {
    if (str_detect(text, regex(kw$pattern, ignore_case = TRUE))) {
      total_score <- total_score + kw$score
    }
  }
  
  return(total_score)
}

# -----------------------------------------------------------------------------
# 4. CARGAR Y PROCESAR DATOS
# -----------------------------------------------------------------------------

# Leer el archivo CSV
cat("Leyendo archivo CSV...\n")
data <- read_csv("basket_ASREVIEW_FIXED_LOCAL.csv", show_col_types = FALSE)

cat(paste("Total de artículos cargados:", nrow(data), "\n"))

# Preprocesar: convertir a minúsculas y manejar NA
data <- data %>%
  mutate(
    # Crear columnas de trabajo en minúsculas
    title_lower = tolower(replace_na(title, "")),
    abstract_lower = tolower(replace_na(abstract, "")),
    # Combinar título y abstract para búsqueda
    text_combined = paste(title_lower, abstract_lower, sep = " ")
  )

# -----------------------------------------------------------------------------
# 5. CALCULAR PUNTAJES
# -----------------------------------------------------------------------------

cat("Calculando puntajes de inclusión...\n")
data <- data %>%
  rowwise() %>%
  mutate(
    score_inclusion = calculate_score(text_combined, keywords_inclusion),
    score_exclusion = calculate_score(text_combined, keywords_exclusion),
    score = score_inclusion + score_exclusion
  ) %>%
  ungroup()

# Eliminar columnas temporales
data <- data %>%
  select(-title_lower, -abstract_lower, -text_combined)

# -----------------------------------------------------------------------------
# 6. ORDENAR Y EXPORTAR
# -----------------------------------------------------------------------------

# Ordenar por score de mayor a menor
data_sorted <- data %>%
  arrange(desc(score))

# Exportar resultados
output_file <- "prioridad_para_revisar.csv"
write_csv(data_sorted, output_file)

cat(paste("\n✅ Archivo exportado:", output_file, "\n"))

# -----------------------------------------------------------------------------
# 7. RESUMEN ESTADÍSTICO
# -----------------------------------------------------------------------------

cat("\n" , paste(rep("=", 60), collapse = ""), "\n")
cat("RESUMEN DE PRIORIZACIÓN\n")
cat(paste(rep("=", 60), collapse = ""), "\n\n")

cat(paste("Total de artículos:", nrow(data_sorted), "\n"))
cat(paste("Rango de scores: ", min(data_sorted$score), " a ", max(data_sorted$score), "\n"))
cat(paste("Score promedio:", round(mean(data_sorted$score), 2), "\n"))
cat(paste("Score mediano:", median(data_sorted$score), "\n\n"))

# Distribución por categorías de prioridad
cat("Distribución por prioridad:\n")
cat(paste("  🟢 Alta prioridad (score >= 10):", sum(data_sorted$score >= 10), "artículos\n"))
cat(paste("  🟡 Media prioridad (score 5-9):", sum(data_sorted$score >= 5 & data_sorted$score < 10), "artículos\n"))
cat(paste("  🟠 Baja prioridad (score 1-4):", sum(data_sorted$score >= 1 & data_sorted$score < 5), "artículos\n"))
cat(paste("  ⚪ Sin coincidencias (score = 0):", sum(data_sorted$score == 0), "artículos\n"))
cat(paste("  🔴 Posible ruido (score < 0):", sum(data_sorted$score < 0), "artículos\n\n"))

# Mostrar top 10 artículos
cat("TOP 10 ARTÍCULOS MÁS RELEVANTES:\n")
cat(paste(rep("-", 60), collapse = ""), "\n")

top_10 <- head(data_sorted, 10)
for (i in 1:nrow(top_10)) {
  cat(paste("\n", i, ". [Score:", top_10$score[i], "]\n"))
  cat(paste("   ", substr(top_10$title[i], 1, 80), "...\n"))
}

cat(paste("\n", paste(rep("=", 60), collapse = ""), "\n"))
cat("Script completado exitosamente.\n")
cat("Revisa 'prioridad_para_revisar.csv' para ver todos los resultados.\n")