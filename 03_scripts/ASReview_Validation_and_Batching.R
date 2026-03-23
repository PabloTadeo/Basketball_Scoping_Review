# =============================================================================
# SCRIPT DE VALIDACIÓN CIENTÍFICA Y PREPARACIÓN DE LOTES
# Scoping Review: IA y Sensores en Baloncesto
# =============================================================================

# -----------------------------------------------------------------------------
# 1. CARGAR LIBRERÍAS
# -----------------------------------------------------------------------------
if (!require("tidyverse")) install.packages("tidyverse", repos = "https://cran.rstudio.com/")
library(tidyverse)

# -----------------------------------------------------------------------------
# 2. CARGAR DATOS
# -----------------------------------------------------------------------------
cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("CARGANDO DATOS\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

# Cargar ranking priorizado
ranking <- read_csv("prioridad_para_revisar.csv", show_col_types = FALSE)
cat(paste("✓ Ranking cargado:", nrow(ranking), "artículos\n"))

# Cargar artículos etiquetados manualmente
etiquetados <- read_csv("articulos_etiquetados.csv", show_col_types = FALSE)
cat(paste("✓ Etiquetados cargados:", nrow(etiquetados), "artículos relevantes\n\n"))

# -----------------------------------------------------------------------------
# 3. PREPROCESAMIENTO PARA MATCHING
# -----------------------------------------------------------------------------

# Función para normalizar títulos (elimina puntuación, espacios extra, minúsculas)
normalize_title <- function(title) {
  title %>%
    tolower() %>%
    str_replace_all("[[:punct:]]", " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_trim()
}

# Detectar columna de título en cada dataset
detect_title_col <- function(df) {
  possible_names <- c("title", "Title", "TITLE", "titulo", "Titulo")
  col_found <- intersect(names(df), possible_names)
  if (length(col_found) > 0) return(col_found[1])
  return(names(df)[1])  # Fallback: primera columna
}

# Detectar columna de ID si existe
detect_id_col <- function(df) {
  possible_names <- c("doi", "DOI", "id", "ID", "record_id", "pmid", "PMID")
  col_found <- intersect(names(df), possible_names)
  if (length(col_found) > 0) return(col_found[1])
  return(NULL)
}

title_col_ranking <- detect_title_col(ranking)
title_col_etiq <- detect_title_col(etiquetados)
id_col <- detect_id_col(ranking)

cat(paste("Columna de título en ranking:", title_col_ranking, "\n"))
cat(paste("Columna de título en etiquetados:", title_col_etiq, "\n"))
if (!is.null(id_col)) cat(paste("Columna de ID detectada:", id_col, "\n"))

# Crear columnas normalizadas para matching
ranking <- ranking %>%
  mutate(title_normalized = normalize_title(.data[[title_col_ranking]]))

etiquetados <- etiquetados %>%
  mutate(title_normalized = normalize_title(.data[[title_col_etiq]]))

# =============================================================================
# PARTE A: VALIDACIÓN CIENTÍFICA (SENSIBILIDAD)
# =============================================================================
cat("\n")
cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("PARTE A: VALIDACIÓN CIENTÍFICA\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

# -----------------------------------------------------------------------------
# A.1. Realizar el cruce (matching)
# -----------------------------------------------------------------------------

# Hacer el join
matched <- etiquetados %>%
  left_join(
    ranking %>% select(title_normalized, score, everything()),
    by = "title_normalized",
    suffix = c("_etiq", "_rank")
  )

# Verificar matches exitosos
matched <- matched %>%
  mutate(match_found = !is.na(score))

n_matched <- sum(matched$match_found)
n_not_matched <- sum(!matched$match_found)

cat(paste("Artículos relevantes encontrados en ranking:", n_matched, "/", nrow(etiquetados), "\n"))
if (n_not_matched > 0) {
  cat(paste("⚠ Artículos no encontrados:", n_not_matched, "(verificar títulos)\n"))
}

# -----------------------------------------------------------------------------
# A.2. Clasificar por categoría de prioridad
# -----------------------------------------------------------------------------

matched <- matched %>%
  mutate(
    categoria = case_when(
      is.na(score) ~ "No encontrado",
      score >= 10 ~ "Alta Prioridad",
      score >= 5 & score < 10 ~ "Media Prioridad",
      score >= 1 & score < 5 ~ "Baja Prioridad",
      score == 0 ~ "Sin coincidencias",
      score < 0 ~ "Ruido"
    ),
    categoria = factor(categoria, levels = c(
      "Alta Prioridad", "Media Prioridad", "Baja Prioridad", 
      "Sin coincidencias", "Ruido", "No encontrado"
    ))
  )

# Contar por categoría
distribucion <- matched %>%
  count(categoria, name = "n") %>%
  mutate(porcentaje = round(n / sum(n) * 100, 2))

cat("\n--- Distribución de artículos relevantes por categoría ---\n\n")
print(distribucion, n = Inf)

# -----------------------------------------------------------------------------
# A.3. Calcular métricas de validación
# -----------------------------------------------------------------------------

# Solo considerar los que sí se encontraron en el ranking
matched_found <- matched %>% filter(match_found)

# Definir umbrales para cálculo de sensibilidad
umbrales <- c(
  "Top 500" = 500,
  "Top 1000" = 1000,
  "Top 1217 (Alta Prioridad)" = 1217,
  "Top 1500" = 1500,
  "Top 2000" = 2000
)

# Obtener los títulos normalizados del ranking ordenado
ranking_ordered <- ranking %>% arrange(desc(score))

cat("\n--- Sensibilidad (Recall) por umbral ---\n\n")

resultados_sensibilidad <- tibble(
  umbral = character(),
  n_revisados = integer(),
  n_relevantes_capturados = integer(),
  sensibilidad = numeric()
)

for (nombre_umbral in names(umbrales)) {
  n_top <- umbrales[nombre_umbral]
  
  # Títulos en el top N
  titulos_top_n <- ranking_ordered %>%
    slice_head(n = n_top) %>%
    pull(title_normalized)
  
  # Cuántos relevantes están en ese top
  relevantes_en_top <- sum(matched_found$title_normalized %in% titulos_top_n)
  sensibilidad <- relevantes_en_top / nrow(matched_found) * 100
  
  resultados_sensibilidad <- resultados_sensibilidad %>%
    add_row(
      umbral = nombre_umbral,
      n_revisados = n_top,
      n_relevantes_capturados = relevantes_en_top,
      sensibilidad = round(sensibilidad, 2)
    )
  
  cat(sprintf("%-25s | Revisados: %5d | Capturados: %3d/%3d | Sensibilidad: %6.2f%%\n",
              nombre_umbral, n_top, relevantes_en_top, nrow(matched_found), sensibilidad))
}

# -----------------------------------------------------------------------------
# A.4. Análisis de errores (Falsos Negativos)
# -----------------------------------------------------------------------------

cat("\n--- Análisis de Errores: Artículos relevantes en categorías bajas ---\n\n")

# Artículos relevantes que quedaron en baja prioridad o ruido
errores <- matched_found %>%
  filter(categoria %in% c("Baja Prioridad", "Sin coincidencias", "Ruido")) %>%
  arrange(score)

if (nrow(errores) > 0) {
  cat(paste("⚠ Se encontraron", nrow(errores), "artículos relevantes en categorías bajas:\n\n"))
  
  # Mostrar los primeros 10 errores
  errores_muestra <- errores %>%
    slice_head(n = 10) %>%
    select(any_of(c(title_col_etiq, "score", "categoria")))
  
  for (i in 1:nrow(errores_muestra)) {
    cat(sprintf("%d. [Score: %d | %s]\n   %s\n\n",
                i,
                errores_muestra$score[i],
                errores_muestra$categoria[i],
                substr(errores_muestra[[title_col_etiq]][i], 1, 80)))
  }
  
  # Exportar lista completa de errores para análisis
  write_csv(errores, "analisis_errores_falsos_negativos.csv")
  cat("✓ Lista completa exportada a: analisis_errores_falsos_negativos.csv\n")
} else {
  cat("✓ Excelente: Todos los artículos relevantes quedaron en Alta o Media prioridad.\n")
}

# -----------------------------------------------------------------------------
# A.5. Generar tabla para manuscrito
# -----------------------------------------------------------------------------

tabla_manuscrito <- tibble(
  Métrica = c(
    "Total artículos en ranking",
    "Artículos etiquetados como relevantes",
    "Artículos relevantes identificados",
    "Sensibilidad en Top 1,217",
    "Sensibilidad en Top 2,000"
  ),
  Valor = c(
    nrow(ranking),
    nrow(etiquetados),
    n_matched,
    paste0(resultados_sensibilidad$sensibilidad[resultados_sensibilidad$umbral == "Top 1217 (Alta Prioridad)"], "%"),
    paste0(resultados_sensibilidad$sensibilidad[resultados_sensibilidad$umbral == "Top 2000"], "%")
  )
)

write_csv(tabla_manuscrito, "metricas_para_manuscrito.csv")
cat("\n✓ Métricas para manuscrito exportadas a: metricas_para_manuscrito.csv\n")

# =============================================================================
# PARTE B: PREPARACIÓN DE LOTE PARA REVISIÓN IA
# =============================================================================
cat("\n")
cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("PARTE B: PREPARACIÓN DE LOTE PARA REVISIÓN IA\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

# -----------------------------------------------------------------------------
# B.1. Filtrar artículos NO revisados
# -----------------------------------------------------------------------------

# Títulos ya etiquetados (normalizados)
titulos_etiquetados <- etiquetados$title_normalized

# Filtrar del ranking los que NO están etiquetados
no_revisados <- ranking %>%
  filter(!title_normalized %in% titulos_etiquetados) %>%
  arrange(desc(score))

cat(paste("Artículos aún no revisados:", nrow(no_revisados), "\n"))

# -----------------------------------------------------------------------------
# B.2. Seleccionar Top 50
# -----------------------------------------------------------------------------

top_50 <- no_revisados %>%
  slice_head(n = 50)

cat(paste("Top 50 seleccionados para revisión (scores:", 
          max(top_50$score), "-", min(top_50$score), ")\n\n"))

# -----------------------------------------------------------------------------
# B.3. Detectar columna de abstract
# -----------------------------------------------------------------------------

detect_abstract_col <- function(df) {
  possible_names <- c("abstract", "Abstract", "ABSTRACT", "resumen", "Resumen")
  col_found <- intersect(names(df), possible_names)
  if (length(col_found) > 0) return(col_found[1])
  return(NULL)
}

abstract_col <- detect_abstract_col(top_50)
if (is.null(abstract_col)) {
  cat("⚠ No se encontró columna de abstract. Se usará 'N/A'.\n")
}

# -----------------------------------------------------------------------------
# B.4. Generar archivo de texto formateado
# -----------------------------------------------------------------------------

output_lines <- c(
  "═══════════════════════════════════════════════════════════════════════════",
  "LOTE 1: TOP 50 ARTÍCULOS PARA REVISIÓN",
  paste("Generado:", Sys.time()),
  paste("Rango de scores:", max(top_50$score), "-", min(top_50$score)),
  "═══════════════════════════════════════════════════════════════════════════",
  "",
  "INSTRUCCIONES PARA CLAUDE:",
  "Para cada artículo, indica: INCLUIR / EXCLUIR / DUDOSO",
  "Justifica brevemente tu decisión.",
  "",
  "═══════════════════════════════════════════════════════════════════════════",
  ""
)

for (i in 1:nrow(top_50)) {
  # Obtener título
  titulo <- top_50[[title_col_ranking]][i]
  if (is.na(titulo)) titulo <- "[Sin título]"
  
  # Obtener abstract
  if (!is.null(abstract_col)) {
    abstract <- top_50[[abstract_col]][i]
    if (is.na(abstract) || abstract == "") abstract <- "[Sin abstract disponible]"
  } else {
    abstract <- "[Sin abstract disponible]"
  }
  
  # Obtener score
  score_val <- top_50$score[i]
  
  # Formatear entrada
  output_lines <- c(
    output_lines,
    paste0("ARTÍCULO ", i, " [Score: ", score_val, "]"),
    paste(rep("-", 75), collapse = ""),
    "",
    paste0("TÍTULO: ", titulo),
    "",
    "ABSTRACT:",
    abstract,
    "",
    "DECISIÓN: [  ] INCLUIR  [  ] EXCLUIR  [  ] DUDOSO",
    "JUSTIFICACIÓN:",
    "",
    "",
    "═══════════════════════════════════════════════════════════════════════════",
    ""
  )
}

# Escribir archivo
writeLines(output_lines, "lote_para_claude_1.txt")
cat("✓ Archivo generado: lote_para_claude_1.txt\n")

# -----------------------------------------------------------------------------
# B.5. También exportar como CSV para registro
# -----------------------------------------------------------------------------

top_50_export <- top_50 %>%
  mutate(
    numero_lote = row_number(),
    decision = NA_character_,
    justificacion = NA_character_
  ) %>%
  select(numero_lote, score, everything())

write_csv(top_50_export, "lote_1_top50_registro.csv")
cat("✓ Registro CSV generado: lote_1_top50_registro.csv\n")

# =============================================================================
# RESUMEN FINAL
# =============================================================================
cat("\n")
cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("RESUMEN DE ARCHIVOS GENERADOS\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

cat("Parte A - Validación:\n")
cat("  • metricas_para_manuscrito.csv     → Tabla con métricas para tu paper\n")
cat("  • analisis_errores_falsos_negativos.csv → Artículos relevantes mal clasificados\n\n")

cat("Parte B - Lote para revisión:\n")
cat("  • lote_para_claude_1.txt           → Formato texto para revisar con IA\n")
cat("  • lote_1_top50_registro.csv        → Registro estructurado del lote\n\n")

cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("TEXTO SUGERIDO PARA TU MANUSCRITO (MÉTODOS):\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

sens_1217 <- resultados_sensibilidad$sensibilidad[resultados_sensibilidad$umbral == "Top 1217 (Alta Prioridad)"]

cat(sprintf(
  '"Se desarrolló un algoritmo de priorización basado en palabras clave que asignó
puntajes a %s artículos. El sistema de scoring incluyó términos relacionados con
inteligencia artificial, sensores wearables, biomecánica y prevención de lesiones
en baloncesto. Para validar el algoritmo, se calculó la sensibilidad utilizando
%d artículos previamente identificados como relevantes mediante revisión manual.
El algoritmo alcanzó una sensibilidad del %.1f%% al revisar los primeros 1,217
artículos (categoría Alta Prioridad), lo que indica [buena/moderada/excelente]
capacidad para identificar estudios relevantes."\n',
  format(nrow(ranking), big.mark = ","),
  nrow(etiquetados),
  sens_1217
))

cat("\n═══════════════════════════════════════════════════════════════════════════\n")
cat("Script completado exitosamente.\n")