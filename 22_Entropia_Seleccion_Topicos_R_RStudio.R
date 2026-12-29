# ============================================================================
# 22_Entropia_Seleccion_Topicos_R_RStudio.R
#
# Proposito
#   Entropia normalizada del tamano de los topicos de cada solucion candidata
#   (Tabla S3 del suplemento), calculada de dos formas:
#     - ruido excluido: segmentos asignados a un topico por HDBSCAN
#       (core_segments_before_outlier_assignment), como en el analisis;
#     - ruido asignado: segmentos con el ruido asignado provisionalmente al
#       topico mas cercano (final_segments_provisional), como en la seleccion.
#   Solo lee salidas existentes de la seleccion de topicos. No reestima modelos.
#
# No modifica salidas previas. Escribe en una carpeta nueva.
# ============================================================================

library(data.table)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'
OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'entropia_seleccion_topicos_v1')
if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribira: ', OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

SELECTION_DIRS <- list(
  ceo = list(dir = file.path(PROJECT_DIR, '02_ceo', 'outputs', '06_seleccion_topicos_diccionario',
                             'expanded85_v1', 'mcs_100_mins_5_seed_42'), k = c(5, 7, 9)),
  facebook = list(dir = file.path(PROJECT_DIR, '03_facebook', 'outputs', '05_seleccion_topicos',
                                  'expanded85_v1', 'mcs_100_mins_5_seed_42'), k = c(5, 7)),
  instagram = list(dir = file.path(PROJECT_DIR, '04_instagram', 'outputs', '05_seleccion_topicos',
                                   'expanded85_v1', 'mcs_100_mins_5_seed_42'), k = c(5, 7, 8))
)

normalized_entropy <- function(sizes) {
  p <- sizes / sum(sizes)
  -sum(p * log(p)) / log(length(sizes))
}

resultados <- list()
for (channel in names(SELECTION_DIRS)) {
  d <- SELECTION_DIRS[[channel]]$dir
  comp_file <- list.files(d, pattern = 'comparacion_candidatos_.*_coherencia\\.csv$', full.names = TRUE)
  comp <- fread(comp_file)
  
  for (k in SELECTION_DIRS[[channel]]$k) {
    kk <- sprintf('%02d', k)
    diag <- fread(file.path(d, paste0('k_', kk), paste0(channel, '_diagnostico_topicos_k_', kk, '.csv')))
    resultados[[length(resultados) + 1]] <- data.table(
      canal = channel, topicos = k,
      entropia_ruido_excluido = normalized_entropy(diag$core_segments_before_outlier_assignment),
      entropia_ruido_asignado = normalized_entropy(diag$final_segments_provisional),
      entropia_archivo_seleccion = comp[candidate_k_substantive == k, normalized_topic_size_entropy])
  }
}

resultados <- rbindlist(resultados)
print(resultados[, .(canal, topicos,
                     ruido_excluido = round(entropia_ruido_excluido, 3),
                     ruido_asignado = round(entropia_ruido_asignado, 3),
                     archivo_seleccion = round(entropia_archivo_seleccion, 3))])

fwrite(resultados, file.path(OUTPUT_DIR, 'entropia_topicos_ruido_excluido_y_asignado.csv'))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, 'sessionInfo.txt'))