# ============================================================================
# 21_Oraciones_Ambientales_por_Firm_Year_R_RStudio.R
#
# Proposito
#   Numero de oraciones ambientales asignadas a un topico sustantivo por
#   empresa-anio, en la muestra de estimacion de M2 de cada canal.
#   La muestra se toma del modelo M2 estimado con fixest (obs(model)), con la
#   misma regla de singletons que las regresiones del paper.
#   Respalda la septima limitacion del paper.
#
# No modifica salidas previas. Escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'
TOPIC_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                       'regresiones_topicos_core_only_v1')
OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'oraciones_por_firm_year_v1')
if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribira: ', OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = 'CEO', facebook = 'FB', instagram = 'IG')
DEPENDENT_VARIABLE <- 'Environmental Pillar Score'
PRIMARY_CONTROLS <- c('roa_w', 'leverage_w', 'log_size')

resultados <- list()
for (channel in names(CHANNELS)) {
  prefix <- CHANNELS[[channel]]
  top <- fread(file.path(TOPIC_DIR, paste0(channel, '_muestra_principal_winsorizada.csv')))
  
  topic_cols <- grep(paste0('^', prefix, '_T'), names(top), value = TRUE)
  reference <- grep('general_environmental', topic_cols, value = TRUE)
  regressors <- setdiff(topic_cols, reference)
  
  m_top <- feols(as.formula(paste0('`', DEPENDENT_VARIABLE, '` ~ ',
                                   paste0('`', regressors, '`', collapse = ' + '), ' + ',
                                   paste(PRIMARY_CONTROLS, collapse = ' + '),
                                   ' | Year + Industry_Group')),
                 data = top, vcov = ~RIC)
  t <- top[obs(m_top)]
  n <- t$n_classified_environmental_sentences
  
  resultados[[channel]] <- data.table(
    canal = channel, empresas_anio = nrow(t), empresas = uniqueN(t$RIC),
    promedio = mean(n), mediana = median(n), pct_una_oracion = mean(n == 1) * 100)
}

resultados <- rbindlist(resultados)
print(resultados[, .(canal, empresas_anio, empresas, promedio = round(promedio, 2),
                     mediana, pct_una_oracion = round(pct_una_oracion, 1))])

fwrite(resultados, file.path(OUTPUT_DIR, 'oraciones_ambientales_por_firm_year.csv'))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, 'sessionInfo.txt'))