# ============================================================================
# 10_Descriptivos_Tabla2_R_RStudio.R
#
# Proposito
#   Estadisticos descriptivos de la Tabla 2 y proporciones medias de topicos
#   de la Tabla 3, calculados sobre las muestras de estimacion de M2.
#   La muestra de estimacion se toma directamente del modelo M2 estimado con
#   fixest (obs(model)), asi incluye la misma regla de singletons que las
#   regresiones del paper.
#
# No modifica salidas previas. Escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'

SENTIMENT_DIR <- file.path(PROJECT_DIR, '05_integracion', 'outputs',
                           '05_regresiones_sentimientos_emociones', 'full_communication_v1')
TOPIC_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                       'regresiones_topicos_core_only_v1')
OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'descriptivos_tabla2_v1')
if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribira: ', OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = 'CEO', facebook = 'FB', instagram = 'IG')
SENTIMENT_VARIABLE <- c(ceo = 'sentiment_raw_text',
                        facebook = 'sentiment_posts_fb_vector',
                        instagram = 'sentiment_posts_ig_vector')
DEPENDENT_VARIABLE <- 'Environmental Pillar Score'
PRIMARY_CONTROLS <- c('roa_w', 'leverage_w', 'log_size')

describe <- function(x) c(mean = mean(x), sd = sd(x))

descriptives <- list()
topic_means <- list()

for (channel in names(CHANNELS)) {
  prefix <- CHANNELS[[channel]]

  # ---- Muestra de sentimiento (M2) ----
  sent <- fread(file.path(SENTIMENT_DIR, paste0(channel, '_sentiment_muestra_principal_winsorizada.csv')))
  sv <- SENTIMENT_VARIABLE[[channel]]
  m_sent <- feols(as.formula(paste0('`', DEPENDENT_VARIABLE, '` ~ ', sv, ' + ',
                                    paste(PRIMARY_CONTROLS, collapse = ' + '),
                                    ' | Year + Industry_Group')),
                  data = sent, vcov = ~RIC)
  s <- sent[obs(m_sent)]

  for (v in c(DEPENDENT_VARIABLE, sv, PRIMARY_CONTROLS)) {
    d <- describe(s[[v]])
    descriptives[[length(descriptives) + 1]] <- data.table(
      channel = channel, sample = 'sentiment', variable = v,
      mean = d[['mean']], sd = d[['sd']], firm_years = nrow(s), firms = uniqueN(s$RIC))
  }

  # ---- Muestra de topicos (M2) ----
  top <- fread(file.path(TOPIC_DIR, paste0(channel, '_muestra_principal_winsorizada.csv')))
  topic_columns <- grep(paste0('^', prefix, '_T[0-9]'), names(top), value = TRUE)
  reference <- grep('general', topic_columns, value = TRUE)
  top[, specific_share := 1 - get(reference)]
  m_top <- feols(as.formula(paste0('`', DEPENDENT_VARIABLE, '` ~ specific_share + ',
                                   paste(PRIMARY_CONTROLS, collapse = ' + '),
                                   ' | Year + Industry_Group')),
                 data = top, vcov = ~RIC)
  t <- top[obs(m_top)]

  for (v in c('specific_share', reference)) {
    d <- describe(t[[v]])
    descriptives[[length(descriptives) + 1]] <- data.table(
      channel = channel, sample = 'topics', variable = v,
      mean = d[['mean']], sd = d[['sd']], firm_years = nrow(t), firms = uniqueN(t$RIC))
  }
  for (v in topic_columns) {
    topic_means[[length(topic_means) + 1]] <- data.table(
      channel = channel, topic = v, mean_share = mean(t[[v]]))
  }
}

descriptives <- rbindlist(descriptives)
topic_means <- rbindlist(topic_means)

print(descriptives[, .(channel, sample, variable, mean = round(mean, 2), sd = round(sd, 2),
                       firm_years, firms)])
print(topic_means[, .(channel, topic, mean_share = round(mean_share, 2))])

fwrite(descriptives, file.path(OUTPUT_DIR, 'tabla2_descriptivos_muestras_estimacion.csv'))
fwrite(topic_means, file.path(OUTPUT_DIR, 'tabla3_proporciones_medias_topicos.csv'))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, 'sessionInfo.txt'))
