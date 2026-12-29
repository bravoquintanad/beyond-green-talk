# ============================================================================
# 11_Atricion_Muestras_R_RStudio.R
#
# Proposito
#   Construye la tabla de atricion por canal (Supplementary Section S7):
#   empresa-anio (empresas) en cada etapa, desde el panel de 278 empresas
#   hasta las muestras de estimacion de M2 de sentimiento y de topicos.
#   Tambien verifica que cada empresa-anio de cartas tenga una sola carta.
#   v2: agrega la etapa de documentos en ingles y con largo suficiente para
#   ser clasificados (procesados por FinBERT).
#
# No modifica salidas previas. Escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'

AUDIT_DIR <- file.path(PROJECT_DIR, '05_integracion', 'outputs',
                       '04_auditoria_sentimientos_emociones', 'full_communication_v1')
SENTIMENT_DIR <- file.path(PROJECT_DIR, '05_integracion', 'outputs',
                           '05_regresiones_sentimientos_emociones', 'full_communication_v1')
CORE_TOPICS_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                             'integracion_financiera_core_only_v1')
TOPIC_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                       'regresiones_topicos_core_only_v1')
OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'atricion_muestras_v2')
if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribira: ', OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = 'CEO', facebook = 'FB', instagram = 'IG')
DEPENDENT_VARIABLE <- 'Environmental Pillar Score'
PRIMARY_CONTROLS <- c('roa_w', 'leverage_w', 'log_size')

as_flag <- function(x) as.logical(x) %in% TRUE
count_fy <- function(d) data.table(firm_years = nrow(d), firms = uniqueN(d$RIC))

funnel <- list()
add_stage <- function(channel, order, stage, d) {
  funnel[[length(funnel) + 1]] <<- cbind(data.table(channel = channel, order = order, stage = stage),
                                         count_fy(d))
}

for (channel in names(CHANNELS)) {
  prefix <- CHANNELS[[channel]]
  audit <- fread(file.path(AUDIT_DIR, paste0(channel, '_sentimientos_emociones_auditado.csv')))

  add_stage(channel, 1, 'Firm-year panel', audit)
  with_text <- audit[as_flag(source_text_present)]
  add_stage(channel, 2, 'With communication in the channel', with_text)
  with_eps <- with_text[as_flag(sentiment_score_present) & !is.na(get(DEPENDENT_VARIABLE))]
  add_stage(channel, 3, 'With Environmental Pillar Score', with_eps)

  sent <- fread(file.path(SENTIMENT_DIR, paste0(channel, '_sentiment_muestra_principal_winsorizada.csv')))
  add_stage(channel, 4, 'Sentiment sample with complete controls (M2)', sent)

  add_stage(channel, 4.5, 'Written in English and long enough to be classified',
            with_text[as_flag(finbert_processed)])
  add_stage(channel, 5, 'With FinBERT-ESG environmental sentences',
            with_text[as_flag(has_finbert_environmental_content)])
  add_stage(channel, 6, 'With dictionary-matched environmental sentences',
            with_text[as_flag(in_final_dictionary_topic_corpus)])

  core <- fread(file.path(CORE_TOPICS_DIR, paste0(channel, '_topicos_core_only_finanzas_auditado.csv')))
  add_stage(channel, 7, 'With at least one non-noise segment', core)

  top <- fread(file.path(TOPIC_DIR, paste0(channel, '_muestra_principal_winsorizada.csv')))
  add_stage(channel, 8, 'With Environmental Pillar Score and complete controls', top)

  topic_columns <- grep(paste0('^', prefix, '_T[0-9]'), names(top), value = TRUE)
  reference <- grep('general', topic_columns, value = TRUE)
  top[, specific_share := 1 - get(reference)]
  m2 <- feols(as.formula(paste0('`', DEPENDENT_VARIABLE, '` ~ specific_share + ',
                                paste(PRIMARY_CONTROLS, collapse = ' + '),
                                ' | Year + Industry_Group')),
              data = top, vcov = ~RIC)
  add_stage(channel, 9, 'Topic sample (M2)', top[obs(m2)])

  if (channel == 'ceo') {
    letters_per_firm_year <- with_text[, .N, by = .(RIC, Year)][, max(N)]
    cat('Maximo de cartas por empresa-anio:', letters_per_firm_year, '\n')
    cat('Cartas sin Environmental Pillar Score:', nrow(with_text) - nrow(with_eps), '\n')
    cat('Cartas con puntaje pero sin controles completos:', nrow(with_eps) - nrow(sent), '\n')
  }
}

funnel <- rbindlist(funnel)
funnel[, cell := paste0(format(firm_years, big.mark = ','), ' (', firms, ')')]
wide <- dcast(funnel, order + stage ~ channel, value.var = 'cell')
setcolorder(wide, c('order', 'stage', 'ceo', 'facebook', 'instagram'))
print(wide)

fwrite(funnel, file.path(OUTPUT_DIR, 'atricion_muestras_largo.csv'))
fwrite(wide, file.path(OUTPUT_DIR, 'atricion_muestras_tabla_S7.csv'))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, 'sessionInfo.txt'))
