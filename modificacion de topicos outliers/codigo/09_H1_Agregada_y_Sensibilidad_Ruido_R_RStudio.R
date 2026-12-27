# ============================================================================
# 09_H1_Agregada_y_Sensibilidad_Ruido_R_RStudio.R
#
# Proposito
#   1) Prueba principal de H1 con la medida agregada de contenido
#      especifico = 1 - proporcion del topico general (referencia).
#   2) Sensibilidad al tratamiento del ruido HDBSCAN (-1): misma prueba
#      sobre la version con reasignacion por similitud coseno.
#
# Usa las mismas muestras winsorizadas, controles, efectos fijos, errores
# agrupados por empresa y correccion de muestra pequena que los scripts
# 05_Regresiones_Topicos_Core_Only_R_RStudio.R (core-only) y
# 03_Regresiones_Topicos_Ambientales_R_RStudio.Rmd (reasignacion coseno).
# No recalcula BERTopic, embeddings ni topicos. No sobrescribe salidas previas.
# ============================================================================

library(data.table)
library(fixest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'

VERSIONS <- list(
  core_only = file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'regresiones_topicos_core_only_v1'),
  reasignacion_coseno = file.path(PROJECT_DIR, '05_integracion', 'outputs',
                                  '03_regresiones_topicos', 'expanded85_v1',
                                  'ceo_k07_fb_k05_ig_k05')
)

OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
                        'h1_agregada_y_sensibilidad_ruido_v1')
if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribira: ', OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = 'CEO', facebook = 'FB', instagram = 'IG')
DEPENDENT_VARIABLE <- 'Environmental Pillar Score'
PRIMARY_CONTROLS <- c('roa_w', 'leverage_w', 'log_size')

SSC_RULE <- fixest::ssc(
  K.adj = TRUE, K.fixef = 'nonnested',
  G.adj = TRUE, G.df = 'min', t.df = 'min'
)

SPECIFICATIONS <- list(
  M2 = c('Year', 'Industry_Group'),
  M3 = c('RIC', 'Year')
)

results <- list()

for (version in names(VERSIONS)) {
  for (channel in names(CHANNELS)) {
    prefix <- CHANNELS[[channel]]
    frame <- fread(file.path(VERSIONS[[version]],
                             paste0(channel, '_muestra_principal_winsorizada.csv')))

    topic_columns <- grep(paste0('^', prefix, '_T[0-9]'), names(frame), value = TRUE)
    reference <- grep('general', topic_columns, value = TRUE)
    if (length(reference) != 1) stop('No se identifica un unico topico de referencia en ', channel)
    if (any(abs(rowSums(frame[, ..topic_columns]) - 1) > 1e-6)) {
      stop('Las proporciones no suman uno en ', channel, ' (', version, ')')
    }

    # Medida agregada de contenido especifico: 1 - proporcion del topico general
    frame[, specific_share := 1 - get(reference)]

    for (spec in names(SPECIFICATIONS)) {
      fml <- as.formula(paste0(
        '`', DEPENDENT_VARIABLE, '` ~ specific_share + ',
        paste(PRIMARY_CONTROLS, collapse = ' + '),
        ' | ', paste(SPECIFICATIONS[[spec]], collapse = ' + ')
      ))
      model <- feols(fml, data = frame, vcov = ~RIC, ssc = SSC_RULE)
      ct <- coeftable(model)['specific_share', ]
      results[[length(results) + 1]] <- data.table(
        version = version,
        channel = channel,
        specification = spec,
        n_obs = nobs(model),
        n_firms = uniqueN(frame[obs(model), RIC]),
        # Coeficiente por 10 puntos porcentuales de contenido especifico
        coef_10pp = ct[['Estimate']] / 10,
        se_10pp = ct[['Std. Error']] / 10,
        p_value = ct[['Pr(>|t|)']]
      )
    }
  }
}

results <- rbindlist(results)
print(results[, .(version, channel, specification, n_obs, n_firms,
                  coef_10pp = round(coef_10pp, 3),
                  se_10pp = round(se_10pp, 3),
                  p_value = round(p_value, 3))])

fwrite(results, file.path(OUTPUT_DIR, 'h1_agregada_core_only_y_reasignacion_coseno.csv'))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, 'sessionInfo.txt'))
