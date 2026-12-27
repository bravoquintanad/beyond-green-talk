# Regresiones de topicos ambientales core-only en R
# Ejecutar una seccion a la vez en RStudio con Ctrl + Enter.
# No usar Source completo hasta haber revisado cada PAUSA.
# Los segmentos HDBSCAN -1 fueron excluidos y no se reasignaron.

# ============================================================================
# 0. Verificar entradas, huellas y paquetes ----
# ============================================================================
options(stringsAsFactors = FALSE, width = 180)

required_packages <- c('fixest', 'data.table', 'jsonlite', 'digest')
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop('Faltan paquetes de R: ', paste(missing_packages, collapse = ', '))
}

library(fixest)
library(data.table)
library(jsonlite)
library(digest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'
INPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs', 'integracion_financiera_core_only_v1')
OUTPUT_DIR <- file.path(PROJECT_DIR, 'modificacion de topicos outliers', 'outputs', 'regresiones_topicos_core_only_v1')
INPUT_CONFIG_PATH <- file.path(INPUT_DIR, 'integracion_core_only_finanzas_config.json')
INPUT_MANIFEST_PATH <- file.path(INPUT_DIR, 'integracion_core_only_finanzas_manifest.json')
LIMITS_PATH <- file.path(INPUT_DIR, 'limites_winsorizacion_prospectivos.csv')
SAVE_OUTPUTS <- Sys.getenv('REGRESSION_DRY_RUN', '0') != '1'

CHANNELS <- list(
  CEO = list(
    prefix = 'CEO_T',
    reference = 'CEO_T0_general_environmental_sustainability_discourse',
    primary_file = 'ceo_muestra_principal_roa_leverage_log_size_sin_winsorizar.csv',
    reduced_file = 'ceo_muestra_reduced_roa_leverage_sin_winsorizar.csv',
    mcap_file = 'ceo_muestra_robustness_roa_leverage_log_mcap_sin_winsorizar.csv',
    expected_primary_rows = 852L, expected_primary_firms = 194L
  ),
  Facebook = list(
    prefix = 'FB_T',
    reference = 'FB_T1_general_environmental_sustainability_discourse',
    primary_file = 'facebook_muestra_principal_roa_leverage_log_size_sin_winsorizar.csv',
    reduced_file = 'facebook_muestra_reduced_roa_leverage_sin_winsorizar.csv',
    mcap_file = 'facebook_muestra_robustness_roa_leverage_log_mcap_sin_winsorizar.csv',
    expected_primary_rows = 435L, expected_primary_firms = 76L
  ),
  Instagram = list(
    prefix = 'IG_T',
    reference = 'IG_T1_general_environmental_sustainability_discourse',
    primary_file = 'instagram_muestra_principal_roa_leverage_log_size_sin_winsorizar.csv',
    reduced_file = 'instagram_muestra_reduced_roa_leverage_sin_winsorizar.csv',
    mcap_file = 'instagram_muestra_robustness_roa_leverage_log_mcap_sin_winsorizar.csv',
    expected_primary_rows = 329L, expected_primary_firms = 79L
  )
)

EXPECTED_CONFIG_SHA256 <- 'AEA20FD5F8AB2E44A72CDDF3D258C83CF1706445A792EE491CD4DFC425065A84'
EXPECTED_MANIFEST_SHA256 <- 'AC27188701414217CCF354B3787C2DFBAA47D1AC46D2E5F80D038457402C5BBD'

file_sha256 <- function(path) {
  toupper(digest::digest(file = path, algo = 'sha256', serialize = FALSE))
}

if (file_sha256(INPUT_CONFIG_PATH) != EXPECTED_CONFIG_SHA256) {
  stop('La configuración financiera cambió desde la auditoría.')
}
if (file_sha256(INPUT_MANIFEST_PATH) != EXPECTED_MANIFEST_SHA256) {
  stop('El manifiesto financiero cambió desde la auditoría.')
}

input_config <- jsonlite::fromJSON(INPUT_CONFIG_PATH, simplifyVector = FALSE)
input_manifest <- jsonlite::fromJSON(INPUT_MANIFEST_PATH, simplifyVector = TRUE)
files_to_verify <- c(basename(LIMITS_PATH))
for (settings in CHANNELS) {
  files_to_verify <- c(files_to_verify, settings$primary_file, settings$reduced_file, settings$mcap_file)
}
for (filename in unique(files_to_verify)) {
  path <- file.path(INPUT_DIR, filename)
  if (!file.exists(path)) stop('No existe: ', path)
  if (file_sha256(path) != input_manifest[[filename]]) stop('Huella SHA256 incorrecta: ', filename)
}
if (dir.exists(OUTPUT_DIR) && SAVE_OUTPUTS) {
  stop('La carpeta final ya existe y no se sobrescribirá: ', OUTPUT_DIR)
}

versions <- list(
  R = as.character(getRversion()),
  fixest = as.character(packageVersion('fixest')),
  data.table = as.character(packageVersion('data.table')),
  jsonlite = as.character(packageVersion('jsonlite')),
  digest = as.character(packageVersion('digest'))
)

cat('Entradas core-only y financieras verificadas correctamente.\n')
cat('Configuración principal: ROA + leverage + log_size.\n')
cat('Los segmentos HDBSCAN -1 permanecen excluidos.\n')
cat('Referencia conceptual compartida: General environmental sustainability discourse.\n')
cat('La carpeta final todavía no existe.\n')
print(versions)

# PAUSA 1: revisar y compartir la salida antes de continuar.

# ============================================================================
# 1. Aplicar winsorizacion comun y verificar muestras ----
# ============================================================================
DEPENDENT_VARIABLE <- 'Environmental Pillar Score'
PRIMARY_CONTROLS <- c('roa_w', 'leverage_w', 'log_size')

limits_table <- data.table::fread(LIMITS_PATH)
winsor_limits <- list(
  roa = c(
    lower = limits_table[variable == 'roa', lower_bound],
    upper = limits_table[variable == 'roa', upper_bound]
  ),
  leverage = c(
    lower = limits_table[variable == 'leverage', lower_bound],
    upper = limits_table[variable == 'leverage', upper_bound]
  )
)

add_winsorized_controls <- function(frame) {
  result <- data.table::copy(frame)
  result[, roa_w := pmin(pmax(roa, winsor_limits$roa['lower']), winsor_limits$roa['upper'])]
  result[, leverage_w := pmin(pmax(leverage, winsor_limits$leverage['lower']), winsor_limits$leverage['upper'])]
  result
}

primary_samples <- list()
reduced_samples <- list()
mcap_samples <- list()
sample_records <- list()
winsor_records <- list()
sample_counter <- 1L
winsor_counter <- 1L

for (channel in names(CHANNELS)) {
  settings <- CHANNELS[[channel]]
  primary <- add_winsorized_controls(data.table::fread(file.path(INPUT_DIR, settings$primary_file)))
  reduced <- add_winsorized_controls(data.table::fread(file.path(INPUT_DIR, settings$reduced_file)))
  mcap <- add_winsorized_controls(data.table::fread(file.path(INPUT_DIR, settings$mcap_file)))
  primary_samples[[channel]] <- primary
  reduced_samples[[channel]] <- reduced
  mcap_samples[[channel]] <- mcap

  if (nrow(primary) != settings$expected_primary_rows) {
    stop('Cambió el número esperado de observaciones principales en ', channel)
  }
  if (data.table::uniqueN(primary$RIC) != settings$expected_primary_firms) {
    stop('Cambió el número esperado de empresas principales en ', channel)
  }

  topic_columns <- grep(paste0('^', settings$prefix), names(primary), value = TRUE)
  if (!settings$reference %in% topic_columns) stop('No se encontró el tópico de referencia de ', channel)
  if (anyDuplicated(primary[, .(RIC, Year)]) > 0) stop('Hay claves empresa-año duplicadas en ', channel)
  if (!all(abs(rowSums(primary[, ..topic_columns]) - 1) < 1e-10)) stop('Las proporciones no suman uno en ', channel)
  required <- c(DEPENDENT_VARIABLE, 'RIC', 'Year', 'Industry_Group', PRIMARY_CONTROLS, topic_columns)
  if (anyNA(primary[, ..required])) stop('La muestra principal tiene faltantes inesperados en ', channel)

  sample_records[[sample_counter]] <- data.table(
    channel = channel, firm_years = nrow(primary), firms = uniqueN(primary$RIC),
    first_year = min(primary$Year), last_year = max(primary$Year),
    topics_including_reference = length(topic_columns), reference_topic = settings$reference
  )
  sample_counter <- sample_counter + 1L

  for (variable in c('roa', 'leverage')) {
    lower <- winsor_limits[[variable]]['lower']
    upper <- winsor_limits[[variable]]['upper']
    winsor_variable <- paste0(variable, '_w')
    winsor_records[[winsor_counter]] <- data.table(
      channel = channel, variable = variable, lower_bound_common = lower, upper_bound_common = upper,
      raw_min = min(primary[[variable]]), raw_max = max(primary[[variable]]),
      winsorized_min = min(primary[[winsor_variable]]), winsorized_max = max(primary[[winsor_variable]]),
      values_clipped_lower = sum(primary[[variable]] < lower),
      values_clipped_upper = sum(primary[[variable]] > upper)
    )
    winsor_counter <- winsor_counter + 1L
  }
}

sample_summary <- rbindlist(sample_records)
winsor_audit <- rbindlist(winsor_records)
cat('Muestras principales y sumas de proporciones verificadas.\n')
print(sample_summary)
cat('\nAuditoría de la winsorización común:\n')
print(winsor_audit)

# PAUSA 2: revisar y compartir la salida antes de continuar.

# ============================================================================
# 2. Definir especificaciones y funciones ----
# ============================================================================
SSC_RULE <- fixest::ssc(
  K.adj = TRUE, K.fixef = 'nonnested',
  G.adj = TRUE, G.df = 'min', t.df = 'min'
)

SPECIFICATIONS <- list(
  M0_pooled_topics_only = list(
    controls = character(0), fixed_effects = character(0),
    role = 'reported pooled OLS baseline'
  ),
  M1_pooled_primary_controls = list(
    controls = PRIMARY_CONTROLS, fixed_effects = character(0),
    role = 'pooled OLS with frozen primary controls'
  ),
  M2_historical_year_industry_fe = list(
    controls = PRIMARY_CONTROLS, fixed_effects = c('Year', 'Industry_Group'),
    role = 'historical year and industry fixed effects'
  ),
  M3_firm_year_fe_primary = list(
    controls = PRIMARY_CONTROLS, fixed_effects = c('RIC', 'Year'),
    role = 'preferred conservative firm and year fixed effects'
  )
)

topic_variables <- function(frame, settings) {
  all_topics <- grep(paste0('^', settings$prefix), names(frame), value = TRUE)
  list(all = all_topics, nonreference = setdiff(all_topics, settings$reference))
}

build_formula <- function(topic_terms, controls, fixed_effects = character(0)) {
  rhs <- paste(c(topic_terms, controls), collapse = ' + ')
  formula_text <- paste0('`', DEPENDENT_VARIABLE, '` ~ ', rhs)
  if (length(fixed_effects) > 0) {
    formula_text <- paste(formula_text, '|', paste(fixed_effects, collapse = ' + '))
  }
  as.formula(formula_text)
}

fit_clustered_model <- function(frame, formula) {
  fixest::feols(
    fml = formula, data = frame, vcov = ~RIC, ssc = SSC_RULE,
    notes = TRUE, warn = TRUE
  )
}

safe_fitstat <- function(model, statistic) {
  tryCatch(as.numeric(fixest::fitstat(model, statistic)), error = function(e) NA_real_)
}

estimation_rows <- function(model, frame) {
  rows <- seq_len(nrow(frame))
  removed <- model$obs_selection$obsRemoved
  if (!is.null(removed) && length(removed) > 0) rows <- rows[removed]
  rows
}

joint_topic_wald <- function(model, topic_terms, n_clusters) {
  beta <- coef(model)[topic_terms]
  covariance <- vcov(model)[topic_terms, topic_terms, drop = FALSE]
  q <- length(topic_terms)
  statistic <- as.numeric(crossprod(beta, solve(covariance, beta)) / q)
  denominator_df <- n_clusters - 1
  data.table(
    wald_statistic = statistic,
    wald_p_value = stats::pf(statistic, df1 = q, df2 = denominator_df, lower.tail = FALSE),
    wald_df_num = q,
    wald_df_denom = denominator_df,
    wald_distribution = 'cluster-robust F'
  )
}

collect_model_output <- function(channel, specification, model, frame, topic_terms, settings, spec_info) {
  used_rows <- estimation_rows(model, frame)
  estimation_frame <- frame[used_rows]
  coefficient_matrix <- fixest::coeftable(model)
  confidence_matrix <- confint(model, level = 0.95)
  retained_terms <- c(topic_terms, spec_info$controls)
  retained_terms <- retained_terms[retained_terms %in% rownames(coefficient_matrix)]

  coefficient_rows <- rbindlist(lapply(retained_terms, function(term) {
    data.table(
      channel = channel, specification = specification, term = term,
      term_role = ifelse(term %in% topic_terms, 'topic_vs_reference', 'financial_control'),
      coefficient = coefficient_matrix[term, 'Estimate'],
      std_error_clustered_firm = coefficient_matrix[term, 'Std. Error'],
      t_statistic = coefficient_matrix[term, 't value'],
      p_value = coefficient_matrix[term, 'Pr(>|t|)'],
      ci_95_lower = confidence_matrix[term, 1], ci_95_upper = confidence_matrix[term, 2]
    )
  }))

  overview <- data.table(
    channel = channel, specification = specification, role = spec_info$role,
    n_obs_input = nrow(frame), n_obs = stats::nobs(model),
    observations_removed_as_fe_singletons = nrow(frame) - stats::nobs(model),
    n_firms = uniqueN(estimation_frame$RIC),
    first_year = min(estimation_frame$Year), last_year = max(estimation_frame$Year),
    r_squared_total = safe_fitstat(model, 'r2'),
    adjusted_r_squared_total = safe_fitstat(model, 'ar2'),
    r_squared_within = safe_fitstat(model, 'wr2'),
    adjusted_r_squared_within = safe_fitstat(model, 'war2'),
    controls = ifelse(length(spec_info$controls) == 0, 'none', paste(spec_info$controls, collapse = ' | ')),
    fixed_effects = ifelse(length(spec_info$fixed_effects) == 0, 'none', paste(spec_info$fixed_effects, collapse = ' | ')),
    clustered_by = 'RIC', reference_topic = settings$reference,
    formula = paste(deparse(formula(model)), collapse = ' ')
  )

  wald <- cbind(
    data.table(
      channel = channel, specification = specification,
      null_hypothesis = 'all non-reference topic coefficients equal zero',
      n_topic_restrictions = length(topic_terms)
    ),
    joint_topic_wald(model, topic_terms, uniqueN(estimation_frame$RIC))
  )
  list(coefficients = coefficient_rows, overview = overview, wald = wald)
}

cat('Funciones, correcciones y especificaciones definidas correctamente.\n')
cat('Todavía no se ha estimado ningún modelo.\n')

# PAUSA 3: revisar y compartir la salida antes de continuar.

# ============================================================================
# 3. Estimar modelos principales M0-M3 ----
# ============================================================================
main_results <- list()
main_coefficient_records <- list()
main_overview_records <- list()
main_wald_records <- list()
record_counter <- 1L

for (channel in names(CHANNELS)) {
  settings <- CHANNELS[[channel]]
  frame <- primary_samples[[channel]]
  topics <- topic_variables(frame, settings)$nonreference
  main_results[[channel]] <- list()
  cat('Estimando ', channel, '...\n', sep = '')

  for (specification in names(SPECIFICATIONS)) {
    spec_info <- SPECIFICATIONS[[specification]]
    model_formula <- build_formula(topics, spec_info$controls, spec_info$fixed_effects)
    model <- fit_clustered_model(frame, model_formula)
    main_results[[channel]][[specification]] <- model
    collected <- collect_model_output(
      channel, specification, model, frame, topics, settings, spec_info
    )
    main_coefficient_records[[record_counter]] <- collected$coefficients
    main_overview_records[[record_counter]] <- collected$overview
    main_wald_records[[record_counter]] <- collected$wald
    record_counter <- record_counter + 1L
  }
}

main_coefficients <- rbindlist(main_coefficient_records, fill = TRUE)
main_overview <- rbindlist(main_overview_records, fill = TRUE)
main_wald <- rbindlist(main_wald_records, fill = TRUE)
topic_coefficients <- main_coefficients[term_role == 'topic_vs_reference']
topic_comparison <- dcast(
  topic_coefficients, channel + term ~ specification, value.var = 'coefficient'
)

cat('Especificaciones principales estimadas con efectos fijos absorbidos y errores agrupados por empresa.\n\n')
cat('Resumen de modelos. El R² total incluye los efectos fijos; para M2 y M3 se reporta también el R² within:\n')
print(main_overview[, .(
  channel, specification, n_obs_input, n_obs, observations_removed_as_fe_singletons, n_firms, r_squared_total, adjusted_r_squared_total,
  r_squared_within, adjusted_r_squared_within, controls, fixed_effects
)])
cat('\nPruebas conjuntas de Wald de todos los tópicos no omitidos:\n')
print(main_wald)
cat('\nCoeficientes temáticos frente a la referencia compartida:\n')
print(topic_comparison)

# PAUSA 4: revisar y compartir la salida antes de continuar.

# ============================================================================
# 4. Estimar robusteces ----
# ============================================================================
ROBUSTNESS_SPECS <- list(
  R0_primary_winsorized = list(
    sample = 'primary', controls = c('roa_w', 'leverage_w', 'log_size'),
    fixed_effects = c('RIC', 'Year'), role = 'preferred firm and year FE model'
  ),
  R1_primary_raw_controls = list(
    sample = 'primary', controls = c('roa', 'leverage', 'log_size'),
    fixed_effects = c('RIC', 'Year'), role = 'robustness without winsorization'
  ),
  R2_reduced_no_size = list(
    sample = 'reduced', controls = c('roa_w', 'leverage_w'),
    fixed_effects = c('RIC', 'Year'), role = 'robustness without size control'
  ),
  R3_alternative_log_mcap = list(
    sample = 'mcap', controls = c('roa_w', 'leverage_w', 'log_mcap'),
    fixed_effects = c('RIC', 'Year'), role = 'alternative market-size measure on its available sample'
  )
)
sample_lookup <- list(primary = primary_samples, reduced = reduced_samples, mcap = mcap_samples)

robustness_results <- list()
robustness_coefficient_records <- list()
robustness_overview_records <- list()
robustness_wald_records <- list()
record_counter <- 1L

for (channel in names(CHANNELS)) {
  settings <- CHANNELS[[channel]]
  robustness_results[[channel]] <- list()
  cat('Estimando robusteces de ', channel, '...\n', sep = '')

  for (specification in names(ROBUSTNESS_SPECS)) {
    spec_info <- ROBUSTNESS_SPECS[[specification]]
    frame <- sample_lookup[[spec_info$sample]][[channel]]
    topics <- topic_variables(frame, settings)$nonreference
    model_formula <- build_formula(topics, spec_info$controls, spec_info$fixed_effects)
    model <- fit_clustered_model(frame, model_formula)
    robustness_results[[channel]][[specification]] <- model
    collected <- collect_model_output(
      channel, specification, model, frame, topics, settings, spec_info
    )
    robustness_coefficient_records[[record_counter]] <- collected$coefficients
    robustness_overview_records[[record_counter]] <- collected$overview
    robustness_wald_records[[record_counter]] <- collected$wald
    record_counter <- record_counter + 1L
  }
}

robustness_coefficients <- rbindlist(robustness_coefficient_records, fill = TRUE)
robustness_overview <- rbindlist(robustness_overview_records, fill = TRUE)
robustness_wald <- rbindlist(robustness_wald_records, fill = TRUE)
robustness_topic_coefficients <- robustness_coefficients[term_role == 'topic_vs_reference']
robustness_topic_comparison <- dcast(
  robustness_topic_coefficients, channel + term ~ specification, value.var = 'coefficient'
)

cat('Robusteces estimadas.\n')
print(robustness_overview[, .(
  channel, specification, n_obs_input, n_obs, observations_removed_as_fe_singletons, n_firms, controls,
  r_squared_total, r_squared_within, adjusted_r_squared_within
)])
cat('\nPruebas conjuntas de Wald en las robusteces:\n')
print(robustness_wald)
cat('\nEstabilidad de coeficientes temáticos:\n')
print(robustness_topic_comparison)

# PAUSA 5: revisar y compartir la salida antes de continuar.

# ============================================================================
# 5. Guardar resultados y manifiesto ----
# ============================================================================
output_config <- list(
  stage = 'core-only topic regressions in R fixest with common conceptual reference',
  dependent_variable = DEPENDENT_VARIABLE,
  primary_controls = PRIMARY_CONTROLS,
  winsorization = list(
    variables = c('roa', 'leverage'), quantiles = c(0.01, 0.99),
    bounds = winsor_limits,
    population = 'common frozen master panel after audited latest-date control resolution',
    raw_variables_preserved = TRUE
  ),
  reference_topics = lapply(CHANNELS, function(x) x$reference),
  topic_sample_policy = list(
    hdbscan_minus_1_included = FALSE,
    cosine_reassignment_used = FALSE,
    firm_years_with_only_minus_1_included = FALSE,
    proportions_recomputed_over_retained_core_sentences = TRUE
  ),
  clustered_standard_errors = 'RIC',
  small_sample_correction = list(
    K.adj = TRUE, K.fixef = 'nonnested', G.adj = TRUE, G.df = 'min', t.df = 'min'
  ),
  main_specifications = SPECIFICATIONS,
  robustness_specifications = ROBUSTNESS_SPECS,
  wald_null = 'all non-reference topic coefficients equal zero',
  interpretation = 'conditional associations, not causal effects',
  input_config_sha256 = EXPECTED_CONFIG_SHA256,
  input_manifest_sha256 = EXPECTED_MANIFEST_SHA256,
  versions = versions
)

if (!SAVE_OUTPUTS) {
  cat('Ejecución de prueba completada: no se guardaron archivos.\n')
} else {
  if (dir.exists(OUTPUT_DIR)) stop('La salida ya existe y no se sobrescribirá: ', OUTPUT_DIR)
  temporary_output_dir <- paste0(OUTPUT_DIR, '_INCOMPLETE')
  if (dir.exists(temporary_output_dir)) stop('Existe una salida incompleta previa: ', temporary_output_dir)
  dir.create(temporary_output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(temporary_output_dir)) stop('No se pudo crear la carpeta temporal.')

  fwrite(sample_summary, file.path(temporary_output_dir, 'resumen_muestras_regresion.csv'))
  fwrite(winsor_audit, file.path(temporary_output_dir, 'auditoria_winsorizacion.csv'))
  fwrite(main_coefficients, file.path(temporary_output_dir, 'coeficientes_especificaciones_principales.csv'))
  fwrite(main_overview, file.path(temporary_output_dir, 'resumen_especificaciones_principales.csv'))
  fwrite(main_wald, file.path(temporary_output_dir, 'pruebas_wald_especificaciones_principales.csv'))
  fwrite(topic_comparison, file.path(temporary_output_dir, 'comparacion_coeficientes_topicos_principales.csv'))
  fwrite(robustness_coefficients, file.path(temporary_output_dir, 'coeficientes_robusteces.csv'))
  fwrite(robustness_overview, file.path(temporary_output_dir, 'resumen_robusteces.csv'))
  fwrite(robustness_wald, file.path(temporary_output_dir, 'pruebas_wald_robusteces.csv'))
  fwrite(robustness_topic_comparison, file.path(temporary_output_dir, 'comparacion_coeficientes_topicos_robusteces.csv'))

  for (channel in names(primary_samples)) {
    slug <- tolower(channel)
    fwrite(primary_samples[[channel]], file.path(temporary_output_dir, paste0(slug, '_muestra_principal_winsorizada.csv')))
  }
  saveRDS(main_results, file.path(temporary_output_dir, 'modelos_especificaciones_principales_fixest.rds'))
  saveRDS(robustness_results, file.path(temporary_output_dir, 'modelos_robusteces_fixest.rds'))
  jsonlite::write_json(output_config, file.path(temporary_output_dir, 'regresiones_topicos_R_config.json'), pretty = TRUE, auto_unbox = TRUE, null = 'null')

  output_files <- list.files(temporary_output_dir, full.names = TRUE)
  output_manifest <- setNames(lapply(output_files, file_sha256), basename(output_files))
  jsonlite::write_json(output_manifest, file.path(temporary_output_dir, 'regresiones_topicos_R_manifest.json'), pretty = TRUE, auto_unbox = TRUE)

  finalized_by_rename <- file.rename(temporary_output_dir, OUTPUT_DIR)
  if (!finalized_by_rename) {
    dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(OUTPUT_DIR)) stop('No se pudo crear la carpeta final alternativa.')
    source_files <- list.files(temporary_output_dir, full.names = TRUE)
    copied <- file.copy(source_files, OUTPUT_DIR, overwrite = FALSE, copy.date = TRUE)
    if (!all(copied)) stop('No se pudieron copiar todos los archivos a la carpeta final.')
    for (source_file in source_files) {
      target_file <- file.path(OUTPUT_DIR, basename(source_file))
      if (file_sha256(source_file) != file_sha256(target_file)) {
        stop('La copia final no coincide con: ', basename(source_file))
      }
    }
    cat('OneDrive bloqueó el cambio de nombre; se usó una copia verificada.\n')
    cat('La carpeta _INCOMPLETE puede conservarse temporalmente como respaldo.\n')
  }
  cat('Regresiones temáticas core-only en R guardadas en:', OUTPUT_DIR, '\n')
  cat('Especificaciones principales:', length(SPECIFICATIONS), 'por canal\n')
  cat('Robusteces:', length(ROBUSTNESS_SPECS), 'por canal\n')
  cat('Efectos fijos absorbidos con fixest: SÍ\n')
  cat('Errores estándar agrupados por empresa: SÍ\n')
  cat('Pruebas conjuntas de Wald guardadas: SÍ\n')
  cat('Manifiesto:', file.path(OUTPUT_DIR, 'regresiones_topicos_R_manifest.json'), '\n')
}
