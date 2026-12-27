# 9. Guardar heterogeneidad y asociaciones financieras

FINANCIAL_OUTPUT_DIR <- file.path(
  PROJECT_DIR,
  'modificacion de topicos outliers',
  'outputs',
  'heterogeneidad_financiera_topicos_core_only_v1'
)

REGRESSION_MANIFEST_PATH <- file.path(
  OUTPUT_DIR,
  'regresiones_topicos_R_manifest.json'
)

EXPECTED_REGRESSION_MANIFEST_SHA256 <-
  '54237363D8AAD0498A51D4AA330E22041C6CDC0082502AABE944D33A09F79232'

if (!file.exists(REGRESSION_MANIFEST_PATH)) {
  stop('No existe el manifiesto de las regresiones principales.')
}

if (
  file_sha256(REGRESSION_MANIFEST_PATH) !=
  EXPECTED_REGRESSION_MANIFEST_SHA256
) {
  stop('Cambió el manifiesto de las regresiones principales.')
}

required_objects <- c(
  'financial_control_results',
  'financial_interaction_results',
  'financial_interaction_wald',
  'financial_simple_slopes',
  'financial_interaction_models'
)

missing_objects <- required_objects[
  !vapply(required_objects, exists, logical(1), inherits = TRUE)
]

if (length(missing_objects) > 0) {
  stop(
    'Faltan objetos antes de guardar: ',
    paste(missing_objects, collapse = ', ')
  )
}

if (dir.exists(FINANCIAL_OUTPUT_DIR)) {
  stop(
    'La carpeta final ya existe y no se sobrescribirá: ',
    FINANCIAL_OUTPUT_DIR
  )
}

financial_control_highlights <- financial_control_results[
  p_holm_controls < 0.10
]

financial_interaction_highlights <- financial_interaction_results[
  p_holm_within_model < 0.10
]

financial_wald_highlights <- financial_interaction_wald[
  wald_p_holm_all_nine < 0.10
]

financial_control_M3 <- financial_control_results[
  specification == 'M3_firm_year_fe_primary'
]

common_channel_doc_ids <- Reduce(
  intersect,
  lapply(primary_samples, function(frame) frame$doc_id)
)

common_channel_firms <- uniqueN(
  primary_samples[['CEO']][
    doc_id %in% common_channel_doc_ids,
    RIC
  ]
)

financial_analysis_config <- list(
  stage = 'exploratory financial associations and topic heterogeneity',
  dependent_variable = DEPENDENT_VARIABLE,
  channels = names(CHANNELS),
  topic_sample_policy = list(
    hdbscan_minus_1_included = FALSE,
    cosine_reassignment_used = FALSE,
    proportions_recomputed_over_retained_core_sentences = TRUE
  ),
  direct_financial_controls = c(
    'roa_w', 'leverage_w', 'log_size'
  ),
  moderators = names(FINANCIAL_MODERATORS),
  moderator_standardization =
    'within each channel primary sample; mean zero and standard deviation one',
  interaction_interpretation =
    'change in the topic-score association for a one-standard-deviation increase in the moderator',
  main_interaction_scale =
    'Environmental Pillar Score points per 10 percentage-point topic shift and one moderator SD',
  interaction_specifications = FINANCIAL_HETEROGENEITY_SPECS,
  clustered_standard_errors = 'RIC',
  small_sample_correction = list(
    K.adj = TRUE,
    K.fixef = 'nonnested',
    G.adj = TRUE,
    G.df = 'min',
    t.df = 'min'
  ),
  multiple_testing = list(
    individual_interactions =
      'Holm within moderator-channel-specification across non-reference topics',
    joint_wald_across_channels =
      'Holm across the three channels within moderator-specification',
    joint_wald_all_nine =
      'Holm across all nine channel-specification tests within moderator',
    direct_financial_controls =
      'Holm across ROA, leverage, and log_size within channel-specification'
  ),
  marginal_effect_levels = c(0.25, 0.50, 0.75),
  all_three_channels_complete_case_overlap = list(
    firm_years = length(common_channel_doc_ids),
    firms = common_channel_firms,
    pooled_single_equation_estimated = FALSE,
    reason = paste(
      'Only 57 firm-years and 26 firms have all three channels,',
      'and topic taxonomies differ across channels.'
    )
  ),
  interpretation =
    'exploratory conditional associations and moderation, not causal effects',
  source_integration_config_sha256 = EXPECTED_CONFIG_SHA256,
  source_integration_manifest_sha256 = EXPECTED_MANIFEST_SHA256,
  source_regression_manifest_path = REGRESSION_MANIFEST_PATH,
  source_regression_manifest_sha256 =
    EXPECTED_REGRESSION_MANIFEST_SHA256,
  versions = versions
)

temporary_output_dir <- paste0(
  FINANCIAL_OUTPUT_DIR,
  '_INCOMPLETE'
)

if (dir.exists(temporary_output_dir)) {
  stop(
    'Existe una carpeta temporal previa: ',
    temporary_output_dir
  )
}

dir.create(
  temporary_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(temporary_output_dir)) {
  stop('No se pudo crear la carpeta temporal.')
}

fwrite(
  financial_control_results,
  file.path(
    temporary_output_dir,
    'asociaciones_directas_controles_financieros.csv'
  )
)

fwrite(
  financial_control_highlights,
  file.path(
    temporary_output_dir,
    'asociaciones_directas_controles_financieros_holm_p10.csv'
  )
)

fwrite(
  financial_control_M3,
  file.path(
    temporary_output_dir,
    'asociaciones_directas_controles_financieros_M3.csv'
  )
)

fwrite(
  financial_interaction_results,
  file.path(
    temporary_output_dir,
    'interacciones_topicos_caracteristicas_financieras.csv'
  )
)

fwrite(
  financial_interaction_highlights,
  file.path(
    temporary_output_dir,
    'interacciones_topicos_caracteristicas_financieras_holm_p10.csv'
  )
)

fwrite(
  financial_interaction_wald,
  file.path(
    temporary_output_dir,
    'pruebas_wald_interacciones_financieras.csv'
  )
)

fwrite(
  financial_wald_highlights,
  file.path(
    temporary_output_dir,
    'pruebas_wald_interacciones_financieras_holm_p10.csv'
  )
)

fwrite(
  financial_simple_slopes,
  file.path(
    temporary_output_dir,
    'efectos_marginales_financieros_p25_p50_p75.csv'
  )
)

saveRDS(
  financial_interaction_models,
  file.path(
    temporary_output_dir,
    'modelos_interacciones_financieras_fixest.rds'
  )
)

jsonlite::write_json(
  financial_analysis_config,
  file.path(
    temporary_output_dir,
    'heterogeneidad_financiera_core_only_config.json'
  ),
  pretty = TRUE,
  auto_unbox = TRUE,
  null = 'null'
)

output_files <- list.files(
  temporary_output_dir,
  full.names = TRUE
)

output_manifest <- setNames(
  lapply(output_files, file_sha256),
  basename(output_files)
)

manifest_path <- file.path(
  temporary_output_dir,
  'heterogeneidad_financiera_core_only_manifest.json'
)

jsonlite::write_json(
  output_manifest,
  manifest_path,
  pretty = TRUE,
  auto_unbox = TRUE
)

finalized_by_rename <- file.rename(
  temporary_output_dir,
  FINANCIAL_OUTPUT_DIR
)

if (!finalized_by_rename) {
  dir.create(
    FINANCIAL_OUTPUT_DIR,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(FINANCIAL_OUTPUT_DIR)) {
    stop('No se pudo crear la carpeta final alternativa.')
  }

  source_files <- list.files(
    temporary_output_dir,
    full.names = TRUE
  )

  copied <- file.copy(
    source_files,
    FINANCIAL_OUTPUT_DIR,
    overwrite = FALSE,
    copy.date = TRUE
  )

  if (!all(copied)) {
    stop('No se pudieron copiar todos los archivos.')
  }

  for (source_file in source_files) {
    target_file <- file.path(
      FINANCIAL_OUTPUT_DIR,
      basename(source_file)
    )

    if (
      file_sha256(source_file) !=
      file_sha256(target_file)
    ) {
      stop(
        'La copia final no coincide con: ',
        basename(source_file)
      )
    }
  }

  cat(
    'OneDrive bloqueó el cambio de nombre; se utilizó una copia verificada.\n'
  )
}

cat(
  'Análisis financiero exploratorio guardado en:',
  FINANCIAL_OUTPUT_DIR,
  '\n'
)

cat(
  'Asociaciones directas guardadas:',
  nrow(financial_control_results),
  '\n'
)

cat(
  'Interacciones guardadas:',
  nrow(financial_interaction_results),
  '\n'
)

cat(
  'Pruebas conjuntas de Wald guardadas:',
  nrow(financial_interaction_wald),
  '\n'
)

cat(
  'Efectos marginales guardados:',
  nrow(financial_simple_slopes),
  '\n'
)

cat(
  'Manifiesto:',
  file.path(
    FINANCIAL_OUTPUT_DIR,
    'heterogeneidad_financiera_core_only_manifest.json'
  ),
  '\n'
)
