# Construye las tablas del paper a partir de resultados core-only ya congelados.
# No reestima modelos ni modifica las bases analíticas.

# 1. Paquetes y rutas ----
options(stringsAsFactors = FALSE, width = 180)

required_packages <- c('data.table', 'jsonlite', 'digest')
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop('Faltan paquetes: ', paste(missing_packages, collapse = ', '))
}

library(data.table)
library(jsonlite)
library(digest)

PROJECT_DIR <- 'C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO'
REGRESSION_DIR <- file.path(
  PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
  'regresiones_topicos_core_only_v1'
)
FINANCIAL_DIR <- file.path(
  PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
  'heterogeneidad_financiera_topicos_core_only_v1'
)
TABLE_OUTPUT_DIR <- file.path(
  PROJECT_DIR, 'modificacion de topicos outliers', 'outputs',
  'tablas_paper_core_only_v1'
)
SAVE_OUTPUTS <- Sys.getenv('PAPER_TABLES_DRY_RUN', '0') != '1'

REGRESSION_MANIFEST <- file.path(
  REGRESSION_DIR, 'regresiones_topicos_R_manifest.json'
)
FINANCIAL_MANIFEST <- file.path(
  FINANCIAL_DIR, 'heterogeneidad_financiera_core_only_manifest.json'
)

# 2. Verificar las entradas congeladas ----
EXPECTED_REGRESSION_MANIFEST_SHA256 <-
  '54237363D8AAD0498A51D4AA330E22041C6CDC0082502AABE944D33A09F79232'
EXPECTED_FINANCIAL_MANIFEST_SHA256 <-
  '1B627C25693F85B416C5729935024F38E063F81F510AB023E545F12FB0DBD6E6'

file_sha256 <- function(path) {
  toupper(digest::digest(file = path, algo = 'sha256', serialize = FALSE))
}

verify_manifest <- function(directory, manifest_path, expected_manifest_hash) {
  if (!file.exists(manifest_path)) stop('No existe: ', manifest_path)
  if (file_sha256(manifest_path) != expected_manifest_hash) {
    stop('Cambió el manifiesto: ', basename(manifest_path))
  }
  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  for (filename in names(manifest)) {
    path <- file.path(directory, filename)
    if (!file.exists(path)) stop('No existe: ', path)
    if (file_sha256(path) != toupper(manifest[[filename]])) {
      stop('Huella incorrecta: ', filename)
    }
  }
  manifest
}

regression_manifest <- verify_manifest(
  REGRESSION_DIR, REGRESSION_MANIFEST,
  EXPECTED_REGRESSION_MANIFEST_SHA256
)
financial_manifest <- verify_manifest(
  FINANCIAL_DIR, FINANCIAL_MANIFEST,
  EXPECTED_FINANCIAL_MANIFEST_SHA256
)

if (dir.exists(TABLE_OUTPUT_DIR) && SAVE_OUTPUTS) {
  stop('La carpeta final ya existe y no se sobrescribirá: ', TABLE_OUTPUT_DIR)
}

# 3. Leer los resultados guardados ----
main_coefficients <- fread(file.path(
  REGRESSION_DIR, 'coeficientes_especificaciones_principales.csv'
))
main_overview <- fread(file.path(
  REGRESSION_DIR, 'resumen_especificaciones_principales.csv'
))
main_wald <- fread(file.path(
  REGRESSION_DIR, 'pruebas_wald_especificaciones_principales.csv'
))
financial_controls <- fread(file.path(
  FINANCIAL_DIR, 'asociaciones_directas_controles_financieros.csv'
))
financial_interactions <- fread(file.path(
  FINANCIAL_DIR, 'interacciones_topicos_caracteristicas_financieras.csv'
))
financial_wald <- fread(file.path(
  FINANCIAL_DIR, 'pruebas_wald_interacciones_financieras.csv'
))
financial_slopes <- fread(file.path(
  FINANCIAL_DIR, 'efectos_marginales_financieros_p25_p50_p75.csv'
))

# 4. Definir modelos, etiquetas y formato ----
SPEC_ORDER <- c(
  'M0_pooled_topics_only',
  'M1_pooled_primary_controls',
  'M2_historical_year_industry_fe',
  'M3_firm_year_fe_primary'
)
SPEC_LABELS <- c(
  M0_pooled_topics_only = 'M0',
  M1_pooled_primary_controls = 'M1',
  M2_historical_year_industry_fe = 'M2',
  M3_firm_year_fe_primary = 'M3'
)
CHANNEL_ORDER <- c('CEO', 'Facebook', 'Instagram')

TOPIC_LABELS <- data.table(
  channel = c(
    rep('CEO', 6), rep('Facebook', 4), rep('Instagram', 4)
  ),
  term = c(
    'CEO_T1_emissions_targets_decarbonization',
    'CEO_T2_sustainable_food_systems_production',
    'CEO_T3_waste_recycling_packaging',
    'CEO_T4_renewable_energy_power',
    'CEO_T5_sustainable_palm_oil_deforestation',
    'CEO_T6_climate_change_risks_challenges',
    'FB_T0_sustainable_food_systems_food_waste',
    'FB_T2_circular_packaging_plastics_recycling',
    'FB_T3_sustainable_textiles_responsible_sourcing',
    'FB_T4_renewable_energy_solar_power',
    'IG_T0_waste_reduction_circular_packaging_food_waste',
    'IG_T2_sustainable_materials_responsible_sourcing',
    'IG_T3_branded_sustainability_product_innovation',
    'IG_T4_plant_based_foods_sustainable_diets'
  ),
  topic_label = c(
    'Emissions targets and decarbonization',
    'Sustainable food systems and production',
    'Waste, recycling, and packaging',
    'Renewable energy and power generation',
    'Sustainable palm oil and deforestation',
    'Climate change risks and challenges',
    'Sustainable food systems and food waste',
    'Circular packaging, plastics, and recycling',
    'Sustainable textiles and responsible sourcing',
    'Renewable energy and solar power',
    'Waste reduction, circular packaging, and food waste',
    'Sustainable materials and responsible sourcing',
    'Branded sustainability and product innovation',
    'Plant-based foods and sustainable diets'
  ),
  topic_order = c(seq_len(6), seq_len(4), seq_len(4))
)

REFERENCE_LABELS <- c(
  CEO = 'General environmental sustainability discourse',
  Facebook = 'General environmental sustainability discourse',
  Instagram = 'General environmental sustainability discourse'
)

raw_stars <- function(p) {
  fcase(
    p < 0.01, '***',
    p < 0.05, '**',
    p < 0.10, '*',
    default = ''
  )
}

format_number <- function(x, digits = 2) {
  ifelse(is.na(x), '--', sprintf(paste0('%.', digits, 'f'), x))
}

format_p <- function(x) {
  ifelse(
    is.na(x), '--',
    ifelse(x < 0.001, '<.001', sub('^0', '', sprintf('%.3f', x)))
  )
}

latex_escape <- function(x) {
  x <- gsub('\\\\', '\\\\textbackslash{}', x)
  x <- gsub('([&_#%$])', '\\\\\\1', x, perl = TRUE)
  x
}

# 5. Preparar los resultados temáticos M0--M3 ----
topic_results <- main_coefficients[
  term_role == 'topic_vs_reference'
]
topic_results[, `:=`(
  effect_per_10pp = coefficient * 0.10,
  std_error_per_10pp = std_error_clustered_firm * 0.10,
  ci_95_lower_per_10pp = ci_95_lower * 0.10,
  ci_95_upper_per_10pp = ci_95_upper * 0.10,
  stars_raw = raw_stars(p_value)
)]
topic_results[, p_holm_topics := p.adjust(p_value, method = 'holm'),
  by = .(channel, specification)]
topic_results[, stars_holm := raw_stars(p_holm_topics)]
topic_results <- merge(
  topic_results, TOPIC_LABELS,
  by = c('channel', 'term'), all.x = TRUE, sort = FALSE
)
if (topic_results[is.na(topic_label), .N] > 0) {
  stop('Faltan etiquetas para algunos tópicos.')
}
topic_results[, specification := factor(
  specification, levels = SPEC_ORDER
)]
setorder(topic_results, channel, topic_order, specification)

overview_table <- copy(main_overview)
overview_table[, specification := factor(
  specification, levels = SPEC_ORDER
)]
wald_table <- copy(main_wald)
wald_table[, specification := factor(
  specification, levels = SPEC_ORDER
)]

topic_wide_csv <- dcast(
  topic_results,
  channel + topic_order + topic_label ~ specification,
  value.var = c(
    'effect_per_10pp', 'std_error_per_10pp', 'p_value',
    'p_holm_topics', 'ci_95_lower_per_10pp',
    'ci_95_upper_per_10pp'
  )
)

# 6. Construir las tablas LaTeX ----
build_topic_latex <- function(channel_name, star_type = c('raw', 'holm')) {
  star_type <- match.arg(star_type)
  channel_topics <- topic_results[channel == channel_name]
  channel_overview <- overview_table[channel == channel_name]
  channel_wald <- wald_table[channel == channel_name]
  setorder(channel_overview, specification)
  setorder(channel_wald, specification)
  star_column <- if (star_type == 'raw') 'stars_raw' else 'stars_holm'
  significance_note <- if (star_type == 'raw') {
    'Stars use conventional unadjusted coefficient p-values.'
  } else {
    'Stars use Holm-adjusted p-values across non-reference topics within each model.'
  }

  lines <- c(
    '\\begin{table}[H]',
    '\\centering',
    paste0(
      '\\caption{Environmental topics and Environmental Pillar Score: ',
      latex_escape(channel_name), '}'
    ),
    paste0('\\label{tab:topics_', tolower(channel_name), '_', star_type, '}'),
    '\\small',
    '\\resizebox{\\textwidth}{!}{%',
    '\\begin{tabular}{lcccc}',
    '\\hline',
    'Topic & M0 & M1 & M2 & M3 \\\\',
    '\\hline'
  )

  for (topic_index in sort(unique(channel_topics$topic_order))) {
    rows <- channel_topics[topic_order == topic_index]
    setorder(rows, specification)
    cells <- paste0(
      format_number(rows$effect_per_10pp), rows[[star_column]]
    )
    se_cells <- paste0('(', format_number(rows$std_error_per_10pp), ')')
    lines <- c(
      lines,
      paste0(
        latex_escape(rows$topic_label[[1]]), ' & ',
        paste(cells, collapse = ' & '), ' \\\\'
      ),
      paste0(' & ', paste(se_cells, collapse = ' & '), ' \\\\')
    )
  }

  controls_row <- c('No', 'Yes', 'Yes', 'Yes')
  year_fe_row <- c('No', 'No', 'Yes', 'Yes')
  industry_fe_row <- c('No', 'No', 'Yes', 'No')
  firm_fe_row <- c('No', 'No', 'No', 'Yes')
  n_row <- channel_overview$n_obs
  firms_row <- channel_overview$n_firms
  r2_row <- channel_overview$r_squared_total
  within_row <- channel_overview$r_squared_within
  wald_row <- channel_wald$wald_p_value

  lines <- c(
    lines,
    '\\hline',
    paste0('Observations & ', paste(n_row, collapse = ' & '), ' \\\\'),
    paste0('Firms & ', paste(firms_row, collapse = ' & '), ' \\\\'),
    paste0('Financial controls & ', paste(controls_row, collapse = ' & '), ' \\\\'),
    paste0('Year fixed effects & ', paste(year_fe_row, collapse = ' & '), ' \\\\'),
    paste0('Industry fixed effects & ', paste(industry_fe_row, collapse = ' & '), ' \\\\'),
    paste0('Firm fixed effects & ', paste(firm_fe_row, collapse = ' & '), ' \\\\'),
    paste0('$R^{2}$ & ', paste(format_number(r2_row, 3), collapse = ' & '), ' \\\\'),
    paste0('Within $R^{2}$ & ', paste(format_number(within_row, 3), collapse = ' & '), ' \\\\'),
    paste0('Joint Wald $p$ & ', paste(format_p(wald_row), collapse = ' & '), ' \\\\'),
    '\\hline',
    '\\end{tabular}%',
    '}',
    '\\begin{minipage}{0.98\\textwidth}',
    '\\footnotesize',
    paste0(
      '\\textit{Note.} Coefficients represent Environmental Pillar Score points ',
      'for a 10 percentage-point shift from the omitted reference topic, ',
      latex_escape(REFERENCE_LABELS[[channel_name]]),
      '. Firm-clustered standard errors are in parentheses. ',
      significance_note,
      ' $^{***}p<.01$, $^{**}p<.05$, $^{*}p<.10$.'
    ),
    '\\end{minipage}',
    '\\end{table}'
  )
  lines
}

financial_controls_M3 <- financial_controls[
  specification == 'M3_firm_year_fe_primary'
]
CONTROL_LABELS <- c(
  roa_w = 'Return on assets',
  leverage_w = 'Leverage',
  log_size = 'Firm size (log total assets)'
)

build_financial_control_latex <- function() {
  lines <- c(
    '\\begin{table}[H]',
    '\\centering',
    '\\caption{Direct financial associations in firm and year fixed-effects models}',
    '\\label{tab:financial_controls_m3}',
    '\\small',
    '\\begin{tabular}{lccc}',
    '\\hline',
    'Financial characteristic & CEO & Facebook & Instagram \\\\',
    '\\hline'
  )
  for (control in c('roa_w', 'leverage_w', 'log_size')) {
    rows <- financial_controls_M3[term == control]
    rows[, channel := factor(channel, levels = CHANNEL_ORDER)]
    setorder(rows, channel)
    cells <- paste0(format_number(rows$effect_per_1sd), rows$stars_holm)
    ses <- paste0('(', format_number(rows$std_error_per_1sd), ')')
    lines <- c(
      lines,
      paste0(
        CONTROL_LABELS[[control]], ' & ',
        paste(cells, collapse = ' & '), ' \\\\'
      ),
      paste0(' & ', paste(ses, collapse = ' & '), ' \\\\')
    )
  }
  m3_overview <- overview_table[specification == 'M3_firm_year_fe_primary']
  m3_overview[, channel := factor(channel, levels = CHANNEL_ORDER)]
  setorder(m3_overview, channel)
  lines <- c(
    lines,
    '\\hline',
    paste0('Observations & ', paste(m3_overview$n_obs, collapse = ' & '), ' \\\\'),
    paste0('Firms & ', paste(m3_overview$n_firms, collapse = ' & '), ' \\\\'),
    'Topic composition included & Yes & Yes & Yes \\\\',
    'Firm fixed effects & Yes & Yes & Yes \\\\',
    'Year fixed effects & Yes & Yes & Yes \\\\',
    '\\hline',
    '\\end{tabular}',
    '\\begin{minipage}{0.98\\textwidth}',
    '\\footnotesize',
    paste0(
      '\\textit{Note.} Coefficients are scaled to a one-standard-deviation ',
      'increase in each financial characteristic. Stars use Holm-adjusted ',
      'p-values across the three financial controls within each channel-model. ',
      'All models include the non-reference topic proportions. ',
      '$^{***}p<.01$, $^{**}p<.05$, $^{*}p<.10$.'
    ),
    '\\end{minipage}',
    '\\end{table}'
  )
  lines
}

financial_wald_F3 <- financial_wald[
  specification == 'F3_firm_year_fe'
]
MODERATOR_LABELS <- c(
  size = 'Firm size', roa = 'Return on assets', leverage = 'Leverage'
)

build_heterogeneity_latex <- function() {
  lines <- c(
    '\\begin{table}[H]',
    '\\centering',
    '\\caption{Joint financial heterogeneity tests in firm and year fixed-effects models}',
    '\\label{tab:financial_heterogeneity_f3}',
    '\\small',
    '\\begin{tabular}{lccc}',
    '\\hline',
    'Moderator & CEO & Facebook & Instagram \\\\',
    '\\hline'
  )
  for (moderator_name in c('size', 'roa', 'leverage')) {
    rows <- financial_wald_F3[moderator == moderator_name]
    rows[, channel := factor(channel, levels = CHANNEL_ORDER)]
    setorder(rows, channel)
    cells <- paste0(
      format_p(rows$wald_p_holm_all_nine), rows$stars_holm_all_nine
    )
    lines <- c(
      lines,
      paste0(
        MODERATOR_LABELS[[moderator_name]], ' & ',
        paste(cells, collapse = ' & '), ' \\\\'
      )
    )
  }
  lines <- c(
    lines,
    '\\hline',
    '\\end{tabular}',
    '\\begin{minipage}{0.98\\textwidth}',
    '\\footnotesize',
    paste0(
      '\\textit{Note.} Cells report Holm-adjusted p-values for the joint ',
      'null that all topic-by-moderator interactions equal zero. The correction ',
      'covers all nine channel-specification tests within each moderator. ',
      'All models include firm and year fixed effects and firm-clustered ',
      'standard errors. $^{***}p<.01$, $^{**}p<.05$, $^{*}p<.10$.'
    ),
    '\\end{minipage}',
    '\\end{table}'
  )
  lines
}

topic_tables_raw <- setNames(
  lapply(CHANNEL_ORDER, build_topic_latex, star_type = 'raw'),
  CHANNEL_ORDER
)
topic_tables_holm <- setNames(
  lapply(CHANNEL_ORDER, build_topic_latex, star_type = 'holm'),
  CHANNEL_ORDER
)
financial_control_table <- build_financial_control_latex()
heterogeneity_table <- build_heterogeneity_latex()

# 7. Revisar y guardar el paquete de tablas ----
cat('Entradas verificadas y tablas construidas en memoria.\n')
cat('Tópicos principales:', nrow(topic_results), 'coeficientes.\n')
cat('Controles financieros M3:', nrow(financial_controls_M3), 'coeficientes.\n')
cat('Pruebas de heterogeneidad F3:', nrow(financial_wald_F3), 'pruebas.\n')
cat('Modo de validación sin guardar:', !SAVE_OUTPUTS, '\n')

if (!SAVE_OUTPUTS) {
  cat('\nVista previa: tabla CEO con estrellas Holm\n')
  cat(paste(head(topic_tables_holm[['CEO']], 18), collapse = '\n'), '\n')
} else {
  temporary_output_dir <- paste0(TABLE_OUTPUT_DIR, '_INCOMPLETE')
  if (dir.exists(temporary_output_dir)) {
    stop('Existe una carpeta temporal previa: ', temporary_output_dir)
  }
  dir.create(temporary_output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(temporary_output_dir)) stop('No se pudo crear la carpeta temporal.')

  fwrite(topic_results, file.path(
    temporary_output_dir, 'resultados_topicos_M0_M3_largo.csv'
  ))
  fwrite(topic_wide_csv, file.path(
    temporary_output_dir, 'resultados_topicos_M0_M3_ancho.csv'
  ))
  fwrite(financial_controls, file.path(
    temporary_output_dir, 'resultados_controles_financieros_M1_M3.csv'
  ))
  fwrite(financial_interactions, file.path(
    temporary_output_dir, 'resultados_interacciones_financieras_completos.csv'
  ))
  fwrite(financial_wald, file.path(
    temporary_output_dir, 'resultados_wald_heterogeneidad_financiera.csv'
  ))
  fwrite(financial_slopes, file.path(
    temporary_output_dir, 'resultados_efectos_marginales_financieros.csv'
  ))

  for (channel_name in CHANNEL_ORDER) {
    slug <- tolower(channel_name)
    writeLines(
      topic_tables_raw[[channel_name]],
      file.path(temporary_output_dir, paste0(
        'tabla_topicos_', slug, '_M0_M3_estrellas_convencionales.tex'
      )),
      useBytes = TRUE
    )
    writeLines(
      topic_tables_holm[[channel_name]],
      file.path(temporary_output_dir, paste0(
        'tabla_topicos_', slug, '_M0_M3_estrellas_holm.tex'
      )),
      useBytes = TRUE
    )
  }
  writeLines(
    financial_control_table,
    file.path(temporary_output_dir, 'tabla_controles_financieros_M3.tex'),
    useBytes = TRUE
  )
  writeLines(
    heterogeneity_table,
    file.path(temporary_output_dir, 'tabla_heterogeneidad_financiera_F3.tex'),
    useBytes = TRUE
  )

  table_config <- list(
    stage = 'paper table construction from frozen core-only results',
    models_reestimated = FALSE,
    coefficient_scale_topics = 'Environmental Pillar Score points per 10 percentage-point topic shift',
    coefficient_scale_financial_controls = 'Environmental Pillar Score points per one control standard deviation',
    topic_reference = 'General environmental sustainability discourse',
    topic_table_star_variants = c('conventional unadjusted', 'Holm within channel-model'),
    direct_control_stars = 'Holm across three controls within channel-model',
    heterogeneity_joint_tests = 'Holm across nine tests within moderator',
    input_regression_manifest_sha256 = EXPECTED_REGRESSION_MANIFEST_SHA256,
    input_financial_manifest_sha256 = EXPECTED_FINANCIAL_MANIFEST_SHA256
  )
  jsonlite::write_json(
    table_config,
    file.path(temporary_output_dir, 'tablas_paper_core_only_config.json'),
    pretty = TRUE, auto_unbox = TRUE
  )

  output_files <- list.files(temporary_output_dir, full.names = TRUE)
  output_manifest <- setNames(
    lapply(output_files, file_sha256), basename(output_files)
  )
  manifest_path <- file.path(
    temporary_output_dir, 'tablas_paper_core_only_manifest.json'
  )
  jsonlite::write_json(
    output_manifest, manifest_path,
    pretty = TRUE, auto_unbox = TRUE
  )

  finalized <- file.rename(temporary_output_dir, TABLE_OUTPUT_DIR)
  if (!finalized) {
    dir.create(TABLE_OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
    source_files <- list.files(temporary_output_dir, full.names = TRUE)
    copied <- file.copy(
      source_files, TABLE_OUTPUT_DIR,
      overwrite = FALSE, copy.date = TRUE
    )
    if (!all(copied)) stop('No se pudieron copiar todas las tablas.')
    for (source_file in source_files) {
      target_file <- file.path(TABLE_OUTPUT_DIR, basename(source_file))
      if (file_sha256(source_file) != file_sha256(target_file)) {
        stop('Copia incorrecta: ', basename(source_file))
      }
    }
    cat('OneDrive bloqueó el cambio de nombre; se usó una copia verificada.\n')
  }

  cat('Paquete de tablas guardado en:', TABLE_OUTPUT_DIR, '\n')
  cat('Modelos reestimados: NO\n')
  cat('Tablas LaTeX:', length(list.files(
    TABLE_OUTPUT_DIR, pattern = '\\.tex$'
  )), '\n')
  cat('Manifiesto:', file.path(
    TABLE_OUTPUT_DIR, 'tablas_paper_core_only_manifest.json'
  ), '\n')
}
