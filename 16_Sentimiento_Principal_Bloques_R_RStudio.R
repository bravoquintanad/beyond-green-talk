# ============================================================================
# 16_Sentimiento_Principal_Bloques_R_RStudio.R
#
# Propósito
#   El puntaje de
#   sentimiento del texto completo pasa a ser la MEDIDA PRINCIPAL del paper y
#   el puntaje anterior (primeros 10.000 caracteres) se deja de usar.
#   Este script vuelve a estimar TODOS los análisis de
#   sentimiento del paper con el puntaje nuevo:
#
#     1. Modelos principales M0, M1, M2 y M3 (tabla de sentimiento del paper).
#     2. Robusteces de controles R0 a R4 (texto de la sección 4.4 y suplemento).
#     3. Diagnósticos de muestra D0 a D5 (submuestras con contenido ambiental
#        y del corpus de tópicos).
#     4. Efectos fijos de región en M2.
#     5. Sentimiento del texto ambiental, como robustez.
#     6. Descriptivos de sentimiento para la Tabla 2 (muestra de estimación de M2).
#
#   Puntaje nuevo: GPT-4o mini (gpt-4o-mini-2024-07-18), cada texto dividido en
#   bloques de hasta 10.000 caracteres y promediado por largo (cuaderno
#   12_Sentimiento_GPT_bloques_y_ambiental, corrida del 23-12-2026).
#
#   Especificación idéntica a la del paper (regresiones_sentimientos_emociones_R
#   _config.json). Los efectos "por una desviación estándar" usan la desviación
#   estándar del puntaje en la muestra principal de cada canal, igual que antes.
#
#   Control de calidad: el mismo código se corre primero con el puntaje
#   anterior y se compara con los coeficientes guardados; todas las filas deben
#   coincidir. Eso confirma que las muestras y especificaciones son las mismas.
#
# No modifica salidas previas: escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)

rm(list = ls())   # parte de cero, sin variables de otros scripts

PROJECT_DIR <- "C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO"
GPT_DIR     <- "C:/Users/bravo/OneDrive/Desktop/sentimiento_gpt_bloques_v1"
OUTPUT_DIR  <- file.path(PROJECT_DIR, "modificacion de topicos outliers",
                         "outputs", "sentimiento_principal_bloques_v1")

SENTIMENT_DIR <- file.path(PROJECT_DIR, "05_integracion", "outputs",
                           "05_regresiones_sentimientos_emociones", "full_communication_v1")
ARCH_GPT  <- file.path(GPT_DIR, "sentimiento_gpt_bloques_firm_year.csv")
ARCH_BASE <- file.path(PROJECT_DIR, "01_inputs_congelados", "ceo", "04_BasePanelESG_SentEmoc.csv")
for (f in c(SENTIMENT_DIR, ARCH_GPT, ARCH_BASE)) if (!file.exists(f)) stop("No encuentro: ", f)
if (dir.exists(OUTPUT_DIR)) stop("La salida ya existe y no se sobrescribirá: ", OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = "CEO", facebook = "Facebook", instagram = "Instagram")
SENTIMENT_VARIABLE <- c(ceo = "sentiment_raw_text",
                        facebook = "sentiment_posts_fb_vector",
                        instagram = "sentiment_posts_ig_vector")
DV <- "Environmental Pillar Score"
SSC <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
W3 <- c("roa_w", "leverage_w", "log_size")

# Especificaciones del paper: grupo, nombre, muestra, controles, efectos fijos
SPECS <- rbindlist(list(
  list("principal", "M0_pooled_text_only",            "primary",  "",                                   ""),
  list("principal", "M1_pooled_primary_controls",     "primary",  paste(W3, collapse = "+"),            ""),
  list("principal", "M2_historical_year_industry_fe", "primary",  paste(W3, collapse = "+"),            "Year + Industry_Group"),
  list("principal", "M3_firm_year_fe_primary",        "primary",  paste(W3, collapse = "+"),            "RIC + Year"),
  list("controles", "R0_primary_winsorized",          "primary",  paste(W3, collapse = "+"),            "RIC + Year"),
  list("controles", "R1_primary_raw_controls",        "primary",  "roa+leverage+log_size",              "RIC + Year"),
  list("controles", "R2_reduced_no_size",             "primary",  "roa_w+leverage_w",                   "RIC + Year"),
  list("controles", "R3_alternative_log_mcap",        "mcap",     "roa_w+leverage_w+log_mcap",          "RIC + Year"),
  list("controles", "R4_historical_all_four_raw",     "mcap",     "roa+leverage+log_size+log_mcap",     "RIC + Year"),
  list("diagnostico", "D0_full_M2_year_industry",          "primary",       paste(W3, collapse = "+"), "Year + Industry_Group"),
  list("diagnostico", "D1_environmental_M2_year_industry", "environmental", paste(W3, collapse = "+"), "Year + Industry_Group"),
  list("diagnostico", "D2_topic_corpus_M2_year_industry",  "topic_corpus",  paste(W3, collapse = "+"), "Year + Industry_Group"),
  list("diagnostico", "D3_full_M3_firm_year",              "primary",       paste(W3, collapse = "+"), "RIC + Year"),
  list("diagnostico", "D4_environmental_M3_firm_year",     "environmental", paste(W3, collapse = "+"), "RIC + Year"),
  list("diagnostico", "D5_topic_corpus_M3_firm_year",      "topic_corpus",  paste(W3, collapse = "+"), "RIC + Year"),
  list("region", "M2 + región",     "primary", paste(W3, collapse = "+"), "Year + Industry_Group + Continent"),
  list("region", "M2 + región×año", "primary", paste(W3, collapse = "+"), "Year^Continent + Industry_Group")
))
setnames(SPECS, c("grupo", "specification", "sample", "controls", "fe"))

muestra <- function(s, nombre) {
  switch(nombre,
         primary       = s,
         mcap          = s[!is.na(log_mcap)],
         environmental = s[has_finbert_environmental_content == TRUE],
         topic_corpus  = s[in_final_dictionary_topic_corpus == TRUE])
}

estimar <- function(datos, x, controls, fe, sd_x) {
  rhs <- if (controls == "") x else paste(x, controls, sep = " + ")
  f <- as.formula(paste0("`", DV, "` ~ ", rhs, if (fe != "") paste(" |", fe) else ""))
  m <- feols(f, data = datos, vcov = ~RIC, ssc = SSC)
  ct <- coeftable(m)
  data.table(coef_raw = ct[x, 1], se_raw = ct[x, 2], p = ct[x, 4],
             coef_sd = ct[x, 1] * sd_x, se_sd = ct[x, 2] * sd_x,
             n = nobs(m), firms = uniqueN(datos[obs(m), RIC]), r2 = r2(m, "r2"),
             muestra_m = list(obs(m)))
}

gpt <- fread(ARCH_GPT)
continente <- unique(fread(ARCH_BASE, select = c("RIC", "Continent")))

resultados <- list(); descriptivos <- list(); ambiental <- list()
for (ch in names(CHANNELS)) {
  s <- fread(file.path(SENTIMENT_DIR, paste0(ch, "_sentiment_muestra_principal_winsorizada.csv")))
  s[, sent_anterior := get(SENTIMENT_VARIABLE[[ch]])]
  s <- merge(s, gpt[medida == "texto_completo" & canal == ch, .(RIC, Year, sent_bloques = sentimiento)],
             by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, gpt[medida == "texto_ambiental" & canal == ch, .(RIC, Year, sent_ambiental = sentimiento)],
             by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, continente, by = "RIC", all.x = TRUE)
  if (s[is.na(sent_bloques), .N] > 0) stop("Faltan puntajes nuevos en ", ch)

  for (medida in c("sent_anterior", "sent_bloques")) {
    sd_x <- sd(s[[medida]])            # desviación estándar en la muestra principal del canal
    for (i in seq_len(nrow(SPECS))) {
      sp <- SPECS[i]
      if (medida == "sent_anterior" && sp$grupo == "region") next
      r <- estimar(muestra(s, sp$sample), medida, sp$controls, sp$fe, sd_x)
      resultados[[length(resultados) + 1]] <- cbind(
        data.table(channel = CHANNELS[[ch]], medida = medida, grupo = sp$grupo,
                   specification = sp$specification, sd_muestra_principal = sd_x), r)
    }
  }

  # Descriptivos de sentimiento en la muestra de estimación de M2 (Tabla 2)
  m2 <- resultados[[length(resultados) - nrow(SPECS) + 3]]
  stopifnot(m2$specification == "M2_historical_year_industry_fe", m2$medida == "sent_bloques")
  e <- s[m2$muestra_m[[1]]]
  descriptivos[[ch]] <- data.table(channel = CHANNELS[[ch]], firm_years = nrow(e), firms = uniqueN(e$RIC),
                                   mean_sent_bloques = mean(e$sent_bloques), sd_sent_bloques = sd(e$sent_bloques),
                                   mean_sent_anterior = mean(e$sent_anterior), sd_sent_anterior = sd(e$sent_anterior))

  # Texto ambiental: submuestra con texto ambiental; también el puntaje nuevo en esa submuestra
  s_env <- s[!is.na(sent_ambiental)]
  for (medida in c("sent_bloques", "sent_ambiental")) {
    sd_x <- sd(s_env[[medida]])
    for (mod in c("M2_historical_year_industry_fe", "M3_firm_year_fe_primary")) {
      sp <- SPECS[specification == mod]
      r <- estimar(s_env, medida, sp$controls, sp$fe, sd_x)
      ambiental[[length(ambiental) + 1]] <- cbind(
        data.table(channel = CHANNELS[[ch]], medida = medida, specification = mod,
                   sd_submuestra_ambiental = sd_x), r)
    }
  }
}
res <- rbindlist(resultados)[, muestra_m := NULL]
amb <- rbindlist(ambiental)[, muestra_m := NULL]
des <- rbindlist(descriptivos)
sig <- function(p) fifelse(p < .01, "***", fifelse(p < .05, "**", fifelse(p < .10, "*", "")))
res[, sig := sig(p)]; amb[, sig := sig(p)]

# ---- Control de calidad: el puntaje anterior debe reproducir lo guardado ----
guardado <- rbindlist(lapply(c("coeficientes_modelos_principales.csv", "coeficientes_robusteces_controles.csv",
                               "coeficientes_diagnosticos_muestra.csv"),
                             function(f) fread(file.path(SENTIMENT_DIR, f))))
guardado <- unique(guardado[family == "sentiment" & term_role == "sentiment",
                            .(channel, specification, coef_g = coefficient_raw,
                              se_g = std_error_clustered_firm_raw, coef_sd_g = effect_per_primary_sd)])
check <- merge(res[medida == "sent_anterior", .(channel, specification, coef_raw, se_raw, coef_sd)],
               guardado, by = c("channel", "specification"))
check[, coincide := abs(coef_raw - coef_g) < 1e-6 & abs(se_raw - se_g) < 1e-6 & abs(coef_sd - coef_sd_g) < 1e-6]

fwrite(res, file.path(OUTPUT_DIR, "coeficientes_sentimiento_todos.csv"))
fwrite(amb, file.path(OUTPUT_DIR, "coeficientes_sentimiento_ambiental.csv"))
fwrite(des, file.path(OUTPUT_DIR, "descriptivos_sentimiento_tabla2.csv"))
fwrite(check, file.path(OUTPUT_DIR, "control_calidad_replica_anterior.csv"))

cat("\n==== Control de calidad: puntaje anterior vs. guardado (todo debe ser TRUE) ====\n")
cat("Filas comparadas:", nrow(check), "| coinciden:", sum(check$coincide), "\n")
cat("\n==== Descriptivos de sentimiento (muestra de estimación de M2) ====\n")
print(des[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])
cat("\n==== Puntaje NUEVO (texto completo): modelos, por una desviación estándar ====\n")
print(res[medida == "sent_bloques",
          .(channel, grupo, specification, coef_sd = round(coef_sd, 2), se_sd = round(se_sd, 2),
            p = round(p, 3), sig, n, firms, r2 = round(r2, 3))])
cat("\n==== Texto ambiental vs. texto completo en la submuestra ambiental (por una DE) ====\n")
print(amb[, .(channel, medida, specification, coef_sd = round(coef_sd, 2), se_sd = round(se_sd, 2),
              p = round(p, 3), sig, n, firms)])
cat("\nResultados en:", OUTPUT_DIR, "\n")
