# ============================================================================
# 19_Tamano_en_USD_R_RStudio.R
#
# Proposito
#   Volver a estimar los modelos del paper con el tamano de la empresa
#   (log de activos totales) y la capitalizacion de mercado en DOLARES (USD),
#   en vez de la moneda de cada pais. ROA y apalancamiento no cambian porque
#   son razones dentro de la misma moneda.
#
#   Cada modelo se estima dos veces: con el tamano original (moneda local) y
#   con el tamano en USD. La version "local" debe reproducir los numeros del
#   paper; asi se comprueba que las muestras y especificaciones son las mismas.
#
# Entradas: las mismas muestras del paper + controles_financieros_278_usd.csv
#   (descargado con 00_Descarga_LSEG_controles_USD.py).
# No modifica salidas previas: escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)
rm(list = ls())

# ---- Rutas (revisar que existan) ----
PROJECT_DIR <- "C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO"
USD_FILE    <- file.path(PROJECT_DIR, "01_inputs_congelados", "finanzas", "controles_financieros_278_usd.csv")
GPT_DIR     <- "C:/Users/bravo/OneDrive/Desktop/sentimiento_gpt_bloques_v1"
CLAUDE_DIR  <- "C:/Users/bravo/OneDrive/Desktop/sentimiento_claude_v1"

RAW_FILE      <- file.path(PROJECT_DIR, "01_inputs_congelados", "finanzas", "controles_financieros_278_raw.csv")
BASE_FILE     <- file.path(PROJECT_DIR, "01_inputs_congelados", "ceo", "04_BasePanelESG_SentEmoc.csv")
TOPIC_DIR     <- file.path(PROJECT_DIR, "modificacion de topicos outliers", "outputs", "regresiones_topicos_core_only_v1")
REASSIGN_DIR  <- file.path(PROJECT_DIR, "05_integracion", "outputs", "03_regresiones_topicos", "expanded85_v1", "ceo_k07_fb_k05_ig_k05")
SENTIMENT_DIR <- file.path(PROJECT_DIR, "05_integracion", "outputs", "05_regresiones_sentimientos_emociones", "full_communication_v1")
OUTPUT_DIR    <- file.path(PROJECT_DIR, "modificacion de topicos outliers", "outputs", "tamano_en_usd_v1")

for (f in c(USD_FILE, RAW_FILE, BASE_FILE, TOPIC_DIR, REASSIGN_DIR, SENTIMENT_DIR, GPT_DIR, CLAUDE_DIR)) {
  if (!file.exists(f)) stop("No encuentro: ", f)
}
if (dir.exists(OUTPUT_DIR)) stop("La salida ya existe y no se sobrescribira: ", OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

DV  <- "Environmental Pillar Score"
SSC <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
FE  <- c(M0 = "", M1 = "", M2 = "Year + Industry_Group", M3 = "RIC + Year")
sig <- function(p) fifelse(p < .01, "***", fifelse(p < .05, "**", fifelse(p < .10, "*", "")))

# ============================================================================
# 1. Tabla de conversion: tamano y market cap en USD para cada empresa-ano
# ============================================================================
raw <- fread(RAW_FILE)
usd <- fread(USD_FILE)
if (nrow(raw) != nrow(usd) || any(raw$RIC != usd$RIC) || any(raw$Year != usd$Year) || any(raw$Date != usd$Date)) {
  stop("El archivo en USD no tiene las mismas filas que la base original.")
}
conv <- data.table(
  RIC = raw$RIC, Year = raw$Year,
  key_size     = round(raw$log_size, 6),
  log_size_usd = log(abs(usd$TotalAssets_USD)),
  key_mcap     = round(raw$log_mcap, 6),
  log_mcap_usd = log(abs(usd$MarketCap_USD))
)
cat("Empresa-anos en la base:", nrow(conv), "| sin activos USD:", sum(is.na(conv$log_size_usd)),
    "| sin market cap USD:", sum(is.na(conv$log_mcap_usd)), "\n")

# Agrega log_size_usd y log_mcap_usd a una muestra (une por empresa, ano y tamano original)
agregar_usd <- function(s) {
  s <- copy(s)
  s[, row_id := .I]
  s[, key_size := round(log_size, 6)]
  a <- unique(conv[!is.na(key_size), .(RIC, Year, key_size, log_size_usd)], by = c("RIC", "Year", "key_size"))
  s <- merge(s, a, by = c("RIC", "Year", "key_size"), all.x = TRUE, sort = FALSE)
  s[, key_mcap := round(log_mcap, 6)]
  b <- unique(conv[!is.na(key_mcap), .(RIC, Year, key_mcap, log_mcap_usd)], by = c("RIC", "Year", "key_mcap"))
  s <- merge(s, b, by = c("RIC", "Year", "key_mcap"), all.x = TRUE, sort = FALSE)
  setorder(s, row_id)
  if (s[!is.na(log_size) & is.na(log_size_usd), .N] > 0) {
    stop("Hay ", s[!is.na(log_size) & is.na(log_size_usd), .N], " empresa-anos sin tamano en USD.")
  }
  s
}

# ============================================================================
# 2. Funciones de estimacion
# ============================================================================
ajustar <- function(datos, x_terms, controls, fe) {
  rhs <- paste(c(x_terms, controls), collapse = " + ")
  f <- as.formula(paste0("`", DV, "` ~ ", rhs, if (fe != "") paste(" |", fe) else ""))
  feols(f, data = datos, vcov = ~RIC, ssc = SSC)
}
wald_conjunto <- function(m, terms, n_firms) {
  b <- coef(m)[terms]; V <- vcov(m)[terms, terms, drop = FALSE]
  stat <- as.numeric(crossprod(b, qr.solve(V, b))) / length(terms)
  pf(stat, length(terms), n_firms - 1, lower.tail = FALSE)
}
controles <- function(version, tipo = "primary") {
  size <- if (version == "local") "log_size" else "log_size_usd"
  mcap <- if (version == "local") "log_mcap" else "log_mcap_usd"
  switch(tipo,
         primary = c("roa_w", "leverage_w", size),
         raw     = c("roa", "leverage", size),
         mcap    = c("roa_w", "leverage_w", mcap),
         none    = character(0))
}
VERSIONES <- c("local", "usd")

# ============================================================================
# 3. Topicos (Tablas 3, S4, S7, S12 y S17)
# ============================================================================
TOPIC_CH <- c(ceo = "CEO", facebook = "FB", instagram = "IG")
continente <- unique(fread(BASE_FILE, select = c("RIC", "Continent")), by = "RIC")
top_res <- list()

estimar_topicos <- function(frame, ch, version_datos, etiqueta_muestra) {
  pref <- TOPIC_CH[[ch]]
  tcols <- grep(paste0("^", pref, "_T[0-9]"), names(frame), value = TRUE)
  ref <- grep("general", tcols, value = TRUE)
  topics <- setdiff(tcols, ref)
  frame[, specific_share := 1 - get(ref)]
  out <- list()
  specs <- list(
    list("M0", "none", FE[["M0"]]), list("M1", "primary", FE[["M1"]]),
    list("M2", "primary", FE[["M2"]]), list("M3", "primary", FE[["M3"]]),
    list("R1_raw_M3", "raw", FE[["M3"]]), list("R3_mcap_M3", "mcap", FE[["M3"]]),
    list("M2_region", "primary", "Year + Industry_Group + Continent"),
    list("M2_regionxyear", "primary", "Year^Continent + Industry_Group"))
  for (v in VERSIONES) for (sp in specs) {
    if (etiqueta_muestra == "reasignado" && !sp[[1]] %in% c("M2", "M3")) next
    d <- frame
    ctr <- controles(v, sp[[2]])
    if (sp[[2]] == "mcap") d <- d[!is.na(get(if (v == "local") "log_mcap" else "log_mcap_usd"))]
    if (grepl("region", sp[[1]]) && !"Continent" %in% names(d)) d <- merge(d, continente, by = "RIC", all.x = TRUE)
    # topicos individuales
    if (!grepl("region", sp[[1]])) {
      m <- ajustar(d, topics, ctr, sp[[3]]); ct <- coeftable(m); nf <- uniqueN(d[obs(m), RIC])
      for (t in topics) out[[length(out) + 1]] <- data.table(
        muestra = etiqueta_muestra, channel = pref, version = v, spec = sp[[1]], term = t,
        coef_10pp = ct[t, 1] / 10, se_10pp = ct[t, 2] / 10, p = ct[t, 4], n = nobs(m), firms = nf)
      out[[length(out) + 1]] <- data.table(
        muestra = etiqueta_muestra, channel = pref, version = v, spec = sp[[1]], term = "Wald conjunto (p)",
        coef_10pp = NA_real_, se_10pp = NA_real_, p = wald_conjunto(m, topics, nf), n = nobs(m), firms = nf)
    }
    # medida agregada (H1)
    if (sp[[1]] %in% c("M2", "M3", "M2_region", "M2_regionxyear")) {
      m <- ajustar(d, "specific_share", ctr, sp[[3]]); ct <- coeftable(m)
      out[[length(out) + 1]] <- data.table(
        muestra = etiqueta_muestra, channel = pref, version = v, spec = sp[[1]], term = "Aggregate specific content (H1)",
        coef_10pp = ct["specific_share", 1] / 10, se_10pp = ct["specific_share", 2] / 10,
        p = ct["specific_share", 4], n = nobs(m), firms = uniqueN(d[obs(m), RIC]))
    }
  }
  rbindlist(out)
}

topic_samples <- list()
for (ch in names(TOPIC_CH)) {
  f <- agregar_usd(fread(file.path(TOPIC_DIR, paste0(ch, "_muestra_principal_winsorizada.csv"))))
  topic_samples[[ch]] <- f
  top_res[[length(top_res) + 1]] <- estimar_topicos(f, ch, NULL, "core_only")
  r <- agregar_usd(fread(file.path(REASSIGN_DIR, paste0(ch, "_muestra_principal_winsorizada.csv"))))
  top_res[[length(top_res) + 1]] <- estimar_topicos(r, ch, NULL, "reasignado")
}
top_res <- rbindlist(top_res)

# ============================================================================
# 4. Heterogeneidad financiera (Tablas S9, S10, S11)
# ============================================================================
z <- function(x) (x - mean(x)) / sd(x)
het_wald <- list(); het_int <- list(); het_marg <- list()
FSPECS <- c(F1 = "", F2 = "Year + Industry_Group", F3 = "RIC + Year")
for (v in VERSIONES) for (ch in names(TOPIC_CH)) {
  d <- copy(topic_samples[[ch]])
  size <- if (v == "local") "log_size" else "log_size_usd"
  d[, roa_z := z(roa_w)]; d[, lev_z := z(leverage_w)]; d[, size_z := z(get(size))]
  pref <- TOPIC_CH[[ch]]
  tcols <- grep(paste0("^", pref, "_T[0-9]"), names(d), value = TRUE)
  topics <- setdiff(tcols, grep("general", tcols, value = TRUE))
  for (mod in c("size_z", "roa_z", "lev_z")) for (fs in names(FSPECS)) {
    ints <- paste0(topics, ":", mod)
    m <- ajustar(d, c(topics, ints), c("roa_z", "lev_z", "size_z"), FSPECS[[fs]])
    ct <- coeftable(m); nf <- uniqueN(d[obs(m), RIC])
    het_wald[[length(het_wald) + 1]] <- data.table(version = v, moderador = mod, channel = pref, spec = fs,
                                                   p = wald_conjunto(m, ints, nf), n = nobs(m), firms = nf)
    tmp <- data.table(version = v, moderador = mod, channel = pref, spec = fs, topic = topics,
                      int_10pp = ct[ints, 1] / 10, se_10pp = ct[ints, 2] / 10, p = ct[ints, 4])
    tmp[, p_holm_modelo := p.adjust(p, "holm")]
    het_int[[length(het_int) + 1]] <- tmp
    # efectos marginales en P25, P50, P75 del moderador
    q <- quantile(d[obs(m)][[mod]], c(.25, .5, .75), names = FALSE); V <- vcov(m); b <- coef(m)
    for (k in seq_along(topics)) for (j in 1:3) {
      t <- topics[k]; it <- ints[k]
      est <- (b[t] + q[j] * b[it]) / 10
      se <- sqrt(max(V[t, t] + q[j]^2 * V[it, it] + 2 * q[j] * V[t, it], 0)) / 10
      het_marg[[length(het_marg) + 1]] <- data.table(version = v, moderador = mod, channel = pref, spec = fs,
        topic = t, nivel = c("P25", "P50", "P75")[j], efecto_10pp = est, se_10pp = se,
        p = 2 * pt(-abs(est / se), df = nf - 1))
    }
  }
}
het_wald <- rbindlist(het_wald)
het_wald[, p_holm_nueve := p.adjust(p, "holm"), by = .(version, moderador)]
het_int  <- rbindlist(het_int)
het_marg <- rbindlist(het_marg)

# ============================================================================
# 5. Sentimiento (Tablas 2, 4, S5, S7, S8, S15, S16, S17)
# ============================================================================
SENT_VAR <- c(ceo = "sentiment_raw_text", facebook = "sentiment_posts_fb_vector", instagram = "sentiment_posts_ig_vector")
SENT_CH  <- c(ceo = "CEO", facebook = "Facebook", instagram = "Instagram")
gpt    <- fread(file.path(GPT_DIR, "sentimiento_gpt_bloques_firm_year.csv"))
claude <- fread(file.path(CLAUDE_DIR, "sentimiento_claude_firm_year.csv"))
sent_res <- list(); desc <- list()

est_sent <- function(datos, x, ctr, fe, sd_x) {
  m <- ajustar(datos, x, ctr, fe); ct <- coeftable(m)
  data.table(coef_sd = ct[x, 1] * sd_x, se_sd = ct[x, 2] * sd_x, p = ct[x, 4],
             n = nobs(m), firms = uniqueN(datos[obs(m), RIC]), r2 = r2(m, "r2"))
}

for (ch in names(SENT_CH)) {
  s <- fread(file.path(SENTIMENT_DIR, paste0(ch, "_sentiment_muestra_principal_winsorizada.csv")))
  s <- merge(s, gpt[medida == "texto_completo" & canal == ch, .(RIC, Year, sent_bloques = sentimiento)], by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, gpt[medida == "texto_ambiental" & canal == ch, .(RIC, Year, sent_ambiental = sentimiento)], by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, claude[medida == "texto_completo" & canal == ch, .(RIC, Year, sent_claude = sentimiento)], by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, continente, by = "RIC", all.x = TRUE)
  s <- agregar_usd(s)
  sd_x <- sd(s$sent_bloques)
  for (v in VERSIONES) {
    specs <- list(
      list("M0", s, controles(v, "none"), FE[["M0"]]),
      list("M1", s, controles(v), FE[["M1"]]),
      list("M2", s, controles(v), FE[["M2"]]),
      list("M3", s, controles(v), FE[["M3"]]),
      list("R1_raw_M3", s, controles(v, "raw"), FE[["M3"]]),
      list("R3_mcap_M3", s[!is.na(get(if (v == "local") "log_mcap" else "log_mcap_usd"))], controles(v, "mcap"), FE[["M3"]]),
      list("D1_env_M2", s[has_finbert_environmental_content == TRUE], controles(v), FE[["M2"]]),
      list("D2_topic_M2", s[in_final_dictionary_topic_corpus == TRUE], controles(v), FE[["M2"]]),
      list("D4_env_M3", s[has_finbert_environmental_content == TRUE], controles(v), FE[["M3"]]),
      list("D5_topic_M3", s[in_final_dictionary_topic_corpus == TRUE], controles(v), FE[["M3"]]),
      list("M2_region", s, controles(v), "Year + Industry_Group + Continent"),
      list("M2_regionxyear", s, controles(v), "Year^Continent + Industry_Group"))
    for (sp in specs) sent_res[[length(sent_res) + 1]] <- cbind(
      data.table(channel = SENT_CH[[ch]], version = v, medida = "texto_completo", spec = sp[[1]]),
      est_sent(sp[[2]], "sent_bloques", sp[[3]], sp[[4]], sd_x))
    # texto ambiental vs texto completo en la submuestra ambiental (S16)
    s_env <- s[!is.na(sent_ambiental)]
    for (x in c("sent_bloques", "sent_ambiental")) for (mm in c("M2", "M3")) sent_res[[length(sent_res) + 1]] <- cbind(
      data.table(channel = SENT_CH[[ch]], version = v, medida = paste0("S16_", x), spec = mm),
      est_sent(s_env, x, controles(v), FE[[mm]], sd(s_env[[x]])))
    # GPT vs Claude en la misma muestra (S15)
    s_cl <- s[!is.na(sent_claude)]
    for (x in c("sent_bloques", "sent_claude")) for (mm in c("M2", "M3")) sent_res[[length(sent_res) + 1]] <- cbind(
      data.table(channel = SENT_CH[[ch]], version = v, medida = paste0("S15_", x), spec = mm),
      est_sent(s_cl, x, controles(v), FE[[mm]], sd(s_cl[[x]])))
  }
  # Descriptivos del tamano en la muestra de sentimiento (Tabla 2)
  desc[[ch]] <- data.table(channel = SENT_CH[[ch]], n = nrow(s),
                           mean_log_size_local = mean(s$log_size), sd_log_size_local = sd(s$log_size),
                           mean_log_size_usd = mean(s$log_size_usd), sd_log_size_usd = sd(s$log_size_usd))
}
sent_res <- rbindlist(sent_res)
desc <- rbindlist(desc)

# ============================================================================
# 6. Guardar y mostrar la comparacion local vs USD
# ============================================================================
ancho <- function(dt, keys, vals) dcast(dt, as.formula(paste(paste(keys, collapse = "+"), "~ version")), value.var = vals)

top_cmp  <- ancho(top_res,  c("muestra", "channel", "spec", "term"), c("coef_10pp", "se_10pp", "p", "n", "firms"))
sent_cmp <- ancho(sent_res, c("channel", "medida", "spec"), c("coef_sd", "se_sd", "p", "n", "firms", "r2"))
hw_cmp   <- ancho(het_wald, c("moderador", "channel", "spec"), c("p", "p_holm_nueve", "n"))
hi_cmp   <- ancho(het_int,  c("moderador", "channel", "spec", "topic"), c("int_10pp", "se_10pp", "p", "p_holm_modelo"))
hm_cmp   <- ancho(het_marg, c("moderador", "channel", "spec", "topic", "nivel"), c("efecto_10pp", "se_10pp", "p"))

fwrite(top_cmp,  file.path(OUTPUT_DIR, "topicos_local_vs_usd.csv"))
fwrite(sent_cmp, file.path(OUTPUT_DIR, "sentimiento_local_vs_usd.csv"))
fwrite(hw_cmp,   file.path(OUTPUT_DIR, "heterogeneidad_wald_local_vs_usd.csv"))
fwrite(hi_cmp,   file.path(OUTPUT_DIR, "heterogeneidad_interacciones_local_vs_usd.csv"))
fwrite(hm_cmp,   file.path(OUTPUT_DIR, "heterogeneidad_marginales_local_vs_usd.csv"))
fwrite(desc,     file.path(OUTPUT_DIR, "descriptivos_tamano_local_vs_usd.csv"))
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, "sessionInfo.txt"))

options(width = 200)
r <- function(x) round(x, 3)
cat("\n==================== SENTIMIENTO (por 1 DE) ====================\n")
print(sent_cmp[, .(channel, medida, spec, coef_local = r(coef_sd_local), coef_usd = r(coef_sd_usd),
                   p_local = r(p_local), p_usd = r(p_usd), n_local, n_usd)])
cat("\n==================== TOPICOS (por 10 pp) ====================\n")
print(top_cmp[, .(muestra, channel, spec, term = substr(term, 1, 45), coef_local = r(coef_10pp_local),
                  coef_usd = r(coef_10pp_usd), p_local = r(p_local), p_usd = r(p_usd), n_local, n_usd)])
cat("\n==================== HETEROGENEIDAD: Wald conjunto ====================\n")
print(hw_cmp[, .(moderador, channel, spec, p_local = r(p_local), p_usd = r(p_usd),
                 holm_local = r(p_holm_nueve_local), holm_usd = r(p_holm_nueve_usd))])
cat("\n==================== HETEROGENEIDAD: CEO x ROA ====================\n")
print(hi_cmp[moderador == "roa_z" & channel == "CEO", .(spec, topic = substr(topic, 1, 40),
             int_local = r(int_10pp_local), int_usd = r(int_10pp_usd),
             holm_local = r(p_holm_modelo_local), holm_usd = r(p_holm_modelo_usd))])
cat("\n==================== DESCRIPTIVOS DEL TAMANO ====================\n")
print(desc[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])
cat("\nResultados guardados en:", OUTPUT_DIR, "\n")
