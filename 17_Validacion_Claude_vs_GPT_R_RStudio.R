# ============================================================================
# 17_Validacion_Claude_vs_GPT_R_RStudio.R
#
# Propósito
#   Se valida el puntaje de sentimiento de GPT-4o mini con un segundo modelo de
#   otro desarrollador, Claude Haiku 5.5 (claude-haiku-5-5), que puntuó los
#   mismos textos con el mismo prompt (cuaderno 15_Validacion_Sentimiento_Claude,
#   corrida del 23-12-2026). El script:
#
#     1. Calcula la correlación entre Claude y GPT por canal y medida
#        (texto completo por bloques, que es la medida principal del paper;
#        texto ambiental; y el texto original de 10.000 caracteres).
#     2. Vuelve a estimar los modelos de sentimiento M2 y M3 con el puntaje de
#        Claude, para ver si el resultado principal se repite. Para comparar en
#        igualdad de condiciones, en la misma muestra se estima también el
#        puntaje de GPT.
#
#   Claude no entregó puntaje en 8 empresas-año de cartas CEO (rechazó
#   puntuarlas); esas empresas-año quedan fuera de la comparación.
#
# Especificación idéntica a la del paper. No modifica salidas previas.
# ============================================================================

library(data.table)
library(fixest)

rm(list = ls())   # parte de cero, sin variables de otros scripts

PROJECT_DIR <- "C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO"
GPT_DIR     <- "C:/Users/bravo/OneDrive/Desktop/sentimiento_gpt_bloques_v1"
CLAUDE_DIR  <- "C:/Users/bravo/OneDrive/Desktop/sentimiento_claude_v1"
OUTPUT_DIR  <- file.path(PROJECT_DIR, "modificacion de topicos outliers",
                         "outputs", "validacion_claude_vs_gpt_v1")

SENTIMENT_DIR <- file.path(PROJECT_DIR, "05_integracion", "outputs",
                           "05_regresiones_sentimientos_emociones", "full_communication_v1")
ARCH_GPT    <- file.path(GPT_DIR, "sentimiento_gpt_bloques_firm_year.csv")
ARCH_CLAUDE <- file.path(CLAUDE_DIR, "sentimiento_claude_firm_year.csv")
for (f in c(SENTIMENT_DIR, ARCH_GPT, ARCH_CLAUDE)) if (!file.exists(f)) stop("No encuentro: ", f)
if (dir.exists(OUTPUT_DIR)) stop("La salida ya existe y no se sobrescribirá: ", OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

CHANNELS <- c(ceo = "CEO", facebook = "Facebook", instagram = "Instagram")
DV <- "Environmental Pillar Score"
CONTROLS <- "roa_w + leverage_w + log_size"
FE <- c(M2 = "Year + Industry_Group", M3 = "RIC + Year")
SSC <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")

gpt    <- fread(ARCH_GPT)
claude <- fread(ARCH_CLAUDE)

# ---- 1. Correlaciones Claude vs GPT ----
corr <- list()
o <- claude[medida == "texto_original_10k" & !is.na(sentimiento) & !is.na(sent_original)]
for (ch in names(CHANNELS)) {
  g <- o[canal == ch]
  corr[[length(corr) + 1]] <- data.table(medida = "Texto original (10.000 caracteres)", channel = CHANNELS[[ch]],
    n = nrow(g), pearson = cor(g$sentimiento, g$sent_original),
    spearman = cor(g$sentimiento, g$sent_original, method = "spearman"),
    media_claude = mean(g$sentimiento), media_gpt = mean(g$sent_original))
}
for (med in c("texto_completo", "texto_ambiental")) {
  m <- merge(claude[medida == med, .(canal, doc_id, s_claude = sentimiento)],
             gpt[medida == med, .(canal, doc_id, s_gpt = sentimiento)], by = c("canal", "doc_id"))
  m <- m[!is.na(s_claude) & !is.na(s_gpt)]
  for (ch in names(CHANNELS)) {
    g <- m[canal == ch]
    corr[[length(corr) + 1]] <- data.table(
      medida = ifelse(med == "texto_completo", "Texto completo por bloques (medida principal)", "Texto ambiental"),
      channel = CHANNELS[[ch]], n = nrow(g), pearson = cor(g$s_claude, g$s_gpt),
      spearman = cor(g$s_claude, g$s_gpt, method = "spearman"),
      media_claude = mean(g$s_claude), media_gpt = mean(g$s_gpt))
  }
}
corr <- rbindlist(corr)

# ---- 2. Modelos de sentimiento con el puntaje de Claude ----
estimar <- function(datos, x, modelo, sd_x) {
  f <- as.formula(paste0("`", DV, "` ~ ", x, " + ", CONTROLS, " | ", FE[[modelo]]))
  m <- feols(f, data = datos, vcov = ~RIC, ssc = SSC)
  ct <- coeftable(m)
  data.table(coef_sd = ct[x, 1] * sd_x, se_sd = ct[x, 2] * sd_x, p = ct[x, 4],
             n = nobs(m), firms = uniqueN(datos[obs(m), RIC]), r2 = r2(m, "r2"))
}
reg <- list()
for (ch in names(CHANNELS)) {
  s <- fread(file.path(SENTIMENT_DIR, paste0(ch, "_sentiment_muestra_principal_winsorizada.csv")))
  s <- merge(s, gpt[medida == "texto_completo" & canal == ch, .(RIC, Year, sent_gpt = sentimiento)],
             by = c("RIC", "Year"), all.x = TRUE)
  s <- merge(s, claude[medida == "texto_completo" & canal == ch, .(RIC, Year, sent_claude = sentimiento)],
             by = c("RIC", "Year"), all.x = TRUE)
  excluidas <- s[is.na(sent_claude), .N]
  s <- s[!is.na(sent_claude) & !is.na(sent_gpt)]
  for (x in c("sent_gpt", "sent_claude")) {
    sd_x <- sd(s[[x]])
    for (mod in names(FE)) {
      reg[[length(reg) + 1]] <- cbind(
        data.table(channel = CHANNELS[[ch]], modelo = mod,
                   puntaje = ifelse(x == "sent_gpt", "GPT-4o mini", "Claude Haiku 5.5"),
                   excluidas_sin_puntaje_claude = excluidas),
        estimar(s, x, mod, sd_x))
    }
  }
}
reg <- rbindlist(reg)
reg[, sig := fifelse(p < .01, "***", fifelse(p < .05, "**", fifelse(p < .10, "*", "")))]

fwrite(corr, file.path(OUTPUT_DIR, "correlaciones_claude_vs_gpt.csv"))
fwrite(reg,  file.path(OUTPUT_DIR, "modelos_sentimiento_claude_vs_gpt.csv"))

cat("\n==== Correlación entre Claude Haiku 5.5 y GPT-4o mini ====\n")
print(corr[, .(medida, channel, n, pearson = round(pearson, 2), spearman = round(spearman, 2),
               media_claude = round(media_claude, 3), media_gpt = round(media_gpt, 3))])
cat("\n==== Modelos de sentimiento (texto completo), por una desviación estándar ====\n")
print(reg[, .(channel, modelo, puntaje, coef_sd = round(coef_sd, 2), se_sd = round(se_sd, 2),
              p = round(p, 3), sig, n, firms, excluidas_sin_puntaje_claude)])
cat("\nResultados en:", OUTPUT_DIR, "\n")
