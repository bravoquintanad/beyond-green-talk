# ============================================================================
# 20_Indice_Economia_Circular_R_RStudio.R
#
# Proposito
#   H2: indice de economia circular por canal (M2 y M3).
#   H4: diferencia del coeficiente del indice entre canales (modelo apilado,
#       todo especifico por canal, errores agrupados por empresa).
#   Usa las mismas muestras, controles en USD y especificaciones del codigo 19.
#   No modifica salidas previas: escribe en una carpeta nueva.
# ============================================================================

library(data.table)
library(fixest)
rm(list = ls())

# ---- Rutas (revisar que existan) ----
PROJECT_DIR <- "C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO"
USD_FILE    <- "C:/Users/bravo/Downloads/controles_financieros_278_usd.csv"
RAW_FILE    <- file.path(PROJECT_DIR, "01_inputs_congelados", "finanzas", "controles_financieros_278_raw.csv")
TOPIC_DIR   <- file.path(PROJECT_DIR, "modificacion de topicos outliers", "outputs", "regresiones_topicos_core_only_v1")
OUTPUT_DIR  <- file.path(PROJECT_DIR, "modificacion de topicos outliers", "outputs", "indice_economia_circular_v2")

for (f in c(USD_FILE, RAW_FILE, TOPIC_DIR)) if (!file.exists(f)) stop("No encuentro: ", f)
if (dir.exists(OUTPUT_DIR)) stop("La salida ya existe y no se sobrescribira: ", OUTPUT_DIR)
dir.create(OUTPUT_DIR, recursive = TRUE)

SSC <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")

# ============================================================================
# 1. Tamano en USD (igual que en el codigo 19)
# ============================================================================
raw <- fread(RAW_FILE)
usd <- fread(USD_FILE)
stopifnot(nrow(raw) == nrow(usd), all(raw$RIC == usd$RIC), all(raw$Year == usd$Year))
conv <- unique(
  data.table(RIC = raw$RIC, Year = raw$Year, key_size = round(raw$log_size, 6),
             log_size_usd = log(abs(usd$TotalAssets_USD)))[!is.na(key_size)],
  by = c("RIC", "Year", "key_size"))

cargar <- function(ch) {
  s <- fread(file.path(TOPIC_DIR, paste0(ch, "_muestra_principal_winsorizada.csv")))
  s[, key_size := round(log_size, 6)]
  s <- merge(s, conv, by = c("RIC", "Year", "key_size"), all.x = TRUE)
  if (s[!is.na(log_size) & is.na(log_size_usd), .N] > 0) stop("Empresa-anos sin tamano en USD en ", ch)
  setnames(s, "Environmental Pillar Score", "EPS")
  s
}
muestras <- lapply(c(ceo = "ceo", facebook = "facebook", instagram = "instagram"), cargar)

# ============================================================================
# 2. Definicion a priori de economia circular (topicos que entran al indice)
#    estricto = residuos, reciclaje y envases
#    amplio   = lo anterior + materiales sostenibles / abastecimiento
# ============================================================================
DEF <- list(
  estricto = list(ceo       = "CEO_T3_waste_recycling_packaging",
                  facebook  = "FB_T2_circular_packaging_plastics_recycling",
                  instagram = "IG_T0_waste_reduction_circular_packaging_food_waste"),
  amplio   = list(ceo       = "CEO_T3_waste_recycling_packaging",
                  facebook  = c("FB_T2_circular_packaging_plastics_recycling",
                                "FB_T3_sustainable_textiles_responsible_sourcing"),
                  instagram = c("IG_T0_waste_reduction_circular_packaging_food_waste",
                                "IG_T2_sustainable_materials_responsible_sourcing")),
  # Sensibilidad (Suplemento S11): agrega topicos de alimentos y campanas que mencionan residuos
  alimentos_campanas = list(ceo       = c("CEO_T3_waste_recycling_packaging", "CEO_T2_sustainable_food_systems_production"),
                            facebook  = c("FB_T2_circular_packaging_plastics_recycling", "FB_T0_sustainable_food_systems_food_waste"),
                            instagram = c("IG_T0_waste_reduction_circular_packaging_food_waste", "IG_T3_branded_sustainability_product_innovation")),
  todos    = list(ceo       = c("CEO_T3_waste_recycling_packaging", "CEO_T2_sustainable_food_systems_production"),
                  facebook  = c("FB_T2_circular_packaging_plastics_recycling", "FB_T0_sustainable_food_systems_food_waste",
                                "FB_T3_sustainable_textiles_responsible_sourcing"),
                  instagram = c("IG_T0_waste_reduction_circular_packaging_food_waste", "IG_T3_branded_sustainability_product_innovation",
                                "IG_T2_sustainable_materials_responsible_sourcing")))

# ============================================================================
# 3. Control: debe reproducir CEO T3 en M2 del paper (1.27 por 10 pp, p = .003)
# ============================================================================
d  <- muestras$ceo
tc <- setdiff(grep("^CEO_T[0-9]", names(d), value = TRUE), grep("general", names(d), value = TRUE))
m  <- feols(as.formula(paste("EPS ~", paste(tc, collapse = " + "),
                             "+ roa_w + leverage_w + log_size_usd | Year + Industry_Group")),
            data = d, vcov = ~RIC, ssc = SSC)
cat("\nCONTROL  CEO T3 en M2 (10 pp):", round(coef(m)["CEO_T3_waste_recycling_packaging"] / 10, 3),
    "  p =", round(pvalue(m)["CEO_T3_waste_recycling_packaging"], 4), "\n\n")

# ============================================================================
# 4. H2 (indice por canal) y H4 (diferencia entre canales)
# ============================================================================
SPECS <- c(M2 = "Year + Industry_Group", M3 = "RIC + Year")
res_h2 <- list(); res_h4 <- list()

for (k in names(DEF)) {
  apilada <- list()
  for (ch in names(muestras)) {
    d <- copy(muestras[[ch]])
    d[, ce := rowSums(.SD), .SDcols = DEF[[k]][[ch]]]
    for (sp in names(SPECS)) {
      m <- feols(as.formula(paste("EPS ~ ce + roa_w + leverage_w + log_size_usd |", SPECS[[sp]])),
                 data = d, vcov = ~RIC, ssc = SSC)
      res_h2[[length(res_h2) + 1]] <- data.table(
        definicion = k, canal = ch, spec = sp,
        coef_10pp = coef(m)[["ce"]] / 10, se_10pp = se(m)[["ce"]] / 10, p = pvalue(m)[["ce"]],
        n = nobs(m), firmas = uniqueN(d[obs(m), RIC]))
    }
    d[, ch := ch]
    apilada[[ch]] <- d[, .(EPS, ce, roa_w, leverage_w, log_size_usd, Year, Industry_Group, RIC, ch)]
  }

  # H4: los tres canales en un mismo modelo, pendientes y efectos fijos por canal (equivale a M2 por canal)
  S <- rbindlist(apilada)
  m <- feols(EPS ~ i(ch, ce) + i(ch, roa_w) + i(ch, leverage_w) + i(ch, log_size_usd) |
               ch^Year + ch^Industry_Group,
             data = S, vcov = ~RIC, ssc = SSC)
  b  <- coef(m); V <- vcov(m)
  nm <- c("ch::ceo:ce", "ch::facebook:ce", "ch::instagram:ce")
  G  <- uniqueN(S$RIC)
  contrastes <- list(CEO_vs_Facebook        = c(1, -1, 0),
                     CEO_vs_Instagram       = c(1, 0, -1),
                     CEO_vs_promedio_redes  = c(1, -0.5, -0.5))
  for (cn in names(contrastes)) {
    w   <- contrastes[[cn]]
    est <- sum(w * b[nm])
    s_  <- sqrt(as.numeric(t(w) %*% V[nm, nm] %*% w))
    res_h4[[length(res_h4) + 1]] <- data.table(
      definicion = k, contraste = cn, diferencia_10pp = est / 10, se_10pp = s_ / 10,
      p = 2 * pt(-abs(est / s_), df = G - 1), n = nobs(m), clusters = G)
  }
}

res_h2 <- rbindlist(res_h2)
res_h4 <- rbindlist(res_h4)
fwrite(res_h2, file.path(OUTPUT_DIR, "H2_indice_por_canal.csv"))
fwrite(res_h4, file.path(OUTPUT_DIR, "H4_diferencia_entre_canales.csv"))

cat("==== H2: indice de economia circular por canal ====\n"); print(res_h2, digits = 3)
cat("\n==== H4: diferencia entre canales (M2) ====\n");      print(res_h4, digits = 3)
cat("\nResultados guardados en:", OUTPUT_DIR, "\n")

# ============================================================================
# 5. H4 con las mismas empresas: CEO frente a cada red, solo empresas presentes en ambos canales
# ============================================================================
res_comunes <- list()
for (red in c("facebook", "instagram")) {
  comunes <- intersect(unique(muestras[["ceo"]]$RIC), unique(muestras[[red]]$RIC))
  partes <- list()
  for (ch in c("ceo", red)) {
    d <- copy(muestras[[ch]])[RIC %in% comunes]
    d[, ce := rowSums(.SD), .SDcols = DEF[["estricto"]][[ch]]]
    d[, ch := ch]
    partes[[ch]] <- d[, .(EPS, ce, roa_w, leverage_w, log_size_usd, Year, Industry_Group, RIC, ch)]
  }
  S <- rbindlist(partes)
  m <- feols(EPS ~ i(ch, ce) + i(ch, roa_w) + i(ch, leverage_w) + i(ch, log_size_usd) |
               ch^Year + ch^Industry_Group,
             data = S, vcov = ~RIC, ssc = SSC)
  b  <- coef(m); V <- vcov(m)
  nm <- c("ch::ceo:ce", paste0("ch::", red, ":ce"))
  w  <- c(1, -1)
  est <- sum(w * b[nm]); s_ <- sqrt(as.numeric(t(w) %*% V[nm, nm] %*% w)); G <- uniqueN(S$RIC)
  res_comunes[[red]] <- data.table(
    contraste = paste0("CEO_vs_", red, "_empresas_comunes"), diferencia_10pp = est / 10, se_10pp = s_ / 10,
    p = 2 * pt(-abs(est / s_), df = G - 1), n = nobs(m), empresas = G)
}
res_comunes <- rbindlist(res_comunes)
fwrite(res_comunes, file.path(OUTPUT_DIR, "H4_empresas_comunes.csv"))
cat("\n==== H4 con empresas presentes en ambos canales ====\n"); print(res_comunes, digits = 3)
