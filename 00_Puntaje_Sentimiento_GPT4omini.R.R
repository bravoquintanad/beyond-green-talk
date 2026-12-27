# ------------------------------------------------------------
# Es el codigo que genero las 15 columnas sentiment_* / alegria_* / enojo_* /
# sorpresa_* / miedo_* de BasePanelESG.csv (ejecutado 27-28 dic 2025,
# modelo gpt-4o-mini, min_chars = 1, max_chars = 10000).
# OJO: al ejecutarlo sobrescribe BasePanelESG.csv (crea un backup con la fecha).
# ------------------------------------------------------------

# ============================================================
# BasePanelESG.csv -> Sentimiento (-1 a 1) + Emociones (4)
# Columnas a procesar:
#   - "Raw Text"
#   - "posts_fb_vector"
#   - "posts_ig_vector"
# Resultado:
#   - Agrega nuevas columnas al MISMO archivo BasePanelESG.csv
#   - Crea un backup BasePanelESG_backup_YYYYMMDD.csv
#   - Usa cache (RDS) para no recalcular textos repetidos
#
# Requisito: NO eliminar stopwords (cumplido)
# API: OpenAI Responses API
# ============================================================

# install.packages(c("httr","jsonlite","readr","dplyr","stringr","stringi","digest"))

library(httr)
library(jsonlite)
library(readr)
library(dplyr)
library(stringr)
library(stringi)
library(digest)

# -----------------------
# 0) API KEY (NO hardcode)
# -----------------------
# La clave se lee de la variable de entorno OPENAI_API_KEY.
api_key <- Sys.getenv("OPENAI_API_KEY")
# -----------------------
# 1) Helpers
# -----------------------
make_prefix <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}

# Limpieza ligera: NO stopwords
clean_text <- function(x, max_chars = 1000) {
  x <- ifelse(is.na(x), NA_character_, x)
  
  x <- x %>%
    str_replace_all("http[s]?://\\S+", " ") %>%       # URLs
    str_replace_all("@\\w+", " ") %>%                # menciones
    str_replace_all("#\\S+", " ") %>%                # hashtags
    str_replace_all("<[^>]+>", " ") %>%              # HTML
    str_replace_all("[\\p{So}]+", " ") %>%           # emojis/símbolos
    stringi::stri_trans_general("Latin-ASCII") %>%   # normaliza acentos
    str_replace_all("(.)\\1{2,}", "\\1\\1") %>%      # colapsa repeticiones largas
    str_to_lower() %>%
    str_replace_all("\\d+", " ") %>%
    str_replace_all("[[:punct:]]", " ") %>%
    str_squish()
  
  # recorta a max_chars
  too_long <- !is.na(x) & nchar(x) > max_chars
  x[too_long] <- substr(x[too_long], 1, max_chars)
  x
}

# Extrae el texto del output del endpoint /v1/responses
extract_output_text <- function(parsed) {
  if (is.null(parsed$output)) return(NULL)
  
  for (item in parsed$output) {
    if (!is.null(item$type) && item$type == "message" &&
        !is.null(item$role) && item$role == "assistant" &&
        !is.null(item$content)) {
      for (c in item$content) {
        if (!is.null(c$type) && c$type == "output_text" && !is.null(c$text)) {
          return(c$text)
        }
      }
    }
  }
  NULL
}

# -----------------------
# 2) Llamada OpenAI (Responses + JSON Schema estricto)
# -----------------------
openai_sent_emotions_one <- function(text,
                                     model = "gpt-4o-mini",
                                     max_retries = 6) {
  
  # Esquema: keys sin tildes para evitar problemas
  schema <- list(
    type = "object",
    additionalProperties = FALSE,
    properties = list(
      sentiment = list(type = "number", minimum = -1, maximum = 1),
      alegria   = list(type = "number", minimum = 0,  maximum = 1),
      enojo     = list(type = "number", minimum = 0,  maximum = 1),
      sorpresa  = list(type = "number", minimum = 0,  maximum = 1),
      miedo     = list(type = "number", minimum = 0,  maximum = 1)
    ),
    required = c("sentiment","alegria","enojo","sorpresa","miedo")
  )
  
  input_msgs <- list(
    list(
      role = "system",
      content = paste(
        "Eres un analista experto en sentimiento y emociones (en inglés).",
        "Devuelve SOLO el JSON que cumpla el esquema (sin texto extra).",
        "Reglas: sentiment en [-1,1]. Emociones: alegria/enojo/sorpresa/miedo en [0,1].",
        "Aproxima emociones para que sumen 1.",
        "Usa exactamente las llaves: sentiment, alegria, enojo, sorpresa, miedo.",
        sep = " "
      )
    ),
    list(role = "user", content = paste0("Texto:\n", text))
  )
  
  body <- list(
    model = model,
    input = input_msgs,
    temperature = 0,
    store = FALSE,
    text = list(
      format = list(
        type = "json_schema",
        name = "sentiment_emotions",
        strict = TRUE,
        schema = schema
      )
    )
  )
  
  for (attempt in seq_len(max_retries)) {
    resp <- POST(
      url = "https://api.openai.com/v1/responses",
      add_headers(
        Authorization = paste("Bearer", api_key),
        `Content-Type` = "application/json"
      ),
      encode = "json",
      body = body,
      timeout(120)
    )
    
    code <- status_code(resp)
    
    if (code == 200) {
      parsed <- content(resp, as = "parsed", simplifyVector = FALSE)
      out_text <- extract_output_text(parsed)
      if (is.null(out_text)) return(NULL)
      
      obj <- tryCatch(fromJSON(out_text, simplifyVector = TRUE), error = function(e) NULL)
      if (is.null(obj)) return(NULL)
      
      # Coerción numérica
      sentiment <- suppressWarnings(as.numeric(obj$sentiment))
      emos <- c(
        alegria  = suppressWarnings(as.numeric(obj$alegria)),
        enojo    = suppressWarnings(as.numeric(obj$enojo)),
        sorpresa = suppressWarnings(as.numeric(obj$sorpresa)),
        miedo    = suppressWarnings(as.numeric(obj$miedo))
      )
      
      # clamp emociones
      emos <- pmin(pmax(emos, 0), 1)
      
      # normaliza suma a 1 si es posible
      s <- sum(emos, na.rm = TRUE)
      if (is.finite(s) && s > 0) {
        emos <- emos / s
      } else {
        emos[] <- NA_real_
      }
      
      return(list(
        sentiment = sentiment,
        alegria   = unname(emos["alegria"]),
        enojo     = unname(emos["enojo"]),
        sorpresa  = unname(emos["sorpresa"]),
        miedo     = unname(emos["miedo"])
      ))
    }
    
    # backoff para errores transitorios / rate limit
    if (code %in% c(429, 500, 502, 503, 504)) {
      wait <- min(60, 2^(attempt - 1))
      message(sprintf("HTTP %d. Reintentando en %ss (intento %d/%d)...", code, wait, attempt, max_retries))
      Sys.sleep(wait)
      next
    }
    
    warning(sprintf("Error HTTP %d: %s", code, content(resp, as = "text", encoding = "UTF-8")))
    return(NULL)
  }
  
  warning("Max retries alcanzado; devolviendo NULL")
  NULL
}

# -----------------------
# 3) Procesar una columna con cache (por texto limpio)
# -----------------------
process_column <- function(df, col_name, cache, cache_path,
                           min_chars = 10, max_chars = 1000,
                           model = "gpt-4o-mini") {
  
  prefix <- make_prefix(col_name)
  
  out_cols <- c(
    sentiment = paste0("sentiment_", prefix),
    alegria   = paste0("alegria_",   prefix),
    enojo     = paste0("enojo_",     prefix),
    sorpresa  = paste0("sorpresa_",  prefix),
    miedo     = paste0("miedo_",     prefix)
  )
  
  # crea columnas si no existen
  for (nm in out_cols) {
    if (!nm %in% names(df)) df[[nm]] <- NA_real_
  }
  
  raw_vec   <- df[[col_name]]
  clean_vec <- clean_text(raw_vec, max_chars = max_chars)
  
  valid <- !is.na(clean_vec) & clean_vec != "" & nchar(clean_vec) >= min_chars
  
  # Key por texto limpio
  keys <- rep(NA_character_, length(clean_vec))
  keys[valid] <- vapply(clean_vec[valid], function(t) digest(t, algo = "sha1"), character(1))
  
  uniq_keys <- unique(keys[!is.na(keys)])
  missing_keys <- setdiff(uniq_keys, names(cache))
  
  if (length(missing_keys) > 0) {
    message(sprintf("[%s] Textos únicos sin cache: %d", col_name, length(missing_keys)))
    pb <- txtProgressBar(min = 0, max = length(missing_keys), style = 3)
    on.exit(close(pb), add = TRUE)
    
    save_every <- 25L
    
    for (i in seq_along(missing_keys)) {
      k <- missing_keys[i]
      t <- clean_vec[which(keys == k)[1]]
      
      res <- openai_sent_emotions_one(t, model = model)
      
      # IMPORTANTE: si res es NULL, guardamos NA para que NO se pierda el key
      if (is.null(res)) {
        res <- list(sentiment = NA_real_, alegria = NA_real_, enojo = NA_real_,
                    sorpresa = NA_real_, miedo = NA_real_)
      }
      
      cache[[k]] <- res
      
      if (i %% save_every == 0) saveRDS(cache, cache_path)
      setTxtProgressBar(pb, i)
    }
    
    saveRDS(cache, cache_path)
  } else {
    message(sprintf("[%s] No hay textos nuevos; usando cache.", col_name))
  }
  
  # Rellenar outputs desde cache
  idx <- which(!is.na(keys))
  for (i in idx) {
    res <- cache[[keys[i]]]
    if (is.null(res)) next
    df[[out_cols["sentiment"]]][i] <- as.numeric(res$sentiment)
    df[[out_cols["alegria"]]][i]   <- as.numeric(res$alegria)
    df[[out_cols["enojo"]]][i]     <- as.numeric(res$enojo)
    df[[out_cols["sorpresa"]]][i]  <- as.numeric(res$sorpresa)
    df[[out_cols["miedo"]]][i]     <- as.numeric(res$miedo)
  }
  
  list(df = df, cache = cache)
}

# -----------------------
# 4) Ejecutar sobre BasePanelESG.csv (overwrite + backup)
# -----------------------
input_file <- "BasePanelESG.csv"
if (!file.exists(input_file)) stop("No existe BasePanelESG.csv en tu working directory.")

df <- read_csv(input_file, show_col_types = FALSE)

text_cols <- c("Raw Text", "posts_fb_vector", "posts_ig_vector")
missing_cols <- setdiff(text_cols, names(df))
if (length(missing_cols) > 0) {
  stop("No encuentro estas columnas en BasePanelESG.csv: ", paste(missing_cols, collapse = ", "))
}

cache_path <- "cache_openai_sent_emotions_BasePanelESG.rds"
cache <- if (file.exists(cache_path)) readRDS(cache_path) else list()

# Ajusta el modelo si quieres (ej: "gpt-4o", etc.)
chosen_model <- "gpt-4o-mini"

for (col in text_cols) {
  tmp <- process_column(df, col, cache, cache_path,
                        min_chars = 1, max_chars = 10000,
                        model = chosen_model)
  df <- tmp$df
  cache <- tmp$cache
}

# Backup y overwrite del archivo original
backup_file <- paste0("BasePanelESG_backup_", format(Sys.Date(), "%Y%m%d"), ".csv")
file.copy(input_file, backup_file, overwrite = TRUE)

write_csv(df, input_file, na = "")
message("Listo: columnas agregadas y BasePanelESG.csv sobrescrito. Backup en: ", backup_file)
