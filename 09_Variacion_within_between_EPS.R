install.packages("dplyr")
library(dplyr)

ruta <- "C:/Users/bravo/OneDrive/Desktop/00_RECONSTRUCCION_METODO/05_integracion/outputs/05_regresiones_sentimientos_emociones/full_communication_v1/"

within_share <- function(canal) {
  d <- read.csv(paste0(ruta, canal, "_sentiment_muestra_principal_winsorizada.csv"),
                check.names = FALSE)
  d %>%
    filter(!is.na(`Environmental Pillar Score`)) %>%
    group_by(RIC) %>%
    mutate(dev = `Environmental Pillar Score` - mean(`Environmental Pillar Score`)) %>%
    ungroup() %>%
    summarise(canal = canal,
              n = n(),
              within_share = var(dev) / var(`Environmental Pillar Score`))
}

resultado <- bind_rows(lapply(c("ceo", "facebook", "instagram"), within_share))
print(resultado)