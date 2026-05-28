source(here::here("00_config.R"))
library(datazoom.amazonia)
library(dplyr)
library(purrr)

# Baixa um ano e salva em data/raw/ — pula se já existir
baixar_ano <- function(ano) {
  arquivo <- file.path(PATH$raw, glue("ips_{ano}.rds"))
  if (file.exists(arquivo)) return(invisible(NULL))
  
  dados <- tryCatch(
    load_ips(
      dataset     = "all",
      raw_data    = FALSE,
      time_period = ano,
      language    = "eng"
    ),
    error = function(e) {
      warning(glue("Erro ao baixar {ano}: {e$message}"))
      NULL
    }
  )
  
  if (!is.null(dados)) saveRDS(dados, arquivo)
}

# Baixa todos os anos disponíveis
walk(ANOS_IPS, baixar_ano)

# Verifica o que foi baixado
arquivos <- list.files(PATH$raw, pattern = "^ips_\\d{4}\\.rds$",
                       full.names = TRUE)

cat("Arquivos em data/raw/:\n")
walk(arquivos, \(f) {
  d <- readRDS(f)
  cat(glue("  {basename(f)}: {nrow(d)} municípios | {ncol(d)} variáveis\n\n"))
})