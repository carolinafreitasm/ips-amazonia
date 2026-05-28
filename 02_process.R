source(here::here("00_config.R"))
library(dplyr)
library(tidyr)
library(purrr)

# Carrega e empilha todos os anos
arquivos <- list.files(
  PATH$raw,
  pattern    = "^ips_\\d{4}\\.rds$",
  full.names = TRUE
)

ips_raw <- map(arquivos, readRDS) |> bind_rows()

# Limpa e padroniza
ips <- ips_raw |>
  select(-ano) |>
  rename(
    ano           = year,
    # Corrige os dois nomes que o pacote retorna em português
    human_rights_programs_0_to_15   = acesso_a_programas_de_direitos_humanos_categorico_0_15_0_nenhum_programa_15_todos_os_programas_de_direitos_humanos_implantados,
    minority_rights_actions_0_to_11 = existencia_de_acoes_para_direitos_de_minorias_categorico_0_15_0_nenhum_programa_11_todos_os_programas_de_direitos_humanos_implantados
  ) |>
  mutate(
    municipality_code = as.character(municipality_code),
    ano               = as.integer(ano),
    state             = as.character(state)
  ) |>
  arrange(state, municipality_code, ano)

# Define grupos de variáveis
VARS_ID <- c("municipality_code", "municipality", "state", "ano", "ranking_ips")

VARS_INDICES <- c(
  "ips_amazon",
  "basic_human_needs",
  "well_being_fundamentals",
  "oportunities"
)

VARS_COMPONENTES <- c(
  "nutrition_and_basic_medical_care",
  "water_and_sanitation",
  "habitation",
  "personal_safety",
  "access_to_basic_knowledge",
  "access_to_info_and_comunication",
  "health_and_well_being",
  "environment_quality",
  "individual_rights",
  "individual_freedom_of_choice",
  "tolerance_and_inclusion",
  "higher_education_access"
)

VARS_INDICADORES <- setdiff(names(ips), c(VARS_ID, VARS_INDICES, VARS_COMPONENTES))

GRUPOS <- list(
  id          = VARS_ID,
  indices     = VARS_INDICES,
  componentes = VARS_COMPONENTES,
  indicadores = VARS_INDICADORES
)

# Base painel: IDs + índices + componentes (formato wide, município-ano)
ips_painel <- ips |>
  select(all_of(c(VARS_ID, VARS_INDICES, VARS_COMPONENTES)))

# Base descritiva: tudo
ips_descritiva <- ips

# Base long dos índices e componentes — para gráficos de evolução
ips_long <- ips_painel |>
  pivot_longer(
    cols      = all_of(c(VARS_INDICES, VARS_COMPONENTES)),
    names_to  = "indicador",
    values_to = "valor"
  ) |>
  mutate(
    dimensao = case_when(
      indicador == "ips_amazon"                        ~ "IPS Amazônia",
      indicador %in% c("basic_human_needs",
                       "water_and_sanitation",
                       "habitation",
                       "personal_safety",
                       "nutrition_and_basic_medical_care") ~ "Necessidades Humanas Básicas",
      indicador %in% c("well_being_fundamentals",
                       "access_to_basic_knowledge",
                       "access_to_info_and_comunication",
                       "health_and_well_being",
                       "environment_quality")             ~ "Fundamentos do Bem-Estar",
      indicador %in% c("oportunities",
                       "individual_rights",
                       "individual_freedom_of_choice",
                       "tolerance_and_inclusion",
                       "higher_education_access")         ~ "Oportunidades",
      TRUE ~ "Outros"
    )
  )

# Salva
saveRDS(ips,            file.path(PATH$processed, "ips_completa.rds"))
saveRDS(ips_painel,     file.path(PATH$processed, "ips_painel.rds"))
saveRDS(ips_descritiva, file.path(PATH$processed, "ips_descritiva.rds"))
saveRDS(ips_long,       file.path(PATH$processed, "ips_long.rds"))
saveRDS(GRUPOS,         file.path(PATH$processed, "grupos_variaveis.rds"))

# Resultado final
cat("Base processada:\n")
cat(glue("  municípios: {n_distinct(ips$municipality_code)}\n"))
cat(glue("  anos: {paste(sort(unique(ips$ano)), collapse = ', ')}\n"))
cat(glue("  linhas totais: {nrow(ips)}\n"))
cat(glue("  índices: {length(VARS_INDICES)} | componentes: {length(VARS_COMPONENTES)} | indicadores primários: {length(VARS_INDICADORES)}\n\n"))

cat("Média dos índices por ano:\n")
ips |>
  group_by(ano) |>
  summarise(
    IPS             = round(mean(ips_amazon,              na.rm = TRUE), 1),
    `Nec. Humanas`  = round(mean(basic_human_needs,       na.rm = TRUE), 1),
    `Fund. Bem-Estar` = round(mean(well_being_fundamentals, na.rm = TRUE), 1),
    Oportunidades   = round(mean(oportunities,            na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  print()