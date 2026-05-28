source(here::here("00_config.R"))
library(dplyr)
library(tidyr)
library(gt)
library(gtExtras)

ips    <- readRDS(file.path(PATH$processed, "ips_completa.rds"))
GRUPOS <- readRDS(file.path(PATH$processed, "grupos_variaveis.rds"))

tema_gt <- function(tabela) {
  tabela |>
    tab_options(
      table.font.names                   = "IBM Plex Sans",
      table.font.size                    = px(13),
      table.border.top.style             = "none",
      table.border.bottom.style          = "none",
      heading.title.font.size            = px(15),
      heading.subtitle.font.size         = px(12),
      heading.border.bottom.style        = "solid",
      heading.border.bottom.color        = "#E0E0DC",
      heading.border.bottom.width        = px(1),
      column_labels.font.weight          = "bold",
      column_labels.font.size            = px(12),
      column_labels.border.top.style     = "none",
      column_labels.border.bottom.style  = "solid",
      column_labels.border.bottom.color  = "#E0E0DC",
      column_labels.border.bottom.width  = px(1),
      column_labels.background.color     = "#F7F7F5",
      row.striping.include_table_body    = TRUE,
      row.striping.background_color      = "#FAFAF8",
      data_row.padding                   = px(7),
      stub.border.style                  = "none",
      source_notes.font.size             = px(10),
      source_notes.border.lr.style       = "none",
      table.width                        = pct(100)
    ) |>
    opt_horizontal_padding(scale = 2)
}

salvar_gt <- function(tabela, nome) {
  gtsave(tabela, file.path(PATH$tables, paste0(nome, ".html")))
  gtsave(tabela, file.path(PATH$tables, paste0(nome, ".png")),
         vwidth = 900, vheight = 600, zoom = 2)
}

# -----------------------------------------------------------------------
# Dados base reutilizados
# -----------------------------------------------------------------------

evolucao_anual <- ips |>
  group_by(ano) |>
  summarise(
    n_municipios = n_distinct(municipality_code),
    ips_medio    = round(mean(ips_amazon,              na.rm = TRUE), 1),
    ips_mediano  = round(median(ips_amazon,            na.rm = TRUE), 1),
    nhb_medio    = round(mean(basic_human_needs,       na.rm = TRUE), 1),
    fwb_medio    = round(mean(well_being_fundamentals, na.rm = TRUE), 1),
    opp_medio    = round(mean(oportunities,            na.rm = TRUE), 1),
    ips_min      = round(min(ips_amazon,               na.rm = TRUE), 1),
    ips_max      = round(max(ips_amazon,               na.rm = TRUE), 1),
    .groups = "drop"
  )

por_estado_2023 <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    n_municipios = n_distinct(municipality_code),
    ips_medio    = round(mean(ips_amazon,              na.rm = TRUE), 1),
    nhb_medio    = round(mean(basic_human_needs,       na.rm = TRUE), 1),
    fwb_medio    = round(mean(well_being_fundamentals, na.rm = TRUE), 1),
    opp_medio    = round(mean(oportunities,            na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  arrange(desc(ips_medio)) |>
  mutate(rank = row_number(), .before = state)

ranking_2023 <- ips |>
  filter(ano == 2023) |>
  select(municipality, state, ips_amazon,
         basic_human_needs, well_being_fundamentals, oportunities) |>
  mutate(across(where(is.numeric), \(x) round(x, 1))) |>
  arrange(desc(ips_amazon)) |>
  mutate(rank = row_number(), .before = municipality)

top15    <- slice_head(ranking_2023, n = 15)
bottom15 <- slice_tail(ranking_2023, n = 15)

componentes_estado <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    across(all_of(GRUPOS$componentes), \(x) round(mean(x, na.rm = TRUE), 1)),
    .groups = "drop"
  )

variacao <- ips |>
  filter(ano %in% c(2014, 2023)) |>
  group_by(state, ano) |>
  summarise(ips_medio = round(mean(ips_amazon, na.rm = TRUE), 1),
            .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = ips_medio,
              names_prefix = "ips_") |>
  mutate(
    variacao_pp  = round(ips_2023 - ips_2014, 1),
    variacao_pct = round((ips_2023 - ips_2014) / ips_2014 * 100, 1)
  ) |>
  arrange(desc(variacao_pp))

saneamento_estado <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    agua_adequada    = round(mean(adaquate_water_supply_percent_population,  na.rm = TRUE), 1),
    esgoto_adequado  = round(mean(adaquate_sewage_percent_population,        na.rm = TRUE), 1),
    coleta_lixo      = round(mean(adaquate_garbage_collection_percent_houses, na.rm = TRUE), 1),
    servicos_agua    = round(mean(index_water_services_percent_population,   na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  arrange(desc(esgoto_adequado))

seguranca_estado <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    homicidios        = round(mean(homicides_deaths_100_000_people,         na.rm = TRUE), 1),
    homicidios_jovens = round(mean(youth_murders_deaths_100_000_people_15_to_29_years_old, na.rm = TRUE), 1),
    acidentes_transito = round(mean(traffic_accidents_deaths_100_000_people, na.rm = TRUE), 1),
    violencia_mulher  = round(mean(violence_against_women_per_100_000_women, na.rm = TRUE), 1),
    violencia_crianca = round(mean(violence_against_child_number_of_cases_per_100_000_kids_between_0_and_14_years_old, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  arrange(homicidios)

educacao_estado <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    ideb              = round(mean(elementary_education_quality_ideb_0_to_10_scale,      na.rm = TRUE), 2),
    abandono          = round(mean(elementary_school_dropout_percent_students,            na.rm = TRUE), 1),
    distorcao_fund    = round(mean(elementary_school_age_grade_distortion_percent_students, na.rm = TRUE), 1),
    distorcao_medio   = round(mean(high_school_age_grade_distortion_percent_students,     na.rm = TRUE), 1),
    reprovacao        = round(mean(students_failing_elementary_school_percent,            na.rm = TRUE), 1),
    trab_infantil     = round(mean(child_labor_number_families_with_at_least_one_kid_working_per_1_000_families, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  arrange(desc(ideb))

ambiente_estado <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    desmat_recente    = round(mean(recent_deforestation_percent_municipality_area,       na.rm = TRUE), 2),
    desmat_acumulado  = round(mean(accumulated_deforestation_percent_municipality_area,  na.rm = TRUE), 1),
    areas_protegidas  = round(mean(protected_areas_percent_municipality_area,            na.rm = TRUE), 1),
    co2_habitante     = round(mean(co2_emission_ton_of_co2_per_inhabitant,               na.rm = TRUE), 1),
    focos_calor       = round(mean(number_of_hotspots_per_1_000_inhabitant,              na.rm = TRUE), 2),
    .groups = "drop"
  ) |>
  arrange(desmat_recente)

descritivas_gerais <- ips |>
  filter(ano == 2023) |>
  select(all_of(c(GRUPOS$indices, GRUPOS$componentes))) |>
  pivot_longer(everything(), names_to = "indicador", values_to = "valor") |>
  group_by(indicador) |>
  summarise(
    media   = round(mean(valor,   na.rm = TRUE), 1),
    mediana = round(median(valor, na.rm = TRUE), 1),
    dp      = round(sd(valor,     na.rm = TRUE), 1),
    minimo  = round(min(valor,    na.rm = TRUE), 1),
    maximo  = round(max(valor,    na.rm = TRUE), 1),
    .groups = "drop"
  )

# -----------------------------------------------------------------------
## PT
# -----------------------------------------------------------------------

tab01_pt <- evolucao_anual |>
  gt() |>
  tab_header(
    title    = "Evolução dos índices do IPS Amazônia",
    subtitle = "Média municipal por ano — Amazônia Legal"
  ) |>
  cols_label(
    ano          = "Ano", n_municipios = "Municípios",
    ips_medio    = "IPS médio", ips_mediano = "IPS mediano",
    nhb_medio    = "Nec. Humanas", fwb_medio = "Fund. Bem-Estar",
    opp_medio    = "Oportunidades", ips_min = "Mínimo", ips_max = "Máximo"
  ) |>
  tab_spanner(label = "IPS Amazônia",
              columns = c(ips_medio, ips_mediano, ips_min, ips_max)) |>
  tab_spanner(label = "Dimensões",
              columns = c(nhb_medio, fwb_medio, opp_medio)) |>
  gt_color_rows(columns = ips_medio,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -ano) |>
  tab_source_note(source_note = caption_ips()) |>
  tema_gt()

salvar_gt(tab01_pt, "tab_01_evolucao_indices_pt")

tab02_pt <- por_estado_2023 |>
  gt() |>
  tab_header(
    title    = "Desempenho do IPS Amazônia por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    rank = "#", state = "Estado", n_municipios = "Municípios",
    ips_medio = "IPS médio", nhb_medio = "Nec. Humanas",
    fwb_medio = "Fund. Bem-Estar", opp_medio = "Oportunidades"
  ) |>
  gt_color_rows(columns = ips_medio,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab02_pt, "tab_02_indices_por_estado_2023_pt")

tab03_pt <- top15 |>
  gt() |>
  tab_header(
    title    = "15 municípios com maior IPS Amazônia",
    subtitle = "2023 — Amazônia Legal"
  ) |>
  cols_label(
    rank = "#", municipality = "Município", state = "Estado",
    ips_amazon = "IPS", basic_human_needs = "Nec. Humanas",
    well_being_fundamentals = "Fund. Bem-Estar", oportunities = "Oportunidades"
  ) |>
  gt_color_rows(columns = ips_amazon,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -c(municipality, state)) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab03_pt, "tab_03_top15_municipios_pt")

tab04_pt <- bottom15 |>
  gt() |>
  tab_header(
    title    = "15 municípios com menor IPS Amazônia",
    subtitle = "2023 — Amazônia Legal"
  ) |>
  cols_label(
    rank = "#", municipality = "Município", state = "Estado",
    ips_amazon = "IPS", basic_human_needs = "Nec. Humanas",
    well_being_fundamentals = "Fund. Bem-Estar", oportunities = "Oportunidades"
  ) |>
  gt_color_rows(columns = ips_amazon,
                palette = c("#B71C1C","#FFF8E1"), domain = NULL) |>
  cols_align(align = "center", columns = -c(municipality, state)) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab04_pt, "tab_04_bottom15_municipios_pt")

tab05_pt <- componentes_estado |>
  gt() |>
  tab_header(
    title    = "Componentes do IPS Amazônia por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    state = "Estado",
    nutrition_and_basic_medical_care  = "Nutrição",
    water_and_sanitation              = "Água e saneamento",
    habitation                        = "Habitação",
    personal_safety                   = "Segurança",
    access_to_basic_knowledge         = "Educ. básica",
    access_to_info_and_comunication   = "Comunicação",
    health_and_well_being             = "Saúde",
    environment_quality               = "Meio ambiente",
    individual_rights                 = "Dir. individuais",
    individual_freedom_of_choice      = "Liberdade",
    tolerance_and_inclusion           = "Inclusão",
    higher_education_access           = "Educ. superior"
  ) |>
  tab_spanner(label = "Necessidades Humanas Básicas",
              columns = c(nutrition_and_basic_medical_care, water_and_sanitation,
                          habitation, personal_safety)) |>
  tab_spanner(label = "Fundamentos do Bem-Estar",
              columns = c(access_to_basic_knowledge, access_to_info_and_comunication,
                          health_and_well_being, environment_quality)) |>
  tab_spanner(label = "Oportunidades",
              columns = c(individual_rights, individual_freedom_of_choice,
                          tolerance_and_inclusion, higher_education_access)) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab05_pt, "tab_05_componentes_por_estado_pt")

tab06_pt <- variacao |>
  gt() |>
  tab_header(
    title    = "Variação do IPS Amazônia por estado",
    subtitle = "Comparativo 2014–2023"
  ) |>
  cols_label(
    state = "Estado", ips_2014 = "IPS 2014", ips_2023 = "IPS 2023",
    variacao_pp = "Variação (p.p.)", variacao_pct = "Variação (%)"
  ) |>
  tab_style(
    style     = cell_text(color = "#2E7D32", weight = "bold"),
    locations = cells_body(columns = variacao_pp, rows = variacao_pp > 0)
  ) |>
  tab_style(
    style     = cell_text(color = "#B71C1C", weight = "bold"),
    locations = cells_body(columns = variacao_pp, rows = variacao_pp < 0)
  ) |>
  fmt_number(columns = c(variacao_pp, variacao_pct),
             decimals = 1, force_sign = TRUE) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2014 e 2023")) |>
  tema_gt()

salvar_gt(tab06_pt, "tab_06_variacao_2014_2023_pt")

tab07_pt <- saneamento_estado |>
  gt() |>
  tab_header(
    title    = "Indicadores de saneamento por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    state            = "Estado",
    agua_adequada    = "Água adequada (%)",
    esgoto_adequado  = "Esgoto adequado (%)",
    coleta_lixo      = "Coleta de lixo (%)",
    servicos_agua    = "Serviços de água (%)"
  ) |>
  gt_color_rows(columns = esgoto_adequado,
                palette = c("#FFF8E1","#1565C0"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab07_pt, "tab_07_saneamento_por_estado_pt")

tab08_pt <- seguranca_estado |>
  gt() |>
  tab_header(
    title    = "Indicadores de segurança por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    state              = "Estado",
    homicidios         = "Homicídios (por 100 mil)",
    homicidios_jovens  = "Hom. jovens (por 100 mil)",
    acidentes_transito = "Acid. trânsito (por 100 mil)",
    violencia_mulher   = "Viol. mulher (por 100 mil)",
    violencia_crianca  = "Viol. criança (por 100 mil)"
  ) |>
  gt_color_rows(columns = homicidios,
                palette = c("#FFF8E1","#B71C1C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab08_pt, "tab_08_seguranca_por_estado_pt")

tab09_pt <- educacao_estado |>
  gt() |>
  tab_header(
    title    = "Indicadores de educação por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    state           = "Estado",
    ideb            = "IDEB (0–10)",
    abandono        = "Abandono escolar (%)",
    distorcao_fund  = "Distorção fund. (%)",
    distorcao_medio = "Distorção médio (%)",
    reprovacao      = "Reprovação (%)",
    trab_infantil   = "Trab. infantil (por 1.000 fam.)"
  ) |>
  gt_color_rows(columns = ideb,
                palette = c("#FFF8E1","#1B5E20"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab09_pt, "tab_09_educacao_por_estado_pt")

tab10_pt <- ambiente_estado |>
  gt() |>
  tab_header(
    title    = "Indicadores ambientais por estado",
    subtitle = "Média municipal — 2023"
  ) |>
  cols_label(
    state            = "Estado",
    desmat_recente   = "Desmat. recente (%)",
    desmat_acumulado = "Desmat. acumulado (%)",
    areas_protegidas = "Áreas protegidas (%)",
    co2_habitante    = "CO₂ (ton/habitante)",
    focos_calor      = "Focos de calor (por 1.000 hab.)"
  ) |>
  gt_color_rows(columns = desmat_recente,
                palette = c("#E8F5E9","#B71C1C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab10_pt, "tab_10_ambiente_por_estado_pt")

tab11_pt <- descritivas_gerais |>
  gt() |>
  tab_header(
    title    = "Estatísticas descritivas dos índices e componentes",
    subtitle = "Distribuição municipal — 2023"
  ) |>
  cols_label(
    indicador = "Indicador",
    media     = "Média",
    mediana   = "Mediana",
    dp        = "Desvio padrão",
    minimo    = "Mínimo",
    maximo    = "Máximo"
  ) |>
  cols_align(align = "center", columns = -indicador) |>
  tab_source_note(source_note = caption_ips("2023")) |>
  tema_gt()

salvar_gt(tab11_pt, "tab_11_descritivas_gerais_pt")

# -----------------------------------------------------------------------
## EN
# -----------------------------------------------------------------------

caption_en <- function(years = "2014, 2018, 2021 and 2023") {
  glue::glue("Source: IPS Amazônia / DataZoom — PUC-Rio ({years}).")
}

tab01_en <- evolucao_anual |>
  gt() |>
  tab_header(
    title    = "Evolution of IPS Amazônia indices",
    subtitle = "Municipal average by year — Legal Amazon"
  ) |>
  cols_label(
    ano = "Year", n_municipios = "Municipalities",
    ips_medio = "Mean IPS", ips_mediano = "Median IPS",
    nhb_medio = "Basic Human Needs", fwb_medio = "Wellbeing Foundations",
    opp_medio = "Opportunities", ips_min = "Minimum", ips_max = "Maximum"
  ) |>
  tab_spanner(label = "IPS Amazônia",
              columns = c(ips_medio, ips_mediano, ips_min, ips_max)) |>
  tab_spanner(label = "Dimensions",
              columns = c(nhb_medio, fwb_medio, opp_medio)) |>
  gt_color_rows(columns = ips_medio,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -ano) |>
  tab_source_note(source_note = caption_en()) |>
  tema_gt()

salvar_gt(tab01_en, "tab_01_evolucao_indices_en")

tab02_en <- por_estado_2023 |>
  gt() |>
  tab_header(
    title    = "IPS Amazônia performance by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    rank = "#", state = "State", n_municipios = "Municipalities",
    ips_medio = "Mean IPS", nhb_medio = "Basic Human Needs",
    fwb_medio = "Wellbeing Foundations", opp_medio = "Opportunities"
  ) |>
  gt_color_rows(columns = ips_medio,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab02_en, "tab_02_indices_por_estado_2023_en")

tab03_en <- top15 |>
  gt() |>
  tab_header(
    title    = "15 municipalities with highest IPS Amazônia",
    subtitle = "2023 — Legal Amazon"
  ) |>
  cols_label(
    rank = "#", municipality = "Municipality", state = "State",
    ips_amazon = "IPS", basic_human_needs = "Basic Human Needs",
    well_being_fundamentals = "Wellbeing Foundations",
    oportunities = "Opportunities"
  ) |>
  gt_color_rows(columns = ips_amazon,
                palette = c("#D9E8F5","#0D3B5C"), domain = NULL) |>
  cols_align(align = "center", columns = -c(municipality, state)) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab03_en, "tab_03_top15_municipios_en")

tab04_en <- bottom15 |>
  gt() |>
  tab_header(
    title    = "15 municipalities with lowest IPS Amazônia",
    subtitle = "2023 — Legal Amazon"
  ) |>
  cols_label(
    rank = "#", municipality = "Municipality", state = "State",
    ips_amazon = "IPS", basic_human_needs = "Basic Human Needs",
    well_being_fundamentals = "Wellbeing Foundations",
    oportunities = "Opportunities"
  ) |>
  gt_color_rows(columns = ips_amazon,
                palette = c("#B71C1C","#FFF8E1"), domain = NULL) |>
  cols_align(align = "center", columns = -c(municipality, state)) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab04_en, "tab_04_bottom15_municipios_en")

tab05_en <- componentes_estado |>
  gt() |>
  tab_header(
    title    = "IPS Amazônia components by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    state = "State",
    nutrition_and_basic_medical_care  = "Nutrition",
    water_and_sanitation              = "Water & sanitation",
    habitation                        = "Housing",
    personal_safety                   = "Personal safety",
    access_to_basic_knowledge         = "Basic education",
    access_to_info_and_comunication   = "Communication",
    health_and_well_being             = "Health",
    environment_quality               = "Environment",
    individual_rights                 = "Ind. rights",
    individual_freedom_of_choice      = "Freedom",
    tolerance_and_inclusion           = "Inclusion",
    higher_education_access           = "Higher educ."
  ) |>
  tab_spanner(label = "Basic Human Needs",
              columns = c(nutrition_and_basic_medical_care, water_and_sanitation,
                          habitation, personal_safety)) |>
  tab_spanner(label = "Wellbeing Foundations",
              columns = c(access_to_basic_knowledge, access_to_info_and_comunication,
                          health_and_well_being, environment_quality)) |>
  tab_spanner(label = "Opportunities",
              columns = c(individual_rights, individual_freedom_of_choice,
                          tolerance_and_inclusion, higher_education_access)) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab05_en, "tab_05_componentes_por_estado_en")

tab06_en <- variacao |>
  gt() |>
  tab_header(
    title    = "IPS Amazônia change by state",
    subtitle = "2014 to 2023 comparison"
  ) |>
  cols_label(
    state = "State", ips_2014 = "IPS 2014", ips_2023 = "IPS 2023",
    variacao_pp = "Change (p.p.)", variacao_pct = "Change (%)"
  ) |>
  tab_style(
    style     = cell_text(color = "#2E7D32", weight = "bold"),
    locations = cells_body(columns = variacao_pp, rows = variacao_pp > 0)
  ) |>
  tab_style(
    style     = cell_text(color = "#B71C1C", weight = "bold"),
    locations = cells_body(columns = variacao_pp, rows = variacao_pp < 0)
  ) |>
  fmt_number(columns = c(variacao_pp, variacao_pct),
             decimals = 1, force_sign = TRUE) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2014 and 2023")) |>
  tema_gt()

salvar_gt(tab06_en, "tab_06_variacao_2014_2023_en")

tab07_en <- saneamento_estado |>
  gt() |>
  tab_header(
    title    = "Sanitation indicators by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    state            = "State",
    agua_adequada    = "Adequate water (%)",
    esgoto_adequado  = "Adequate sewage (%)",
    coleta_lixo      = "Waste collection (%)",
    servicos_agua    = "Water services (%)"
  ) |>
  gt_color_rows(columns = esgoto_adequado,
                palette = c("#FFF8E1","#1565C0"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab07_en, "tab_07_saneamento_por_estado_en")

tab08_en <- seguranca_estado |>
  gt() |>
  tab_header(
    title    = "Safety indicators by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    state              = "State",
    homicidios         = "Homicides (per 100,000)",
    homicidios_jovens  = "Youth homicides (per 100,000)",
    acidentes_transito = "Traffic accidents (per 100,000)",
    violencia_mulher   = "Violence against women (per 100,000)",
    violencia_crianca  = "Violence against children (per 100,000)"
  ) |>
  gt_color_rows(columns = homicidios,
                palette = c("#FFF8E1","#B71C1C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab08_en, "tab_08_seguranca_por_estado_en")

tab09_en <- educacao_estado |>
  gt() |>
  tab_header(
    title    = "Education indicators by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    state           = "State",
    ideb            = "IDEB (0–10)",
    abandono        = "School dropout (%)",
    distorcao_fund  = "Grade distortion — primary (%)",
    distorcao_medio = "Grade distortion — secondary (%)",
    reprovacao      = "Failure rate (%)",
    trab_infantil   = "Child labour (per 1,000 fam.)"
  ) |>
  gt_color_rows(columns = ideb,
                palette = c("#FFF8E1","#1B5E20"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab09_en, "tab_09_educacao_por_estado_en")

tab10_en <- ambiente_estado |>
  gt() |>
  tab_header(
    title    = "Environmental indicators by state",
    subtitle = "Municipal average — 2023"
  ) |>
  cols_label(
    state            = "State",
    desmat_recente   = "Recent deforestation (%)",
    desmat_acumulado = "Accumulated deforestation (%)",
    areas_protegidas = "Protected areas (%)",
    co2_habitante    = "CO₂ (ton/inhabitant)",
    focos_calor      = "Hotspots (per 1,000 inhab.)"
  ) |>
  gt_color_rows(columns = desmat_recente,
                palette = c("#E8F5E9","#B71C1C"), domain = NULL) |>
  cols_align(align = "center", columns = -state) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab10_en, "tab_10_ambiente_por_estado_en")

tab11_en <- descritivas_gerais |>
  gt() |>
  tab_header(
    title    = "Descriptive statistics — indices and components",
    subtitle = "Municipal distribution — 2023"
  ) |>
  cols_label(
    indicador = "Indicator",
    media     = "Mean",
    mediana   = "Median",
    dp        = "Std. deviation",
    minimo    = "Minimum",
    maximo    = "Maximum"
  ) |>
  cols_align(align = "center", columns = -indicador) |>
  tab_source_note(source_note = caption_en("2023")) |>
  tema_gt()

salvar_gt(tab11_en, "tab_11_descritivas_gerais_en")

cat("Tabelas salvas em outputs/tables/:\n")
list.files(PATH$tables, pattern = "\\.png$") |>
  sort() |>
  purrr::walk(\(f) cat(glue::glue("  {f}\n")))