source(here::here("00_config.R"))
library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(scales)
library(patchwork)

ips      <- readRDS(file.path(PATH$processed, "ips_completa.rds"))
ips_long <- readRDS(file.path(PATH$processed, "ips_long.rds"))
GRUPOS   <- readRDS(file.path(PATH$processed, "grupos_variaveis.rds"))

LABELS_PT <- c(
  ips_amazon              = "IPS Amazônia",
  basic_human_needs       = "Necessidades Humanas Básicas",
  well_being_fundamentals = "Fundamentos do Bem-Estar",
  oportunities            = "Oportunidades",
  nutrition_and_basic_medical_care  = "Nutrição e cuidados básicos",
  water_and_sanitation              = "Água e saneamento",
  habitation                        = "Habitação",
  personal_safety                   = "Segurança pessoal",
  access_to_basic_knowledge         = "Acesso ao conhecimento básico",
  access_to_info_and_comunication   = "Acesso à informação",
  health_and_well_being             = "Saúde e bem-estar",
  environment_quality               = "Qualidade ambiental",
  individual_rights                 = "Direitos individuais",
  individual_freedom_of_choice      = "Liberdade de escolha",
  tolerance_and_inclusion           = "Tolerância e inclusão",
  higher_education_access           = "Acesso à educação superior"
)

LABELS_EN <- c(
  ips_amazon              = "IPS Amazônia",
  basic_human_needs       = "Basic Human Needs",
  well_being_fundamentals = "Wellbeing Foundations",
  oportunities            = "Opportunities",
  nutrition_and_basic_medical_care  = "Nutrition & basic care",
  water_and_sanitation              = "Water & sanitation",
  habitation                        = "Housing",
  personal_safety                   = "Personal safety",
  access_to_basic_knowledge         = "Access to basic knowledge",
  access_to_info_and_comunication   = "Access to information",
  health_and_well_being             = "Health & wellbeing",
  environment_quality               = "Environmental quality",
  individual_rights                 = "Individual rights",
  individual_freedom_of_choice      = "Freedom of choice",
  tolerance_and_inclusion           = "Tolerance & inclusion",
  higher_education_access           = "Access to higher education"
)

caption_en <- function(years = "2014, 2018, 2021 and 2023") {
  glue::glue("Source: IPS Amazônia / DataZoom — PUC-Rio ({years}).")
}

PALETA_EN <- c(
  "IPS Amazônia"          = CORES$ips,
  "Basic Human Needs"     = CORES$nhb,
  "Wellbeing Foundations" = CORES$fwb,
  "Opportunities"         = CORES$opp
)

# -----------------------------------------------------------------------
# Dados auxiliares
# -----------------------------------------------------------------------

evolucao_dimensoes_pt <- ips |>
  group_by(ano) |>
  summarise(
    `IPS Amazônia`               = mean(ips_amazon,              na.rm = TRUE),
    `Necessidades Humanas Básicas` = mean(basic_human_needs,     na.rm = TRUE),
    `Fundamentos do Bem-Estar`   = mean(well_being_fundamentals, na.rm = TRUE),
    `Oportunidades`              = mean(oportunities,            na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-ano, names_to = "dimensao", values_to = "valor")

evolucao_dimensoes_en <- ips |>
  group_by(ano) |>
  summarise(
    `IPS Amazônia`          = mean(ips_amazon,              na.rm = TRUE),
    `Basic Human Needs`     = mean(basic_human_needs,       na.rm = TRUE),
    `Wellbeing Foundations` = mean(well_being_fundamentals, na.rm = TRUE),
    `Opportunities`         = mean(oportunities,            na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-ano, names_to = "dimension", values_to = "value")

componentes_uf_2023 <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    across(all_of(GRUPOS$componentes), \(x) mean(x, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  pivot_longer(-state, names_to = "componente", values_to = "valor")

evolucao_saneamento <- ips |>
  group_by(ano) |>
  summarise(
    agua    = mean(adaquate_water_supply_percent_population,  na.rm = TRUE),
    esgoto  = mean(adaquate_sewage_percent_population,        na.rm = TRUE),
    lixo    = mean(adaquate_garbage_collection_percent_houses, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-ano, names_to = "indicador", values_to = "valor")

evolucao_educacao <- ips |>
  group_by(ano) |>
  summarise(
    ideb       = mean(elementary_education_quality_ideb_0_to_10_scale,   na.rm = TRUE),
    abandono   = mean(elementary_school_dropout_percent_students,         na.rm = TRUE),
    distorcao  = mean(elementary_school_age_grade_distortion_percent_students, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-ano, names_to = "indicador", values_to = "valor")

evolucao_desmat <- ips |>
  group_by(ano) |>
  summarise(
    recente   = mean(recent_deforestation_percent_municipality_area,      na.rm = TRUE),
    acumulado = mean(accumulated_deforestation_percent_municipality_area,  na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-ano, names_to = "indicador", values_to = "valor")

violencia_mulher_uf <- ips |>
  group_by(state, ano) |>
  summarise(
    violencia = mean(violence_against_women_per_100_000_women, na.rm = TRUE),
    .groups = "drop"
  )

trab_infantil_uf <- ips |>
  group_by(state, ano) |>
  summarise(
    trab_infantil = mean(
      child_labor_number_families_with_at_least_one_kid_working_per_1_000_families,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# -----------------------------------------------------------------------
## PT
# -----------------------------------------------------------------------

# FIG 01 PT — Evolução das dimensões
fig01_pt <- evolucao_dimensoes_pt |>
  ggplot(aes(x = ano, y = valor, color = dimensao, group = dimensao)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = dimensao), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = round(valor, 1)),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(values = PALETA_DIMENSOES, name = NULL) +
  scale_fill_manual(values  = PALETA_DIMENSOES, name = NULL) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(limits = c(30, 80),
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title    = "Evolução do IPS Amazônia e suas dimensões",
       subtitle = "Média municipal — Amazônia Legal, 2014–2023",
       x = NULL, y = "Pontuação média",
       caption  = caption_ips()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_01_evolucao_dimensoes_pt", largura = 10, altura = 6)

# FIG 02 PT — Boxplot por estado e ano
fig02_pt <- ips |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = ips_amazon, y = fct_reorder(state, ips_amazon),
             fill = state, color = state)) +
  geom_boxplot(alpha = 0.25, outlier.shape = 21, outlier.size = 1.8,
               outlier.stroke = 0.7, width = 0.6) +
  geom_jitter(height = 0.12, size = 0.8, alpha = 0.3) +
  facet_wrap(~ano, nrow = 1) +
  scale_fill_manual(values  = PALETA_UF, guide = "none") +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_x_continuous(limits = c(20, 90)) +
  labs(title    = "Distribuição do IPS Amazônia por estado",
       subtitle = "Cada ponto representa um município",
       x = "IPS Amazônia", y = NULL,
       caption  = caption_ips()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE) +
  theme(panel.spacing = unit(0.8, "lines"))

salvar_figura("fig_02_boxplot_estado_pt", largura = 14, altura = 6)

# FIG 03 PT — Ranking de estados 2023
fig03_pt <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(ips_medio = mean(ips_amazon, na.rm = TRUE), .groups = "drop") |>
  mutate(state = fct_reorder(state, ips_medio)) |>
  ggplot(aes(x = ips_medio, y = state, color = state)) +
  geom_segment(aes(x = 0, xend = ips_medio, yend = state),
               color = CORES$cinza2, linewidth = 0.7) +
  geom_point(size = 4) +
  geom_text(aes(label = round(ips_medio, 1)),
            hjust = -0.4, size = 3.2, family = FONTE_CORPO,
            color = CORES$subtexto) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_x_continuous(limits = c(0, 75),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title    = "Ranking de estados por IPS Amazônia",
       subtitle = "Pontuação média municipal — 2023",
       x = "IPS médio", y = NULL,
       caption  = caption_ips("2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE)

salvar_figura("fig_03_ranking_estados_pt", largura = 9, altura = 6)

# FIG 04 PT — Heatmap de componentes por estado
fig04_pt <- componentes_uf_2023 |>
  mutate(
    componente_label = LABELS_PT[componente],
    componente_label = fct_reorder(componente_label, valor)
  ) |>
  ggplot(aes(x = state, y = componente_label, fill = valor)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = round(valor, 0)),
            size = 2.8, family = FONTE_CORPO,
            color = "white", fontface = "bold") +
  scale_fill_gradientn(
    colours = c("#D9E8F5","#1976D2","#0D3B5C"),
    name    = "Pontuação", limits = c(0, 100),
    guide   = guide_colorbar(
      barwidth = unit(12, "lines"), barheight = unit(0.5, "lines"),
      title.position = "top", title.hjust = 0.5
    )
  ) +
  labs(title    = "Componentes do IPS Amazônia por estado",
       subtitle = "Média municipal — 2023",
       x = NULL, y = NULL,
       caption  = caption_ips("2023")) +
  tema_ips(grid_h = FALSE, legenda_pos = "bottom") +
  theme(axis.text.x = element_text(size = 9))

salvar_figura("fig_04_heatmap_componentes_pt", largura = 12, altura = 7)

# FIG 05 PT — Dispersão IPS x Oportunidades
fig05_pt <- ips |>
  filter(ano == 2023) |>
  ggplot(aes(x = oportunities, y = ips_amazon, color = state)) +
  geom_point(alpha = 0.55, size = 1.8) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = CORES$cinza3, linewidth = 0.7, linetype = "dashed") +
  scale_color_manual(values = PALETA_UF, name = "Estado") +
  labs(title    = "IPS Amazônia e dimensão Oportunidades",
       subtitle = "Cada ponto representa um município — 2023",
       x = "Oportunidades", y = "IPS Amazônia",
       caption  = caption_ips("2023")) +
  tema_ips(grid_h = TRUE, grid_v = TRUE, legenda_pos = "right")

salvar_figura("fig_05_dispersao_ips_oportunidades_pt", largura = 10, altura = 6.5)

# FIG 06 PT — Variação 2014–2023 por estado
fig06_pt <- ips |>
  filter(ano %in% c(2014, 2023)) |>
  group_by(state, ano) |>
  summarise(ips_medio = mean(ips_amazon, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = ips_medio,
              names_prefix = "ips_") |>
  mutate(variacao = ips_2023 - ips_2014,
         state    = fct_reorder(state, variacao)) |>
  ggplot(aes(x = variacao, y = state,
             fill = variacao > 0, color = variacao > 0)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_vline(xintercept = 0, color = CORES$cinza3, linewidth = 0.6) +
  scale_fill_manual(values  = c("TRUE" = CORES$fwb, "FALSE" = CORES$opp),
                    guide = "none") +
  scale_color_manual(values = c("TRUE" = CORES$fwb, "FALSE" = CORES$opp),
                     guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title    = "Variação do IPS Amazônia por estado",
       subtitle = "Diferença na pontuação média entre 2014 e 2023",
       x = "Variação (pontos)", y = NULL,
       caption  = caption_ips("2014 e 2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE)

salvar_figura("fig_06_variacao_estado_pt", largura = 9, altura = 6)

# FIG 07 PT — Perfil de dimensões por estado
fig07_pt <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    `Nec. Humanas Básicas` = mean(basic_human_needs,       na.rm = TRUE),
    `Fund. Bem-Estar`      = mean(well_being_fundamentals, na.rm = TRUE),
    `Oportunidades`        = mean(oportunities,            na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-state, names_to = "dimensao", values_to = "valor") |>
  mutate(state = fct_reorder(state, valor, .fun = mean)) |>
  ggplot(aes(x = valor, y = state, color = dimensao)) +
  geom_line(aes(group = state), color = CORES$cinza2, linewidth = 0.5) +
  geom_point(size = 3.5) +
  scale_color_manual(
    values = c("Nec. Humanas Básicas" = CORES$nhb,
               "Fund. Bem-Estar"      = CORES$fwb,
               "Oportunidades"        = CORES$opp),
    name = NULL
  ) +
  scale_x_continuous(limits = c(30, 80)) +
  labs(title    = "Perfil das dimensões do IPS Amazônia por estado",
       subtitle = "Pontuação média municipal — 2023",
       x = "Pontuação", y = NULL,
       caption  = caption_ips("2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_07_perfil_dimensoes_pt", largura = 10, altura = 6.5)

# FIG 08 PT — Evolução do saneamento
CORES_SANEAMENTO <- c(
  "agua"   = CORES$nhb,
  "esgoto" = CORES$ips,
  "lixo"   = CORES$fwb
)

LABELS_SANEAMENTO_PT <- c(
  "agua"   = "Água adequada",
  "esgoto" = "Esgoto adequado",
  "lixo"   = "Coleta de lixo"
)

fig08_pt <- evolucao_saneamento |>
  mutate(label = LABELS_SANEAMENTO_PT[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = paste0(round(valor, 1), "%")),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(values = setNames(CORES_SANEAMENTO,
                                       LABELS_SANEAMENTO_PT), name = NULL) +
  scale_fill_manual(values  = setNames(CORES_SANEAMENTO,
                                       LABELS_SANEAMENTO_PT), name = NULL) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     limits = c(0, 100),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title    = "Evolução dos indicadores de saneamento",
       subtitle = "Média municipal — Amazônia Legal, 2014–2023",
       x = NULL, y = "Cobertura (%)",
       caption  = caption_ips()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_08_evolucao_saneamento_pt", largura = 10, altura = 6)

# FIG 09 PT — Evolução da educação
LABELS_EDUCACAO_PT <- c(
  "ideb"      = "IDEB (escala 0–10)",
  "abandono"  = "Abandono escolar (%)",
  "distorcao" = "Distorção idade-série fund. (%)"
)

fig09_pt <- evolucao_educacao |>
  mutate(label = LABELS_EDUCACAO_PT[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = round(valor, 1)),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(
    values = c("IDEB (escala 0–10)"               = CORES$fwb,
               "Abandono escolar (%)"              = CORES$opp,
               "Distorção idade-série fund. (%)"   = CORES$nhb),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("IDEB (escala 0–10)"               = CORES$fwb,
               "Abandono escolar (%)"              = CORES$opp,
               "Distorção idade-série fund. (%)"   = CORES$nhb),
    name = NULL
  ) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  labs(title    = "Evolução dos indicadores de educação",
       subtitle = "Média municipal — Amazônia Legal, 2014–2023",
       x = NULL, y = "Valor do indicador",
       caption  = caption_ips()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_09_evolucao_educacao_pt", largura = 10, altura = 6)

# FIG 10 PT — Evolução do desmatamento
LABELS_DESMAT_PT <- c(
  "recente"   = "Desmatamento recente (%)",
  "acumulado" = "Desmatamento acumulado (%)"
)

fig10_pt <- evolucao_desmat |>
  mutate(label = LABELS_DESMAT_PT[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = paste0(round(valor, 2), "%")),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(
    values = c("Desmatamento recente (%)"   = "#B71C1C",
               "Desmatamento acumulado (%)" = "#E65100"),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("Desmatamento recente (%)"   = "#B71C1C",
               "Desmatamento acumulado (%)" = "#E65100"),
    name = NULL
  ) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(mult = c(0.05, 0.1))) +
  labs(title    = "Evolução do desmatamento na Amazônia Legal",
       subtitle = "Média municipal — 2014–2023",
       x = NULL, y = "% da área municipal",
       caption  = caption_ips()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_10_evolucao_desmatamento_pt", largura = 10, altura = 6)

# FIG 11 PT — Dispersão IPS x Desmatamento
fig11_pt <- ips |>
  filter(ano == 2023) |>
  ggplot(aes(x = recent_deforestation_percent_municipality_area,
             y = ips_amazon, color = state)) +
  geom_point(alpha = 0.55, size = 1.8) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = CORES$cinza3, linewidth = 0.7, linetype = "dashed") +
  scale_color_manual(values = PALETA_UF, name = "Estado") +
  labs(title    = "IPS Amazônia e desmatamento recente",
       subtitle = "Cada ponto representa um município — 2023",
       x = "Desmatamento recente (% da área municipal)",
       y = "IPS Amazônia",
       caption  = caption_ips("2023")) +
  tema_ips(grid_h = TRUE, grid_v = TRUE, legenda_pos = "right")

salvar_figura("fig_11_dispersao_ips_desmatamento_pt", largura = 10, altura = 6.5)

# FIG 12 PT — Violência contra mulher por estado
fig12_pt <- violencia_mulher_uf |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = violencia, y = fct_reorder(state, violencia),
             color = state, group = state)) +
  geom_line(color = CORES$cinza2, linewidth = 0.5) +
  geom_point(aes(shape = ano), size = 3) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_shape_manual(values = c(16, 17, 15, 18), name = "Ano") +
  labs(title    = "Violência contra mulheres por estado",
       subtitle = "Casos por 100 mil mulheres — 2014–2023",
       x = "Casos por 100 mil mulheres", y = NULL,
       caption  = caption_ips()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_12_violencia_mulher_estado_pt", largura = 10, altura = 6)

# FIG 13 PT — Trabalho infantil por estado
fig13_pt <- trab_infantil_uf |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = trab_infantil, y = fct_reorder(state, trab_infantil),
             color = state, group = state)) +
  geom_line(color = CORES$cinza2, linewidth = 0.5) +
  geom_point(aes(shape = ano), size = 3) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_shape_manual(values = c(16, 17, 15, 18), name = "Ano") +
  labs(title    = "Trabalho infantil por estado",
       subtitle = "Famílias com ao menos uma criança trabalhando por 1.000 famílias — 2014–2023",
       x = "Por 1.000 famílias", y = NULL,
       caption  = caption_ips()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_13_trabalho_infantil_estado_pt", largura = 10, altura = 6)

# FIG 14 PT — Painel síntese
painel_pt <- fig01_pt + fig06_pt +
  plot_annotation(
    title    = "IPS Amazônia — Evolução e variação regional",
    subtitle = "Amazônia Legal, 2014–2023",
    caption  = caption_ips(),
    theme    = tema_ips()
  )

ggsave(file.path(PATH$figures, "fig_14_painel_sintetico_pt.png"),
       painel_pt, width = 18, height = 7, dpi = 300, bg = "white")

# -----------------------------------------------------------------------
## EN
# -----------------------------------------------------------------------

# FIG 01 EN
fig01_en <- evolucao_dimensoes_en |>
  ggplot(aes(x = ano, y = value, color = dimension, group = dimension)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = dimension), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = round(value, 1)),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(values = PALETA_EN, name = NULL) +
  scale_fill_manual(values  = PALETA_EN, name = NULL) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(limits = c(30, 80),
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title    = "Evolution of IPS Amazônia and its dimensions",
       subtitle = "Municipal average — Legal Amazon, 2014–2023",
       x = NULL, y = "Mean score",
       caption  = caption_en()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_01_evolucao_dimensoes_en", largura = 10, altura = 6)

# FIG 02 EN
fig02_en <- ips |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = ips_amazon, y = fct_reorder(state, ips_amazon),
             fill = state, color = state)) +
  geom_boxplot(alpha = 0.25, outlier.shape = 21, outlier.size = 1.8,
               outlier.stroke = 0.7, width = 0.6) +
  geom_jitter(height = 0.12, size = 0.8, alpha = 0.3) +
  facet_wrap(~ano, nrow = 1) +
  scale_fill_manual(values  = PALETA_UF, guide = "none") +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_x_continuous(limits = c(20, 90)) +
  labs(title    = "Distribution of IPS Amazônia by state",
       subtitle = "Each point represents a municipality",
       x = "IPS Amazônia", y = NULL,
       caption  = caption_en()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE) +
  theme(panel.spacing = unit(0.8, "lines"))

salvar_figura("fig_02_boxplot_estado_en", largura = 14, altura = 6)

# FIG 03 EN
fig03_en <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(ips_medio = mean(ips_amazon, na.rm = TRUE), .groups = "drop") |>
  mutate(state = fct_reorder(state, ips_medio)) |>
  ggplot(aes(x = ips_medio, y = state, color = state)) +
  geom_segment(aes(x = 0, xend = ips_medio, yend = state),
               color = CORES$cinza2, linewidth = 0.7) +
  geom_point(size = 4) +
  geom_text(aes(label = round(ips_medio, 1)),
            hjust = -0.4, size = 3.2, family = FONTE_CORPO,
            color = CORES$subtexto) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_x_continuous(limits = c(0, 75),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title    = "State ranking by IPS Amazônia",
       subtitle = "Municipal mean score — 2023",
       x = "Mean IPS", y = NULL,
       caption  = caption_en("2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE)

salvar_figura("fig_03_ranking_estados_en", largura = 9, altura = 6)

# FIG 04 EN
fig04_en <- componentes_uf_2023 |>
  mutate(
    componente_label = LABELS_EN[componente],
    componente_label = fct_reorder(componente_label, valor)
  ) |>
  ggplot(aes(x = state, y = componente_label, fill = valor)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = round(valor, 0)),
            size = 2.8, family = FONTE_CORPO,
            color = "white", fontface = "bold") +
  scale_fill_gradientn(
    colours = c("#D9E8F5","#1976D2","#0D3B5C"),
    name    = "Score", limits = c(0, 100),
    guide   = guide_colorbar(
      barwidth = unit(12, "lines"), barheight = unit(0.5, "lines"),
      title.position = "top", title.hjust = 0.5
    )
  ) +
  labs(title    = "IPS Amazônia components by state",
       subtitle = "Municipal average — 2023",
       x = NULL, y = NULL,
       caption  = caption_en("2023")) +
  tema_ips(grid_h = FALSE, legenda_pos = "bottom") +
  theme(axis.text.x = element_text(size = 9))

salvar_figura("fig_04_heatmap_componentes_en", largura = 12, altura = 7)

# FIG 05 EN
fig05_en <- ips |>
  filter(ano == 2023) |>
  ggplot(aes(x = oportunities, y = ips_amazon, color = state)) +
  geom_point(alpha = 0.55, size = 1.8) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = CORES$cinza3, linewidth = 0.7, linetype = "dashed") +
  scale_color_manual(values = PALETA_UF, name = "State") +
  labs(title    = "IPS Amazônia and the Opportunities dimension",
       subtitle = "Each point represents a municipality — 2023",
       x = "Opportunities", y = "IPS Amazônia",
       caption  = caption_en("2023")) +
  tema_ips(grid_h = TRUE, grid_v = TRUE, legenda_pos = "right")

salvar_figura("fig_05_dispersao_ips_oportunidades_en", largura = 10, altura = 6.5)

# FIG 06 EN
fig06_en <- ips |>
  filter(ano %in% c(2014, 2023)) |>
  group_by(state, ano) |>
  summarise(ips_medio = mean(ips_amazon, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = ips_medio,
              names_prefix = "ips_") |>
  mutate(variacao = ips_2023 - ips_2014,
         state    = fct_reorder(state, variacao)) |>
  ggplot(aes(x = variacao, y = state,
             fill = variacao > 0, color = variacao > 0)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_vline(xintercept = 0, color = CORES$cinza3, linewidth = 0.6) +
  scale_fill_manual(values  = c("TRUE" = CORES$fwb, "FALSE" = CORES$opp),
                    guide = "none") +
  scale_color_manual(values = c("TRUE" = CORES$fwb, "FALSE" = CORES$opp),
                     guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title    = "IPS Amazônia change by state",
       subtitle = "Difference in municipal mean score between 2014 and 2023",
       x = "Change (points)", y = NULL,
       caption  = caption_en("2014 and 2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE)

salvar_figura("fig_06_variacao_estado_en", largura = 9, altura = 6)

# FIG 07 EN
fig07_en <- ips |>
  filter(ano == 2023) |>
  group_by(state) |>
  summarise(
    `Basic Human Needs`     = mean(basic_human_needs,       na.rm = TRUE),
    `Wellbeing Foundations` = mean(well_being_fundamentals, na.rm = TRUE),
    `Opportunities`         = mean(oportunities,            na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-state, names_to = "dimension", values_to = "value") |>
  mutate(state = fct_reorder(state, value, .fun = mean)) |>
  ggplot(aes(x = value, y = state, color = dimension)) +
  geom_line(aes(group = state), color = CORES$cinza2, linewidth = 0.5) +
  geom_point(size = 3.5) +
  scale_color_manual(
    values = c("Basic Human Needs"     = CORES$nhb,
               "Wellbeing Foundations" = CORES$fwb,
               "Opportunities"         = CORES$opp),
    name = NULL
  ) +
  scale_x_continuous(limits = c(30, 80)) +
  labs(title    = "IPS Amazônia dimension profile by state",
       subtitle = "Municipal mean score — 2023",
       x = "Score", y = NULL,
       caption  = caption_en("2023")) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_07_perfil_dimensoes_en", largura = 10, altura = 6.5)

# FIG 08 EN
LABELS_SANEAMENTO_EN <- c(
  "agua"   = "Adequate water",
  "esgoto" = "Adequate sewage",
  "lixo"   = "Waste collection"
)

fig08_en <- evolucao_saneamento |>
  mutate(label = LABELS_SANEAMENTO_EN[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = paste0(round(valor, 1), "%")),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(
    values = c("Adequate water"  = CORES$nhb,
               "Adequate sewage" = CORES$ips,
               "Waste collection" = CORES$fwb),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("Adequate water"  = CORES$nhb,
               "Adequate sewage" = CORES$ips,
               "Waste collection" = CORES$fwb),
    name = NULL
  ) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     limits = c(0, 100),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title    = "Evolution of sanitation indicators",
       subtitle = "Municipal average — Legal Amazon, 2014–2023",
       x = NULL, y = "Coverage (%)",
       caption  = caption_en()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_08_evolucao_saneamento_en", largura = 10, altura = 6)

# FIG 09 EN
fig09_en <- evolucao_educacao |>
  mutate(label = c("ideb"      = "IDEB score (0–10)",
                   "abandono"  = "School dropout (%)",
                   "distorcao" = "Grade distortion — primary (%)")[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = round(valor, 1)),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(
    values = c("IDEB score (0–10)"            = CORES$fwb,
               "School dropout (%)"           = CORES$opp,
               "Grade distortion — primary (%)" = CORES$nhb),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("IDEB score (0–10)"            = CORES$fwb,
               "School dropout (%)"           = CORES$opp,
               "Grade distortion — primary (%)" = CORES$nhb),
    name = NULL
  ) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  labs(title    = "Evolution of education indicators",
       subtitle = "Municipal average — Legal Amazon, 2014–2023",
       x = NULL, y = "Indicator value",
       caption  = caption_en()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_09_evolucao_educacao_en", largura = 10, altura = 6)

# FIG 10 EN
fig10_en <- evolucao_desmat |>
  mutate(label = c("recente"   = "Recent deforestation (%)",
                   "acumulado" = "Accumulated deforestation (%)")[indicador]) |>
  ggplot(aes(x = ano, y = valor, color = label, group = label)) +
  geom_line(linewidth = 1.0) +
  geom_point(aes(fill = label), shape = 21, size = 3,
             stroke = 1.2, color = "white") +
  geom_text(aes(label = paste0(round(valor, 2), "%")),
            vjust = -1.2, size = 3.0, family = FONTE_CORPO) +
  scale_color_manual(
    values = c("Recent deforestation (%)"      = "#B71C1C",
               "Accumulated deforestation (%)" = "#E65100"),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("Recent deforestation (%)"      = "#B71C1C",
               "Accumulated deforestation (%)" = "#E65100"),
    name = NULL
  ) +
  scale_x_continuous(breaks = ANOS_IPS) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(mult = c(0.05, 0.1))) +
  labs(title    = "Evolution of deforestation in the Legal Amazon",
       subtitle = "Municipal average — 2014–2023",
       x = NULL, y = "% of municipal area",
       caption  = caption_en()) +
  tema_ips(legenda_pos = "top")

salvar_figura("fig_10_evolucao_desmatamento_en", largura = 10, altura = 6)

# FIG 11 EN
fig11_en <- ips |>
  filter(ano == 2023) |>
  ggplot(aes(x = recent_deforestation_percent_municipality_area,
             y = ips_amazon, color = state)) +
  geom_point(alpha = 0.55, size = 1.8) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = CORES$cinza3, linewidth = 0.7, linetype = "dashed") +
  scale_color_manual(values = PALETA_UF, name = "State") +
  labs(title    = "IPS Amazônia and recent deforestation",
       subtitle = "Each point represents a municipality — 2023",
       x = "Recent deforestation (% of municipal area)",
       y = "IPS Amazônia",
       caption  = caption_en("2023")) +
  tema_ips(grid_h = TRUE, grid_v = TRUE, legenda_pos = "right")

salvar_figura("fig_11_dispersao_ips_desmatamento_en", largura = 10, altura = 6.5)

# FIG 12 EN
fig12_en <- violencia_mulher_uf |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = violencia, y = fct_reorder(state, violencia),
             color = state, group = state)) +
  geom_line(color = CORES$cinza2, linewidth = 0.5) +
  geom_point(aes(shape = ano), size = 3) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_shape_manual(values = c(16, 17, 15, 18), name = "Year") +
  labs(title    = "Violence against women by state",
       subtitle = "Cases per 100,000 women — 2014–2023",
       x = "Cases per 100,000 women", y = NULL,
       caption  = caption_en()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_12_violencia_mulher_estado_en", largura = 10, altura = 6)

# FIG 13 EN
fig13_en <- trab_infantil_uf |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = trab_infantil, y = fct_reorder(state, trab_infantil),
             color = state, group = state)) +
  geom_line(color = CORES$cinza2, linewidth = 0.5) +
  geom_point(aes(shape = ano), size = 3) +
  scale_color_manual(values = PALETA_UF, guide = "none") +
  scale_shape_manual(values = c(16, 17, 15, 18), name = "Year") +
  labs(title    = "Child labour by state",
       subtitle = "Families with at least one child working per 1,000 families — 2014–2023",
       x = "Per 1,000 families", y = NULL,
       caption  = caption_en()) +
  tema_ips(grid_v = TRUE, grid_h = FALSE, legenda_pos = "top")

salvar_figura("fig_13_trabalho_infantil_estado_en", largura = 10, altura = 6)

# FIG 14 EN — Synthesis panel
painel_en <- fig01_en + fig06_en +
  plot_annotation(
    title    = "IPS Amazônia — Evolution and regional change",
    subtitle = "Legal Amazon, 2014–2023",
    caption  = caption_en(),
    theme    = tema_ips()
  )

ggsave(file.path(PATH$figures, "fig_14_painel_sintetico_en.png"),
       painel_en, width = 18, height = 7, dpi = 300, bg = "white")

cat("Figuras salvas em outputs/figures/:\n")
list.files(PATH$figures, pattern = "\\.png$") |>
  sort() |>
  purrr::walk(\(f) cat(glue::glue("  {f}\n")))