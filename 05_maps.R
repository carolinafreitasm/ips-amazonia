source(here::here("00_config.R"))
library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(geobr)
library(classInt)
library(patchwork)

ips    <- readRDS(file.path(PATH$processed, "ips_completa.rds"))
GRUPOS <- readRDS(file.path(PATH$processed, "grupos_variaveis.rds"))

# Geometria dos municípios da Amazônia Legal
municipios_geo <- geobr::read_municipality(year = 2020, showProgress = FALSE) |>
  mutate(
    code_muni  = as.character(code_muni),
    code_state = substr(code_muni, 1, 2)
  ) |>
  filter(code_state %in% c("11","12","13","14","15","16","17","21","51"))

ultimo_ano <- 2023

# Função construtora de mapa coroplético
mapa_coroplético <- function(dados, variavel, titulo, subtitulo,
                             legenda, palette_cores,
                             n_classes = 5, caption_txt) {
  vals <- pull(dados, {{ variavel }})
  breaks_jenks <- classIntervals(
    vals[!is.na(vals)], n = n_classes, style = "jenks"
  )$brks
  
  cores_interp <- grDevices::colorRampPalette(palette_cores)(n_classes + 1)
  
  ggplot(dados) +
    geom_sf(aes(fill = {{ variavel }}), color = "white", linewidth = 0.15) +
    scale_fill_stepsn(
      colours  = cores_interp,
      breaks   = breaks_jenks[-c(1, length(breaks_jenks))],
      na.value = CORES$cinza2,
      name     = legenda,
      labels   = scales::label_number(accuracy = 0.1),
      guide    = guide_colorsteps(
        barwidth       = unit(16, "lines"),
        barheight      = unit(0.55, "lines"),
        title.position = "top",
        title.hjust    = 0.5,
        label.hjust    = 0.5,
        even.steps     = TRUE,
        show.limits    = TRUE
      )
    ) +
    labs(title = titulo, subtitle = subtitulo, caption = caption_txt) +
    coord_sf(expand = FALSE) +
    tema_ips(grid_h = FALSE) +
    theme(
      axis.text        = element_blank(),
      axis.title       = element_blank(),
      panel.background = element_rect(fill = "#EDF1F5", color = NA),
      plot.background  = element_rect(fill = "white",   color = NA),
      legend.position  = "bottom"
    )
}

# -----------------------------------------------------------------------
# Prepara bases para os mapas
# -----------------------------------------------------------------------

ips_2023 <- ips |> filter(ano == ultimo_ano)

ips_geo_2023 <- municipios_geo |>
  left_join(ips_2023, by = c("code_muni" = "municipality_code"))

variacao_geo <- ips |>
  filter(ano %in% c(2014, 2023)) |>
  select(municipality_code, ano, ips_amazon) |>
  pivot_wider(names_from = ano, values_from = ips_amazon,
              names_prefix = "ips_") |>
  mutate(variacao = ips_2023 - ips_2014)

ips_geo_variacao <- municipios_geo |>
  left_join(variacao_geo, by = c("code_muni" = "municipality_code"))

caption_pt     <- caption_ips("2023")
caption_var_pt <- caption_ips("2014 e 2023")
caption_en     <- glue::glue("Source: IPS Amazônia / DataZoom — PUC-Rio (2023).")
caption_var_en <- glue::glue("Source: IPS Amazônia / DataZoom — PUC-Rio (2014 and 2023).")

# -----------------------------------------------------------------------
## PT
# -----------------------------------------------------------------------

# MAPA 01 PT — IPS geral
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = ips_amazon,
  titulo        = "IPS Amazônia por município",
  subtitulo     = "2023 — classes por quebras naturais (Jenks)",
  legenda       = "IPS Amazônia",
  palette_cores = c("#EFF5FB","#90CAF9","#1976D2","#0D47A1","#0A2E6E"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_01_ips_geral_2023_pt")

# MAPA 02 PT — Necessidades Humanas Básicas
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = basic_human_needs,
  titulo        = "Necessidades Humanas Básicas por município",
  subtitulo     = "2023 — classes por quebras naturais (Jenks)",
  legenda       = "Necessidades Humanas Básicas",
  palette_cores = c("#E3F2FD","#64B5F6","#1565C0","#0D3B5C","#071F30"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_02_nhb_2023_pt")

# MAPA 03 PT — Fundamentos do Bem-Estar
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = well_being_fundamentals,
  titulo        = "Fundamentos do Bem-Estar por município",
  subtitulo     = "2023 — classes por quebras naturais (Jenks)",
  legenda       = "Fundamentos do Bem-Estar",
  palette_cores = c("#E8F5E9","#81C784","#2E7D32","#1B5E20","#0A2E0D"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_03_fwb_2023_pt")

# MAPA 04 PT — Oportunidades
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = oportunities,
  titulo        = "Oportunidades por município",
  subtitulo     = "2023 — classes por quebras naturais (Jenks)",
  legenda       = "Oportunidades",
  palette_cores = c("#FFF8E1","#FFB300","#E65100","#8B2500","#4A1200"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_04_oportunidades_2023_pt")

# MAPA 05 PT — Variação 2014–2023
mapa_coroplético(
  dados         = ips_geo_variacao,
  variavel      = variacao,
  titulo        = "Variação do IPS Amazônia por município",
  subtitulo     = "Diferença entre 2014 e 2023 — classes por quebras naturais (Jenks)",
  legenda       = "Variação (pontos)",
  palette_cores = c("#B71C1C","#EF9A9A","#F5F5F5","#A5D6A7","#1B5E20"),
  caption_txt   = caption_var_pt
)
salvar_mapa("mapa_05_variacao_2014_2023_pt")

# MAPA 06 PT — Desmatamento recente
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = recent_deforestation_percent_municipality_area,
  titulo        = "Desmatamento recente por município",
  subtitulo     = "2023 — % da área municipal — classes por quebras naturais (Jenks)",
  legenda       = "Desmatamento recente (%)",
  palette_cores = c("#E8F5E9","#A5D6A7","#FFB300","#E65100","#B71C1C"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_06_desmatamento_2023_pt")

# MAPA 07 PT — Homicídios
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = homicides_deaths_100_000_people,
  titulo        = "Homicídios por município",
  subtitulo     = "2023 — óbitos por 100 mil habitantes — classes por quebras naturais (Jenks)",
  legenda       = "Homicídios (por 100 mil)",
  palette_cores = c("#FFF8E1","#FFCC80","#E65100","#B71C1C","#4A0A00"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_07_homicidios_2023_pt")

# MAPA 08 PT — IDEB
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = elementary_education_quality_ideb_0_to_10_scale,
  titulo        = "IDEB por município",
  subtitulo     = "2023 — escala 0 a 10 — classes por quebras naturais (Jenks)",
  legenda       = "IDEB (0–10)",
  palette_cores = c("#FFF8E1","#C8E6C9","#4CAF50","#2E7D32","#1B5E20"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_08_ideb_2023_pt")

# MAPA 09 PT — Esgoto adequado
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = adaquate_sewage_percent_population,
  titulo        = "Acesso a esgoto adequado por município",
  subtitulo     = "2023 — % da população — classes por quebras naturais (Jenks)",
  legenda       = "Esgoto adequado (%)",
  palette_cores = c("#FFF8E1","#90CAF9","#1976D2","#0D47A1","#0A2E6E"),
  caption_txt   = caption_pt
)
salvar_mapa("mapa_09_esgoto_2023_pt")

# PAINEL PT — 3 dimensões
painel_dimensoes_pt <- (
  mapa_coroplético(
    dados = ips_geo_2023, variavel = basic_human_needs,
    titulo = "Necessidades Humanas Básicas", subtitulo = "2023",
    legenda = "NHB", palette_cores = c("#E3F2FD","#64B5F6","#1565C0","#0D3B5C","#071F30"),
    caption_txt = caption_pt
  ) +
    mapa_coroplético(
      dados = ips_geo_2023, variavel = well_being_fundamentals,
      titulo = "Fundamentos do Bem-Estar", subtitulo = "2023",
      legenda = "FWB", palette_cores = c("#E8F5E9","#81C784","#2E7D32","#1B5E20","#0A2E0D"),
      caption_txt = caption_pt
    ) +
    mapa_coroplético(
      dados = ips_geo_2023, variavel = oportunities,
      titulo = "Oportunidades", subtitulo = "2023",
      legenda = "OPP", palette_cores = c("#FFF8E1","#FFB300","#E65100","#8B2500","#4A1200"),
      caption_txt = caption_pt
    )
) +
  plot_annotation(
    title    = "Dimensões do IPS Amazônia por município",
    subtitle = "2023 — Amazônia Legal",
    caption  = caption_pt,
    theme    = tema_ips()
  ) +
  plot_layout(ncol = 3)

ggsave(file.path(PATH$maps, "mapa_10_painel_dimensoes_pt.png"),
       painel_dimensoes_pt, width = 22, height = 8, dpi = 300, bg = "white")

# -----------------------------------------------------------------------
## EN
# -----------------------------------------------------------------------

# MAPA 01 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = ips_amazon,
  titulo        = "IPS Amazônia by municipality",
  subtitulo     = "2023 — Jenks natural breaks classification",
  legenda       = "IPS Amazônia",
  palette_cores = c("#EFF5FB","#90CAF9","#1976D2","#0D47A1","#0A2E6E"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_01_ips_geral_2023_en")

# MAPA 02 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = basic_human_needs,
  titulo        = "Basic Human Needs by municipality",
  subtitulo     = "2023 — Jenks natural breaks classification",
  legenda       = "Basic Human Needs",
  palette_cores = c("#E3F2FD","#64B5F6","#1565C0","#0D3B5C","#071F30"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_02_nhb_2023_en")

# MAPA 03 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = well_being_fundamentals,
  titulo        = "Wellbeing Foundations by municipality",
  subtitulo     = "2023 — Jenks natural breaks classification",
  legenda       = "Wellbeing Foundations",
  palette_cores = c("#E8F5E9","#81C784","#2E7D32","#1B5E20","#0A2E0D"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_03_fwb_2023_en")

# MAPA 04 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = oportunities,
  titulo        = "Opportunities by municipality",
  subtitulo     = "2023 — Jenks natural breaks classification",
  legenda       = "Opportunities",
  palette_cores = c("#FFF8E1","#FFB300","#E65100","#8B2500","#4A1200"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_04_oportunidades_2023_en")

# MAPA 05 EN
mapa_coroplético(
  dados         = ips_geo_variacao,
  variavel      = variacao,
  titulo        = "IPS Amazônia change by municipality",
  subtitulo     = "Difference between 2014 and 2023 — Jenks natural breaks",
  legenda       = "Change (points)",
  palette_cores = c("#B71C1C","#EF9A9A","#F5F5F5","#A5D6A7","#1B5E20"),
  caption_txt   = caption_var_en
)
salvar_mapa("mapa_05_variacao_2014_2023_en")

# MAPA 06 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = recent_deforestation_percent_municipality_area,
  titulo        = "Recent deforestation by municipality",
  subtitulo     = "2023 — % of municipal area — Jenks natural breaks",
  legenda       = "Recent deforestation (%)",
  palette_cores = c("#E8F5E9","#A5D6A7","#FFB300","#E65100","#B71C1C"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_06_desmatamento_2023_en")

# MAPA 07 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = homicides_deaths_100_000_people,
  titulo        = "Homicides by municipality",
  subtitulo     = "2023 — deaths per 100,000 inhabitants — Jenks natural breaks",
  legenda       = "Homicides (per 100,000)",
  palette_cores = c("#FFF8E1","#FFCC80","#E65100","#B71C1C","#4A0A00"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_07_homicidios_2023_en")

# MAPA 08 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = elementary_education_quality_ideb_0_to_10_scale,
  titulo        = "IDEB score by municipality",
  subtitulo     = "2023 — scale 0 to 10 — Jenks natural breaks",
  legenda       = "IDEB (0–10)",
  palette_cores = c("#FFF8E1","#C8E6C9","#4CAF50","#2E7D32","#1B5E20"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_08_ideb_2023_en")

# MAPA 09 EN
mapa_coroplético(
  dados         = ips_geo_2023,
  variavel      = adaquate_sewage_percent_population,
  titulo        = "Access to adequate sewage by municipality",
  subtitulo     = "2023 — % of population — Jenks natural breaks",
  legenda       = "Adequate sewage (%)",
  palette_cores = c("#FFF8E1","#90CAF9","#1976D2","#0D47A1","#0A2E6E"),
  caption_txt   = caption_en
)
salvar_mapa("mapa_09_esgoto_2023_en")

# PAINEL EN
painel_dimensoes_en <- (
  mapa_coroplético(
    dados = ips_geo_2023, variavel = basic_human_needs,
    titulo = "Basic Human Needs", subtitulo = "2023",
    legenda = "BHN", palette_cores = c("#E3F2FD","#64B5F6","#1565C0","#0D3B5C","#071F30"),
    caption_txt = caption_en
  ) +
    mapa_coroplético(
      dados = ips_geo_2023, variavel = well_being_fundamentals,
      titulo = "Wellbeing Foundations", subtitulo = "2023",
      legenda = "WBF", palette_cores = c("#E8F5E9","#81C784","#2E7D32","#1B5E20","#0A2E0D"),
      caption_txt = caption_en
    ) +
    mapa_coroplético(
      dados = ips_geo_2023, variavel = oportunities,
      titulo = "Opportunities", subtitulo = "2023",
      legenda = "OPP", palette_cores = c("#FFF8E1","#FFB300","#E65100","#8B2500","#4A1200"),
      caption_txt = caption_en
    )
) +
  plot_annotation(
    title    = "IPS Amazônia dimensions by municipality",
    subtitle = "2023 — Legal Amazon",
    caption  = caption_en,
    theme    = tema_ips()
  ) +
  plot_layout(ncol = 3)

ggsave(file.path(PATH$maps, "mapa_10_painel_dimensoes_en.png"),
       painel_dimensoes_en, width = 22, height = 8, dpi = 300, bg = "white")

cat("Mapas salvos em outputs/maps/:\n")
list.files(PATH$maps, pattern = "\\.png$") |>
  sort() |>
  purrr::walk(\(f) cat(glue::glue("  {f}\n")))