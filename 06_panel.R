source(here::here("00_config.R"))
library(dplyr)
library(tidyr)
library(plm)
library(broom)
library(gt)
library(gtExtras)

ips <- readRDS(file.path(PATH$processed, "ips_completa.rds"))

# Prepara base para o painel
# Remove variável duplicada de CO2 que o pacote gerou
base_painel <- ips |>
  select(
    municipality_code, ano, state,
    # Dependente
    ips_amazon,
    # Saneamento
    adaquate_sewage_percent_population,
    # Saúde
    infant_mortality_until_5_years_deaths_1_000_live_births,
    # Segurança
    homicides_deaths_100_000_people,
    # Educação
    elementary_education_quality_ideb_0_to_10_scale,
    # Comunicação
    broadband_internet_acesses_per_100_houses,
    # Ambiente
    recent_deforestation_percent_municipality_area,
    # Vulnerabilidade
    child_labor_number_families_with_at_least_one_kid_working_per_1_000_families,
    # Gênero
    violence_against_women_per_100_000_women,
    # Direitos e participação
    partisan_diversity_percent_of_councilman_from_different_parties,
    # Habitação
    habitation_with_adequate_floor_percent
  ) |>
  # Remove observações com NA em qualquer variável do modelo
  tidyr::drop_na()

# Declara o painel
painel <- plm::pdata.frame(
  base_painel,
  index = c("municipality_code", "ano")
)

cat("Estrutura do painel:\n")
cat(glue::glue("  municípios: {pdim(painel)$nT$n}\n"))
cat(glue::glue("  períodos: {pdim(painel)$nT$T}\n"))
cat(glue::glue("  observações: {pdim(painel)$nT$N}\n"))
cat(glue::glue("  balanceado: {pdim(painel)$balanced}\n\n"))

# Fórmula do modelo
# Dependente: IPS Amazônia (0–100)
# Explicativas: 10 indicadores primários cobrindo todas as dimensões do IPS
formula_modelo <- ips_amazon ~
  adaquate_sewage_percent_population +
  infant_mortality_until_5_years_deaths_1_000_live_births +
  homicides_deaths_100_000_people +
  elementary_education_quality_ideb_0_to_10_scale +
  broadband_internet_acesses_per_100_houses +
  recent_deforestation_percent_municipality_area +
  child_labor_number_families_with_at_least_one_kid_working_per_1_000_families +
  violence_against_women_per_100_000_women +
  partisan_diversity_percent_of_councilman_from_different_parties +
  habitation_with_adequate_floor_percent

# -----------------------------------------------------------------------
# Estimação dos três modelos
# -----------------------------------------------------------------------

modelo_pooled <- plm(formula_modelo, data = painel, model = "pooling")
modelo_fe     <- plm(formula_modelo, data = painel, model = "within",
                     effect = "individual")
modelo_re     <- plm(formula_modelo, data = painel, model = "random",
                     effect = "individual")

# -----------------------------------------------------------------------
# Testes de especificação
# -----------------------------------------------------------------------

# Teste F: efeitos individuais são significativos?
teste_f <- plm::pFtest(modelo_fe, modelo_pooled)

# Teste de Hausman: FE vs RE
hausman <- plm::phtest(modelo_fe, modelo_re)

cat("Testes de especificação:\n\n")
cat("Teste F — Pooled vs Efeitos Fixos:\n")
cat(glue::glue("  H0: não há efeitos individuais significativos\n"))
cat(glue::glue("  F = {round(teste_f$statistic, 3)} | p = {round(teste_f$p.value, 4)}\n"))
cat(glue::glue("  → {if (teste_f$p.value < 0.05) 'Rejeita H0: efeitos individuais presentes — FE supera Pooled' else 'Não rejeita H0: Pooled adequado'}\n\n"))

cat("Teste de Hausman — Efeitos Fixos vs Efeitos Aleatórios:\n")
cat(glue::glue("  H0: efeitos individuais não correlacionados com explicativas (RE consistente)\n"))
cat(glue::glue("  χ² = {round(hausman$statistic, 3)} | p = {round(hausman$p.value, 4)}\n"))
cat(glue::glue("  → {if (hausman$p.value < 0.05) 'Rejeita H0: usar Efeitos Fixos' else 'Não rejeita H0: Efeitos Aleatórios preferível'}\n\n"))

# Modelo recomendado pelos testes
modelo_recomendado <- if (hausman$p.value < 0.05) "Efeitos Fixos" else "Efeitos Aleatórios"
cat(glue::glue("Modelo recomendado pelos testes: {modelo_recomendado}\n\n"))

# -----------------------------------------------------------------------
# Organiza coeficientes
# -----------------------------------------------------------------------

# Labels legíveis para os termos
LABELS_TERMOS_PT <- c(
  "(Intercept)"                                                                              = "Intercepto",
  "adaquate_sewage_percent_population"                                                       = "Esgoto adequado (%)",
  "infant_mortality_until_5_years_deaths_1_000_live_births"                                 = "Mortalidade infantil (por 1.000 NV)",
  "homicides_deaths_100_000_people"                                                          = "Homicídios (por 100 mil)",
  "elementary_education_quality_ideb_0_to_10_scale"                                         = "IDEB (0–10)",
  "broadband_internet_acesses_per_100_houses"                                                = "Internet banda larga (por 100 dom.)",
  "recent_deforestation_percent_municipality_area"                                           = "Desmatamento recente (%)",
  "child_labor_number_families_with_at_least_one_kid_working_per_1_000_families"             = "Trabalho infantil (por 1.000 fam.)",
  "violence_against_women_per_100_000_women"                                                 = "Violência contra mulheres (por 100 mil)",
  "partisan_diversity_percent_of_councilman_from_different_parties"                          = "Diversidade partidária (%)",
  "habitation_with_adequate_floor_percent"                                                   = "Piso adequado (%)"
)

LABELS_TERMOS_EN <- c(
  "(Intercept)"                                                                              = "Intercept",
  "adaquate_sewage_percent_population"                                                       = "Adequate sewage (%)",
  "infant_mortality_until_5_years_deaths_1_000_live_births"                                 = "Infant mortality (per 1,000 LB)",
  "homicides_deaths_100_000_people"                                                          = "Homicides (per 100,000)",
  "elementary_education_quality_ideb_0_to_10_scale"                                         = "IDEB score (0–10)",
  "broadband_internet_acesses_per_100_houses"                                                = "Broadband internet (per 100 HH)",
  "recent_deforestation_percent_municipality_area"                                           = "Recent deforestation (%)",
  "child_labor_number_families_with_at_least_one_kid_working_per_1_000_families"             = "Child labour (per 1,000 fam.)",
  "violence_against_women_per_100_000_women"                                                 = "Violence against women (per 100,000)",
  "partisan_diversity_percent_of_councilman_from_different_parties"                          = "Partisan diversity (%)",
  "habitation_with_adequate_floor_percent"                                                   = "Adequate floor (%)"
)

extrair_coef <- function(modelo, nome_pt, nome_en, labels_pt, labels_en) {
  df <- broom::tidy(modelo) |>
    mutate(
      conf.low  = estimate - 1.96 * std.error,
      conf.high = estimate + 1.96 * std.error,
      sig = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        p.value < 0.1   ~ ".",
        TRUE            ~ ""
      ),
      modelo_pt = nome_pt,
      modelo_en = nome_en,
      term_pt   = dplyr::coalesce(labels_pt[term], term),
      term_en   = dplyr::coalesce(labels_en[term], term)
    )
  df
}

coef_pooled <- extrair_coef(modelo_pooled, "Pooled OLS",
                            "Pooled OLS",
                            LABELS_TERMOS_PT, LABELS_TERMOS_EN)
coef_fe     <- extrair_coef(modelo_fe, "Efeitos Fixos",
                            "Fixed Effects",
                            LABELS_TERMOS_PT, LABELS_TERMOS_EN)
coef_re     <- extrair_coef(modelo_re, "Efeitos Aleatórios",
                            "Random Effects",
                            LABELS_TERMOS_PT, LABELS_TERMOS_EN)

coef_todos <- bind_rows(coef_pooled, coef_fe, coef_re)

# Métricas de ajuste
r2 <- tibble(
  modelo   = c("Pooled OLS", "Efeitos Fixos", "Efeitos Aleatórios"),
  r2       = c(
    summary(modelo_pooled)$r.squared["rsq"],
    summary(modelo_fe)$r.squared["rsq"],
    summary(modelo_re)$r.squared["rsq"]
  ),
  r2_adj   = c(
    summary(modelo_pooled)$r.squared["adjrsq"],
    summary(modelo_fe)$r.squared["adjrsq"],
    summary(modelo_re)$r.squared["adjrsq"]
  )
)

cat("R² por modelo:\n")
print(r2)
cat("\n")

# Salva resultados
saveRDS(
  list(
    pooled    = modelo_pooled,
    fe        = modelo_fe,
    re        = modelo_re,
    hausman   = hausman,
    teste_f   = teste_f,
    coef_df   = coef_todos,
    r2        = r2,
    modelo_recomendado = modelo_recomendado
  ),
  file.path(PATH$processed, "painel_resultados.rds")
)

# -----------------------------------------------------------------------
# Tema gt
# -----------------------------------------------------------------------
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
         vwidth = 900, vheight = 700, zoom = 2)
}

# -----------------------------------------------------------------------
# Nota de rodapé com testes
# -----------------------------------------------------------------------
nota_testes_pt <- glue::glue(
  "Teste F (Pooled vs FE): F = {round(teste_f$statistic, 3)}, ",
  "p = {round(teste_f$p.value, 4)} | ",
  "Teste de Hausman (FE vs RE): χ² = {round(hausman$statistic, 3)}, ",
  "p = {round(hausman$p.value, 4)} | ",
  "Modelo recomendado: {modelo_recomendado}"
)

nota_testes_en <- glue::glue(
  "F-test (Pooled vs FE): F = {round(teste_f$statistic, 3)}, ",
  "p = {round(teste_f$p.value, 4)} | ",
  "Hausman test (FE vs RE): χ² = {round(hausman$statistic, 3)}, ",
  "p = {round(hausman$p.value, 4)} | ",
  "Recommended model: {modelo_recomendado}"
)

# -----------------------------------------------------------------------
## PT
# -----------------------------------------------------------------------

tab_painel_pt <- coef_todos |>
  select(modelo_pt, term_pt, estimate, std.error,
         conf.low, conf.high, p.value, sig) |>
  gt(groupname_col = "modelo_pt") |>
  tab_header(
    title    = "Determinantes do IPS Amazônia — modelos de dados em painel",
    subtitle = "Variável dependente: IPS Amazônia (0–100) | 772 municípios | 2014, 2018, 2021 e 2023"
  ) |>
  cols_label(
    term_pt   = "Covariada",
    estimate  = "Coeficiente",
    std.error = "Erro padrão",
    conf.low  = "IC 2,5%",
    conf.high = "IC 97,5%",
    p.value   = "p-valor",
    sig       = ""
  ) |>
  fmt_number(
    columns  = c(estimate, std.error, conf.low, conf.high),
    decimals = 3
  ) |>
  fmt_number(columns = p.value, decimals = 4) |>
  tab_style(
    style     = cell_text(color = "#2E7D32", weight = "bold"),
    locations = cells_body(columns = estimate, rows = estimate > 0)
  ) |>
  tab_style(
    style     = cell_text(color = "#B71C1C", weight = "bold"),
    locations = cells_body(columns = estimate, rows = estimate < 0)
  ) |>
  tab_style(
    style     = cell_fill(color = "#F7F7F5"),
    locations = cells_row_groups()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold", size = px(12)),
    locations = cells_row_groups()
  ) |>
  tab_footnote(
    footnote  = nota_testes_pt,
    locations = cells_title(groups = "subtitle")
  ) |>
  tab_footnote(
    footnote  = "*** p<0,001 | ** p<0,01 | * p<0,05 | . p<0,1",
    locations = cells_column_labels(columns = sig)
  ) |>
  tab_source_note(source_note = caption_ips()) |>
  cols_align(align = "center", columns = -term_pt) |>
  tema_gt()

salvar_gt(tab_painel_pt, "tab_07_modelos_painel_pt")

# -----------------------------------------------------------------------
## EN
# -----------------------------------------------------------------------

tab_painel_en <- coef_todos |>
  select(modelo_en, term_en, estimate, std.error,
         conf.low, conf.high, p.value, sig) |>
  gt(groupname_col = "modelo_en") |>
  tab_header(
    title    = "Determinants of IPS Amazônia — panel data models",
    subtitle = "Dependent variable: IPS Amazônia (0–100) | 772 municipalities | 2014, 2018, 2021 and 2023"
  ) |>
  cols_label(
    term_en   = "Covariate",
    estimate  = "Coefficient",
    std.error = "Std. error",
    conf.low  = "CI 2.5%",
    conf.high = "CI 97.5%",
    p.value   = "p-value",
    sig       = ""
  ) |>
  fmt_number(
    columns  = c(estimate, std.error, conf.low, conf.high),
    decimals = 3
  ) |>
  fmt_number(columns = p.value, decimals = 4) |>
  tab_style(
    style     = cell_text(color = "#2E7D32", weight = "bold"),
    locations = cells_body(columns = estimate, rows = estimate > 0)
  ) |>
  tab_style(
    style     = cell_text(color = "#B71C1C", weight = "bold"),
    locations = cells_body(columns = estimate, rows = estimate < 0)
  ) |>
  tab_style(
    style     = cell_fill(color = "#F7F7F5"),
    locations = cells_row_groups()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold", size = px(12)),
    locations = cells_row_groups()
  ) |>
  tab_footnote(
    footnote  = nota_testes_en,
    locations = cells_title(groups = "subtitle")
  ) |>
  tab_footnote(
    footnote  = "*** p<0.001 | ** p<0.01 | * p<0.05 | . p<0.1",
    locations = cells_column_labels(columns = sig)
  ) |>
  tab_source_note(
    source_note = glue::glue(
      "Source: IPS Amazônia / DataZoom — PUC-Rio (2014, 2018, 2021 and 2023)."
    )
  ) |>
  cols_align(align = "center", columns = -term_en) |>
  tema_gt()

salvar_gt(tab_painel_en, "tab_07_modelos_painel_en")

cat("Tabelas de painel salvas:\n")
list.files(PATH$tables, pattern = "tab_07.*\\.png$") |>
  sort() |>
  purrr::walk(\(f) cat(glue::glue("  {f}\n")))
