# Configuração global do projeto IPS Amazônia
# Execute este script antes de qualquer outro

library(here)
library(ggplot2)
library(showtext)
library(glue)
library(purrr)
library(tibble)

# Caminhos do projeto
PATH <- list(
  raw       = here("data", "raw"),
  processed = here("data", "processed"),
  figures   = here("outputs", "figures"),
  maps      = here("outputs", "maps"),
  tables    = here("outputs", "tables")
)

walk(PATH, \(p) dir.create(p, showWarnings = FALSE, recursive = TRUE))

# Anos disponíveis no IPS Amazônia
ANOS_IPS <- c(2014, 2018, 2021, 2023)

# Estados da Amazônia Legal
UF_AMAZONIA <- tibble(
  sigla = c("RO","AC","AM","RR","PA","AP","TO","MA","MT"),
  nome  = c("Rondônia","Acre","Amazonas","Roraima","Pará",
            "Amapá","Tocantins","Maranhão","Mato Grosso")
)

# Paleta semântica
CORES <- list(
  # Dimensões do IPS
  ips  = "#0D3B5C",
  nhb  = "#1B6CA8",
  fwb  = "#2E7D32",
  opp  = "#8B4513",
  
  # Estados
  ro = "#2E9FC6", ac = "#D4450C", am = "#1B6CA8", rr = "#8B6914",
  pa = "#2E7D32", ap = "#7B4F9E", to = "#C0392B", ma = "#E67E22",
  mt = "#4A7A35",
  
  # Escalas sequenciais
  seq_azul   = c("#E3F2FD","#90CAF9","#1976D2","#0D47A1","#0A2E6E"),
  seq_verde  = c("#EAF4E8","#A8D5A2","#4CAF50","#2E7D32","#1B5E20"),
  seq_alarme = c("#FFF8E1","#FFE082","#FFB300","#E65100","#B71C1C"),
  
  # Neutros
  cinza1   = "#F7F7F5",
  cinza2   = "#E0E0DC",
  cinza3   = "#9E9E9A",
  texto    = "#1A1A1A",
  subtexto = "#555550"
)

PALETA_UF <- c(
  "RO" = CORES$ro, "AC" = CORES$ac, "AM" = CORES$am,
  "RR" = CORES$rr, "PA" = CORES$pa, "AP" = CORES$ap,
  "TO" = CORES$to, "MA" = CORES$ma, "MT" = CORES$mt
)

PALETA_DIMENSOES <- c(
  "IPS Amazônia"               = CORES$ips,
  "Necessidades Humanas Básicas" = CORES$nhb,
  "Fundamentos do Bem-Estar"   = CORES$fwb,
  "Oportunidades"              = CORES$opp
)

# Tipografia
font_add_google("IBM Plex Sans",  family = "ibm")
font_add_google("IBM Plex Serif", family = "ibm_serif")
showtext_auto()
showtext_opts(dpi = 300)

FONTE_TITULO <- "ibm_serif"
FONTE_CORPO  <- "ibm"

# Tema ggplot2
tema_ips <- function(
    grid_h      = TRUE,
    grid_v      = FALSE,
    legenda_pos = "bottom",
    base_size   = 11
) {
  theme_minimal(base_size = base_size, base_family = FONTE_CORPO) +
    theme(
      plot.title = element_text(
        family = FONTE_TITULO, size = base_size + 6,
        color  = CORES$texto, margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        family = FONTE_CORPO, size = base_size + 1,
        color  = CORES$subtexto, margin = margin(b = 14)
      ),
      plot.caption = element_text(
        family = FONTE_CORPO, size = base_size - 2,
        color  = CORES$cinza3, hjust = 0,
        margin = margin(t = 10)
      ),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title  = element_text(
        family = FONTE_CORPO, size = base_size - 1, color = CORES$subtexto
      ),
      axis.text   = element_text(
        family = FONTE_CORPO, size = base_size - 1, color = CORES$subtexto
      ),
      axis.ticks  = element_blank(),
      axis.line   = element_blank(),
      panel.grid.major.y = if (grid_h) element_line(
        color = CORES$cinza2, linewidth = 0.3
      ) else element_blank(),
      panel.grid.major.x = if (grid_v) element_line(
        color = CORES$cinza2, linewidth = 0.3
      ) else element_blank(),
      panel.grid.minor   = element_blank(),
      plot.background    = element_rect(fill = "white", color = NA),
      panel.background   = element_rect(fill = "white", color = NA),
      legend.position    = legenda_pos,
      legend.title = element_text(
        family = FONTE_CORPO, size = base_size - 1, color = CORES$subtexto
      ),
      legend.text = element_text(
        family = FONTE_CORPO, size = base_size - 1, color = CORES$texto
      ),
      legend.key.size  = unit(0.85, "lines"),
      strip.text = element_text(
        family = FONTE_CORPO, size = base_size, color = CORES$texto
      ),
      strip.background = element_rect(fill = CORES$cinza1, color = NA),
      plot.margin      = margin(16, 20, 12, 16)
    )
}

theme_set(tema_ips())

# Caption padrão
caption_ips <- function(anos = "2014, 2018, 2021 e 2023") {
  glue("Fonte: IPS Amazônia / DataZoom — PUC-Rio ({anos}).")
}

# Salvar figura padronizada
salvar_figura <- function(nome, largura = 10, altura = 6.5,
                          dpi = 300, subdir = NULL) {
  destino <- if (!is.null(subdir)) file.path(PATH$figures, subdir) else PATH$figures
  dir.create(destino, showWarnings = FALSE, recursive = TRUE)
  ggsave(
    filename = file.path(destino, paste0(nome, ".png")),
    width = largura, height = altura, dpi = dpi, bg = "white"
  )
}

# Salvar mapa padronizado
salvar_mapa <- function(nome, largura = 10, altura = 10, dpi = 300) {
  ggsave(
    filename = file.path(PATH$maps, paste0(nome, ".png")),
    width = largura, height = altura, dpi = dpi, bg = "white"
  )
}