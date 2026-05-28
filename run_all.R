source(here::here("00_config.R"))

scripts <- c(
  "01_download.R",
  "02_process.R",
  "03_descriptive.R",
  "04_visualizations.R",
  "05_maps.R",
  "06_panel.R"
)

inicio <- Sys.time()

for (script in scripts) {
  cat(glue::glue("\n>>> {script}\n"))
  t0 <- Sys.time()
  source(here::here(script))
  t1 <- Sys.time()
  cat(glue::glue("    concluído em {round(difftime(t1, t0, units='mins'), 1)} min\n"))
}

fim <- Sys.time()
cat(glue::glue(
  "\nPipeline concluído em {round(difftime(fim, inicio, units='mins'), 1)} minutos\n"
))