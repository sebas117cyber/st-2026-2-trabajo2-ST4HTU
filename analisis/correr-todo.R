

# Cargar funciones de R/
archivos_R <- sort(list.files("R", pattern = "\\.R$", full.names = TRUE))
invisible(lapply(archivos_R, source, encoding = "UTF-8"))


quarto::quarto_render("informe/informe.qmd")