# Antes de generar el sitio, crea una página por cada ficha publicada en contenido/<id>/fichas.csv.
# Las páginas (<id>/integrante/<slug>.qmd) se rehacen siempre: no se editan a mano.
source("R/componentes.R", encoding = "UTF-8")
g <- leer("grupos.csv"); g <- g[g$activo == "si", ]
for (id in g$id) {
  d <- file.path(id, "integrante"); unlink(d, recursive = TRUE)
  f <- fichas(id); if (!nrow(f)) next
  dir.create(d)
  for (i in seq_len(nrow(f))) {
    con <- file(file.path(d, paste0(f$slug[i], ".qmd")), open = "w", encoding = "UTF-8")
    writeLines(c("---", paste0("pagetitle: \"", f$nombre[i], "\""), "---", "", "```{r}", "#| output: asis",
                 "source(\"../../R/componentes.R\")", paste0("ficha(\"", id, "\", \"", f$cod_rh[i], "\")"), "```"), con)
    close(con)
  }
}
