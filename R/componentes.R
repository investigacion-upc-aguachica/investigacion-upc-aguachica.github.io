# Piezas con las que se arman las páginas de cada grupo. Cada función escribe HTML.
suppressPackageStartupMessages(library(jsonlite))
RAIZ <- Sys.getenv("QUARTO_PROJECT_DIR", unset = if (dir.exists("datos")) "." else "..")
leer <- function(...) read.csv(file.path(RAIZ, ...), colClasses = "character", encoding = "UTF-8", na.strings = NULL)
esc <- function(x) gsub("\"", "&quot;", gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
num <- function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE)
html <- function(...) cat("\n```{=html}\n", ..., "\n```\n", sep = "")
MESES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
fecha_larga <- function(f) { f <- as.Date(f); sprintf("%d de %s de %s", as.integer(format(f, "%d")), MESES[as.integer(format(f, "%m"))], format(f, "%Y")) }
oracion <- function(x) {                      # solo cambia los textos escritos todo en mayúscula
  k <- x == toupper(x); y <- tolower(x)
  ifelse(k, paste0(toupper(substr(y, 1, 1)), substring(y, 2)), x)
}
TIPOS_ORDEN <- c("Artículos científicos", "Otros artículos", "Libros", "Capítulos de libro", "Otras publicaciones", "Tecnología e innovación",
                 "Consultorías e informes", "Apropiación social", "Eventos científicos", "Formación")

# Productos listos para mostrar: separa los artículos y une los repetidos aprobados en
# contenido/<id>/repetidos.csv (solo las filas con unir = si). Los datos originales no se tocan.
clave_t <- function(x) gsub("[^A-Z0-9]", "", toupper(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x)))
# Eventos: un mismo encuentro registrado con varios nombres queda una vez. contenido/<id>/eventos.csv
# trae, por evento, el año y el patrón que reconoce sus nombres (sin tildes ni signos, en mayúscula).
unir_eventos <- function(p, id) {
  f <- file.path(RAIZ, "contenido", id, "eventos.csv")
  if (!file.exists(f)) return(p)
  e <- leer("contenido", id, "eventos.csv"); e <- e[e$unir == "si", ]
  n <- toupper(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", p$titulo))
  n <- trimws(gsub("[^A-Z0-9]+", " ", n))
  de <- rep(NA_integer_, nrow(p))
  for (i in seq_len(nrow(e))) de[is.na(de) & p$tipo == "Eventos científicos" & p$anio == e$anio[i] & grepl(e$patron[i], n, perl = TRUE)] <- i
  k <- !is.na(de)
  p$titulo[k] <- e$evento[de[k]]; p$medio[k] <- e$lugar[de[k]]
  p[!(k & duplicated(paste(k, p$anio, p$titulo))), ]
}
productos <- function(id) {
  p <- leer("datos", id, "productos.csv")
  if (file.exists(file.path(RAIZ, "contenido", id, "repetidos.csv"))) {
    r <- leer("contenido", id, "repetidos.csv"); r <- r[r$unir == "si", ]
    # el texto exacto manda: hay pares que solo difieren en tildes o mayúsculas
    buscar <- function(t, titulo, a) which(p$tipo == t & p$titulo == titulo & p$anio == a)
    quitar <- integer(); mostrar <- list()
    for (i in seq_len(nrow(r))) {
      a <- buscar(r$tipo[i], r$conservar[i], r$anio_conservar[i]); b <- buscar(r$tipo[i], r$repetido[i], r$anio_repetido[i])
      if (length(a) != 1 || length(b) != 1) next          # alguno ya se corrigió en el GrupLAC
      na <- strsplit(p$autores[a], ", ", fixed = TRUE)[[1]]; nb <- strsplit(p$autores[b], ", ", fixed = TRUE)[[1]]
      if (length(nb) > length(na)) { x <- na; na <- nb; nb <- x }     # manda el orden de la lista más completa
      nuevos <- nb[!vapply(nb, function(n) any(adist(clave_t(n), clave_t(na)) <= 2), logical(1))]
      p$autores[a] <- paste(c(na, nuevos), collapse = ", ")
      if (r$titulo_mostrar[i] != "") mostrar[[as.character(a)]] <- r$titulo_mostrar[i]
      if (p$doi[a] == "") p$doi[a] <- p$doi[b]
      quitar <- c(quitar, b)
    }
    for (k in names(mostrar)) p$titulo[as.integer(k)] <- mostrar[[k]]
    if (length(quitar)) p <- p[-quitar, ]
  }
  p <- unir_eventos(p, id)
  solas <- lengths(regmatches(p$titulo, gregexpr("\"", p$titulo))) == 1        # comilla suelta al inicio o al final
  p$titulo[solas] <- trimws(gsub("^\"|\"[.,]*$", "", p$titulo[solas]))
  p$tipo[p$tipo == "Artículos"] <- ifelse(p$seccion[p$tipo == "Artículos"] == "Otros artículos publicados", "Otros artículos", "Artículos científicos")
  p
}
grupo_datos <- function(id) {
  g <- leer("grupos.csv"); d <- leer("datos", id, "grupo.csv")
  c(as.list(g[g$id == id, ]), as.list(d))
}
cubos <- function() {                          # trama isométrica, a partir del cubo del logo de la UPC
  w <- 52; h <- 30; s <- ""
  for (f in 0:6) for (k in 0:6) {
    x <- k * 2 * w + (f %% 2) * w; y <- f * 3 * h
    s <- paste0(s, sprintf('<path class="c1" d="M%d %dl%d %dl%d %dl%d %dz"/><path class="c2" d="M%d %dl%d %dv%dl%d %dz"/><path class="c3" d="M%d %dl%d %dv%dl%d %dz"/>',
      x, y, w, h, -w, h, -w, -h,  x - w, y + h, w, h, 2 * h, -w, -h,  x + w, y + h, -w, h, 2 * h, w, -h))
  }
  paste0('<svg class="cubos" viewBox="0 0 624 560" preserveAspectRatio="xMaxYMid slice" aria-hidden="true">', s, "</svg>")
}
nav_grupo <- function(id, actual) {
  p <- c("index" = "El grupo", "integrantes" = "Integrantes", "produccion" = "Producción", "proyectos" = "Proyectos y semilleros")
  paste0('<nav class="nav-grupo" aria-label="Secciones del grupo">',
         paste0('<a href="', names(p), '.html"', ifelse(names(p) == actual, ' aria-current="page"', ""), ">", p, "</a>", collapse = ""), "</nav>")
}
encabezado <- function(id, actual, titulo = NULL, texto = NULL) {
  g <- grupo_datos(id)
  if (actual == "index") {
    html('<header class="portada">', cubos(), '<div class="ancho"><p class="titulo" role="heading" aria-level="1">', esc(g$sigla), '</p><p class="lema">', esc(g$nombre),
         '</p><p class="ficha">Categoría <strong>', esc(g$categoria), '</strong> en Minciencias. Líder: ', esc(g$lider), '.</p></div></header>', nav_grupo(id, actual))
  } else html('<header class="portada corta">', cubos(), '<div class="ancho"><p class="sigla">', esc(g$sigla), '</p><p class="titulo" role="heading" aria-level="1">', esc(titulo), '</p>',
              if (!is.null(texto)) paste0('<p class="lema">', esc(texto), "</p>"), '</div></header>', nav_grupo(id, actual))
}
cifras <- function(id) {
  p <- productos(id); i <- leer("datos", id, "integrantes.csv")
  y <- leer("datos", id, "proyectos.csv"); d <- grupo_datos(id)
  n <- c(nrow(i), sum(p$tipo == "Artículos científicos"), sum(p$tipo %in% c("Libros", "Capítulos de libro")), nrow(y))
  e <- c("integrantes actuales", "artículos científicos", "libros y capítulos de libro", "proyectos registrados")
  a <- c("integrantes.html", "produccion.html?tipo=Art%C3%ADculos%20cient%C3%ADficos", "produccion.html?tipo=Cap%C3%ADtulos%20de%20libro", "proyectos.html")
  a[3] <- "produccion.html"
  html('<ul class="cifras">', paste0('<li><a href="', a, '"><strong>', num(n), "</strong><span>", e, "</span></a></li>", collapse = ""), "</ul>")
}
lineas <- function(id) html('<ul class="lineas">', paste0("<li>", esc(oracion(leer("datos", id, "lineas.csv")$linea)), "</li>", collapse = ""), "</ul>")

fila_producto <- function(p) {
  paste0('<li><span class="anio">', ifelse(p$anio == "", "s. f.", p$anio), '</span><div><p class="tit">', esc(p$titulo), '</p><p class="meta">',
         esc(p$tipo), ifelse(p$medio == "", "", paste0(" · ", esc(p$medio))), '</p>',
         ifelse(p$autores == "", "", paste0('<p class="aut">', esc(p$autores), "</p>")),
         ifelse(p$doi == "", "", paste0('<a class="doi" href="https://doi.org/', esc(p$doi), '">Ver publicación</a>')), "</div></li>", collapse = "")
}
recientes <- function(id, n = 5) {
  p <- productos(id); p <- p[p$tipo %in% c("Artículos científicos", "Libros", "Capítulos de libro"), ]
  html('<ul class="productos">', fila_producto(head(p[order(-as.integer(p$anio), p$tipo), ], n)), "</ul>")
}
contacto <- function(id) {
  g <- grupo_datos(id)
  m <- as.integer(sub(".*- *", "", g$formacion)); a <- sub(" .*", "", g$formacion)
  html('<dl class="contacto"><div><dt>Correo</dt><dd><a href="mailto:', esc(g$correo), '">', esc(g$correo), '</a></dd></div><div><dt>Líder</dt><dd>', esc(g$lider),
       '</dd></div><div><dt>Sede</dt><dd>Aguachica, Cesar</dd></div><div><dt>Creado en</dt><dd>', MESES[m], " de ", a,
       '</dd></div><div><dt>Página oficial</dt><dd><a href="https://scienti.minciencias.gov.co/gruplac/jsp/visualiza/visualizagr.jsp?nro=', g$nro, '">GrupLAC en Minciencias</a></dd></div></dl>')
}
fuente <- function(id) {
  g <- grupo_datos(id)
  html('<p class="fuente">Fuente: <a href="https://scienti.minciencias.gov.co/gruplac/jsp/visualiza/visualizagr.jsp?nro=', g$nro,
       '">GrupLAC de ', esc(g$sigla), '</a>, Minciencias. Es la información que registran los integrantes. Datos actualizados el ', fecha_larga(g$actualizado), ".</p>")
}
integrantes <- function(id) {
  i <- leer("datos", id, "integrantes.csv")
  html('<ul class="integrantes">', paste0('<li><a href="', esc(i$cvlac), '">', esc(i$nombre), "</a><span>",
       ifelse(i$lider == "si", "Líder del grupo, desde ", "Desde "), i$desde, "</span></li>", collapse = ""), "</ul>")
}
# Una gráfica pequeña de barras por tipo, todas con los mismos años
graficas <- function(id, anios = 10) {
  p <- productos(id); fin <- as.integer(format(as.Date(grupo_datos(id)$actualizado), "%Y")); a <- (fin - anios + 1):fin
  una <- function(t) {
    n <- vapply(a, function(y) sum(p$tipo == t & p$anio == y), 0L); M <- max(n, 1); W <- 300; H <- 96; paso <- W / anios; b <- paso - 6
    h <- n / M * (H - 18); x <- (seq_along(a) - 1) * paso + 3; r <- pmin(3, h)
    barra <- ifelse(n == 0, "", sprintf('<path class="b" d="M%.1f %dV%.1fq0 -%.1f %.1f -%.1fh%.1fq%.1f 0 %.1f %.1fV%dz"/>', x, H, H - h + r, r, r, r, b - 2 * r, r, r, r, H))
    k <- which.max(n)
    eti <- ifelse(seq_along(a) == k & n > 0, sprintf('<text class="v" x="%.1f" y="%.1f">%d</text>', x + b / 2, H - h - 5, n), "")
    zona <- sprintf('<g class="col" tabindex="0" role="img" aria-label="%d: %d" data-t="%d: %s"><rect x="%.1f" y="0" width="%.1f" height="%d"/>%s</g>', a, n, a, num(n), x - 3, paso, H, barra)
    paste0('<figure><figcaption><a href="?tipo=', utils::URLencode(t, reserved = TRUE), '#buscar" data-tipo="', t, '">', t, '</a><span>', num(sum(p$tipo == t)), ' en total</span></figcaption><svg viewBox="0 0 ', W, " ", H + 18, '" role="group" aria-label="', t, ' por año">',
           '<line x1="0" x2="', W, '" y1="', H, '" y2="', H, '"/>', paste0(zona, collapse = ""), paste0(eti, collapse = ""),
           '<text class="e" x="3" y="', H + 14, '">', a[1], '</text><text class="e fin" x="', W - 3, '" y="', H + 14, '">', fin, "</text></svg></figure>")
  }
  html('<div class="graficas">', paste0(vapply(intersect(TIPOS_ORDEN, p$tipo), una, ""), collapse = ""), '</div><p class="nota">Cada gráfica tiene su propia escala y rotula el año más alto. El último año aún puede crecer. Un evento cuenta una vez, aunque hayan participado varios integrantes.</p>')
}
buscador <- function(id) {
  p <- productos(id); an <- sort(unique(p$anio[p$anio != ""]), decreasing = TRUE); t <- intersect(TIPOS_ORDEN, p$tipo)
  html('<form class="filtros" id="buscar" role="search"><label>Buscar<input type="search" id="q" placeholder="Título, autor o revista" autocomplete="off"></label>',
       '<label>Tipo<select id="tipo"><option value="">Todos</option>', paste0("<option>", t, "</option>", collapse = ""), "</select></label>",
       '<label>Año<select id="anio"><option value="">Todos</option>', paste0("<option>", an, "</option>", collapse = ""), "</select></label></form>",
       '<p class="conteo" id="conteo" aria-live="polite"></p><ul class="productos" id="lista"></ul><button class="mas" id="mas" type="button">Mostrar más</button>',
       '<script type="application/json" id="datos">', gsub("</", "<\\/", toJSON(p[c("tipo", "titulo", "anio", "medio", "autores", "doi")]), fixed = TRUE), '</script><script src="../estilos/sitio.js" defer></script>')
}
proyectos <- function(id) {
  y <- leer("datos", id, "proyectos.csv")
  per <- ifelse(y$fin == "Actual", paste("Desde", y$inicio), ifelse(y$fin == "" | y$fin == y$inicio, y$inicio, paste0(y$inicio, "–", y$fin)))
  f <- paste0('<li><span class="anio">', y$inicio, '</span><div><p class="tit">', esc(y$titulo), '</p><p class="meta">', esc(y$clase), " · ", per, "</p></div></li>")
  n <- 12
  html('<ul class="productos">', paste0(head(f, n), collapse = ""), "</ul>",
       if (length(f) > n) paste0('<details class="resto"><summary>Ver los otros ', length(f) - n, ' proyectos</summary><ul class="productos">', paste0(f[-(1:n)], collapse = ""), "</ul></details>"))
}
semilleros <- function(id) {
  s <- leer("contenido", id, "semilleros.csv")
  html('<div class="semilleros">', paste0(vapply(split(s, s$programa), function(d)
    paste0("<section><h3>", esc(d$programa[1]), "</h3><ul>", paste0("<li>", esc(d$semillero), "</li>", collapse = ""), "</ul></section>"), ""), collapse = ""), "</div>")
}
redes <- function(id) {
  r <- leer("datos", id, "redes.csv")
  if (nrow(r)) html('<ul class="lineas">', paste0("<li>", esc(r$red), "</li>", collapse = ""), "</ul>")
}
portada_general <- function() {
  g <- leer("grupos.csv"); on <- g[g$activo == "si", ]; off <- g[g$activo != "si", ]
  html('<header class="portada">', cubos(), '<div class="ancho"><p class="titulo" role="heading" aria-level="1">Investigación en la UPC Aguachica</p><p class="lema">Los grupos de investigación de la Universidad Popular del Cesar, Seccional Aguachica: quiénes son, qué investigan y qué han publicado.</p></div></header>')
  html('<div class="grupos">', paste0(vapply(seq_len(nrow(on)), function(i) {
    d <- grupo_datos(on$id[i]); p <- productos(on$id[i])
    paste0('<a class="grupo" href="', on$id[i], '/index.html"><h2>', esc(on$sigla[i]), "</h2><p>", esc(on$nombre[i]), '</p><p class="ficha">Categoría ', d$categoria, " · ",
           nrow(leer("datos", on$id[i], "integrantes.csv")), " integrantes · ", num(sum(p$tipo == "Artículos científicos")), " artículos científicos</p></a>") }, ""), collapse = ""), "</div>")
  if (nrow(off)) html('<h2 class="prox">Próximamente</h2><ul class="proximos">', paste0("<li><strong>", esc(off$sigla), "</strong>", ifelse(off$nombre == off$sigla, "", paste0("<span>", esc(off$nombre), "</span>")), "</li>", collapse = ""), "</ul>")
}
