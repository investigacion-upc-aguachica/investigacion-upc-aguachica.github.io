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
# Eventos: un mismo encuentro registrado con varios nombres queda una vez. contenido/eventos.csv, común a todos los grupos,
# trae, por evento, el año y el patrón que reconoce sus nombres (sin tildes ni signos, en mayúscula).
cual_evento <- function(titulo, anio, e) {       # fila de eventos.csv que corresponde a cada título
  n <- toupper(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", titulo))
  n <- trimws(gsub("[^A-Z0-9]+", " ", n))
  de <- rep(NA_integer_, length(n))
  for (i in seq_len(nrow(e))) de[is.na(de) & anio == e$anio[i] & grepl(e$patron[i], n, perl = TRUE)] <- i
  de
}
unir_eventos <- function(p, id) {
  f <- file.path(RAIZ, "contenido", "eventos.csv")
  if (!file.exists(f)) return(p)
  e <- leer("contenido", "eventos.csv"); e <- e[e$unir == "si", ]
  de <- ifelse(p$tipo == "Eventos científicos", cual_evento(p$titulo, p$anio, e), NA)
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
  i <- leer("datos", id, "integrantes.csv")            # el nombre del líder, escrito como en la lista de integrantes
  if (any(i$lider == "si")) d$lider <- i$nombre[i$lider == "si"][1]
  d$correo[d$correo == "null"] <- ""                     # así lo muestra ScienTI cuando no hay correo
  c(as.list(g[g$id == id, ]), as.list(d))
}
categoria <- function(x, negrilla = TRUE) if (x == "") "Grupo registrado en Minciencias" else paste0("Categoría ", if (negrilla) "<strong>", esc(x), if (negrilla) "</strong> en Minciencias")
cubos <- function() {                          # trama isométrica, a partir del cubo del logo de la UPC
  w <- 52; h <- 30; s <- ""
  for (f in 0:6) for (k in 0:6) {
    x <- k * 2 * w + (f %% 2) * w; y <- f * 3 * h
    s <- paste0(s, sprintf('<path class="c1" d="M%d %dl%d %dl%d %dl%d %dz"/><path class="c2" d="M%d %dl%d %dv%dl%d %dz"/><path class="c3" d="M%d %dl%d %dv%dl%d %dz"/>',
      x, y, w, h, -w, h, -w, -h,  x - w, y + h, w, h, 2 * h, -w, -h,  x + w, y + h, -w, h, 2 * h, w, -h))
  }
  paste0('<svg class="cubos" viewBox="0 0 624 560" preserveAspectRatio="xMaxYMid slice" aria-hidden="true">', s, "</svg>")
}
# Imágenes de las portadas. Si falta el archivo, la página sale igual, sin la imagen.
logo_upc <- function(base) paste0('<div class="sede"><div class="hexagono"><img src="', base, 'imagenes/logo-upc.png" alt=""></div><p>Universidad Popular del Cesar<strong>Seccional Aguachica</strong></p></div>')
logo_grupo <- function(id, sigla, base) {
  f <- file.path("imagenes", "logos", paste0(id, ".png"))
  if (file.exists(file.path(RAIZ, f))) paste0('<img src="', base, f, '" alt="Logo de ', esc(sigla), '">') else ""
}
foto <- function(id, slug, nombre, base) {
  f <- file.path("imagenes", "fotos", id, paste0(slug, c(".jpg", ".jpeg", ".png", ".webp"))); f <- f[file.exists(file.path(RAIZ, f))]
  if (length(f)) paste0('<img class="foto" src="', base, f[1], '" alt="Foto de ', esc(nombre), '">') else ""
}
nav_grupo <- function(id, actual, base = "") {
  p <- c("index" = "El grupo", "integrantes" = "Integrantes", "produccion" = "Producción", "proyectos" = "Proyectos y semilleros")
  paste0('<nav class="nav-grupo" aria-label="Secciones del grupo">',
         paste0('<a href="', base, names(p), '.html"', ifelse(names(p) == actual, ' aria-current="page"', ""), ">", p, "</a>", collapse = ""), "</nav>")
}
portada <- function(clase, izq, texto, der) html('<header class="portada amplia ', clase, '">', cubos(), '<div class="marco">', izq, '<div class="texto">', texto, "</div>", der, "</div></header>")
circulo <- function(id, sigla, base, enlace = NULL) {   # logo del grupo dentro de un círculo blanco
  l <- logo_grupo(id, sigla, base); if (!nzchar(l)) l <- paste0("<b>", esc(sigla), "</b>")      # mientras llega el logo, la sigla
  if (is.null(enlace)) paste0('<div class="logo-grupo">', l, "</div>") else paste0('<a class="logo-grupo" href="', enlace, '">', l, "</a>")
}
encabezado <- function(id, actual, titulo = NULL, texto = NULL) {
  g <- grupo_datos(id); t1 <- '<p class="titulo" role="heading" aria-level="1">'
  if (actual == "index") {
    portada("", logo_upc("../"), paste0(t1, esc(g$sigla), '</p>', if (g$nombre != g$sigla) paste0('<p class="lema">', esc(g$nombre), '</p>'), '<p class="ficha">', categoria(g$categoria),
            '<span>Líder: ', esc(g$lider), "</span></p>"), circulo(id, g$sigla, "../"))
  } else portada("corta", logo_upc("../"), paste0('<p class="sigla">', esc(g$sigla), "</p>", t1, esc(titulo), "</p>", if (!is.null(texto)) paste0('<p class="lema">', esc(texto), "</p>")),
                 circulo(id, g$sigla, "../", "index.html"))
  html(nav_grupo(id, actual))
}
cifras <- function(id) {
  p <- productos(id); i <- leer("datos", id, "integrantes.csv")
  y <- leer("datos", id, "proyectos.csv"); d <- grupo_datos(id)
  n <- c(nrow(i), sum(p$tipo == "Artículos científicos"), sum(p$tipo %in% c("Libros", "Capítulos de libro")), nrow(y))
  e <- c("integrantes actuales", "artículos científicos", "libros y capítulos de libro", "proyectos registrados")
  e[n == 1] <- c("integrante actual", "artículo científico", "libro o capítulo de libro", "proyecto registrado")[n == 1]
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
  html('<dl class="contacto">', if (g$correo != "") paste0('<div><dt>Correo</dt><dd><a href="mailto:', esc(g$correo), '">', esc(g$correo), '</a></dd></div>'), '<div><dt>Líder</dt><dd>', esc(g$lider),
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
  f <- fichas(id); k <- match(sub(".*cod_rh=", "", i$cvlac), f$cod_rh)
  i$nombre[!is.na(k)] <- f$nombre[k[!is.na(k)]]
  i$cvlac[!is.na(k)] <- paste0("integrante/", f$slug[k[!is.na(k)]], ".html")
  html('<ul class="integrantes">', paste0('<li><a href="', esc(i$cvlac), '">', esc(i$nombre), "</a><span>",
       ifelse(i$lider == "si", "Líder del grupo, desde ", "Desde "), i$desde, "</span></li>", collapse = ""), "</ul>")
}
# Una gráfica pequeña de barras por tipo, todas con los mismos años
# Color de cada barra según su cantidad: del amarillo al verde oscuro de la paleta de la UPC
tono <- function(t) rgb(colorRamp(c("#FAF800", "#8CCE6B", "#42A542", "#107B42"))(t), maxColorValue = 255)
graficas <- function(id, anios = 10) {
  p <- productos(id); fin <- as.integer(format(as.Date(grupo_datos(id)$actualizado), "%Y")); a <- (fin - anios + 1):fin
  una <- function(t) {
    n <- vapply(a, function(y) sum(p$tipo == t & p$anio == y), 0L); M <- max(n, 1); W <- 300; H <- 96; paso <- W / anios; b <- paso - 6
    h <- n / M * (H - 18); x <- (seq_along(a) - 1) * paso + 3; r <- pmin(3, h)
    barra <- ifelse(n == 0, "", sprintf('<path class="b" fill="%s" d="M%.1f %dV%.1fq0 -%.1f %.1f -%.1fh%.1fq%.1f 0 %.1f %.1fV%dz"/>', tono(n / M), x, H, H - h + r, r, r, r, b - 2 * r, r, r, r, H))
    k <- which.max(n)
    eti <- ifelse(seq_along(a) == k & n > 0, sprintf('<text class="v" x="%.1f" y="%.1f">%d</text>', x + b / 2, H - h - 5, n), "")
    zona <- sprintf('<g class="col" tabindex="0" role="img" aria-label="%d: %d" data-t="%d: %s"><rect x="%.1f" y="0" width="%.1f" height="%d"/>%s</g>', a, n, a, num(n), x - 3, paso, H, barra)
    paste0('<figure><figcaption><a href="?tipo=', utils::URLencode(t, reserved = TRUE), '#buscar" data-tipo="', t, '">', t, '</a><span>', num(sum(p$tipo == t)), ' en total</span></figcaption><svg viewBox="0 0 ', W, " ", H + 18, '" role="group" aria-label="', t, ' por año">',
           '<line x1="0" x2="', W, '" y1="', H, '" y2="', H, '"/>', paste0(zona, collapse = ""), paste0(eti, collapse = ""),
           '<text class="e" x="3" y="', H + 14, '">', a[1], '</text><text class="e fin" x="', W - 3, '" y="', H + 14, '">', fin, "</text></svg></figure>")
  }
  html('<div class="graficas">', paste0(vapply(intersect(TIPOS_ORDEN, p$tipo), una, ""), collapse = ""), '</div><p class="nota">Cada gráfica tiene su propia escala: entre más verde la barra, mayor la producción de ese año, y el número marca el año más alto. El último año aún puede crecer. Un evento cuenta una vez, aunque hayan participado varios integrantes.</p>')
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
  if (!nrow(s)) return(html('<p class="nota">El grupo no aparece con semilleros en el aval institucional de 2025.</p>'))
  html('<div class="semilleros">', paste0(vapply(split(s, s$programa), function(d)
    paste0("<section><h3>", esc(d$programa[1]), "</h3><ul>", paste0("<li>", esc(d$semillero), "</li>", collapse = ""), "</ul></section>"), ""), collapse = ""), "</div>")
}
redes <- function(id) {
  r <- leer("datos", id, "redes.csv")
  if (nrow(r)) html('<ul class="lineas">', paste0("<li>", esc(r$red), "</li>", collapse = ""), "</ul>") else html('<p class="nota">El grupo no registra redes en su GrupLAC.</p>')
}
portada_general <- function() {
  g <- leer("grupos.csv"); on <- g[g$activo == "si", ]; off <- g[g$activo != "si", ]
  l <- mapply(logo_grupo, g$id, g$sigla, ""); l <- ifelse(!nzchar(l) & g$activo == "si", paste0("<b>", esc(g$sigla), "</b>"), l); k <- nzchar(l)
  l <- ifelse(g$activo == "si", paste0('<a href="', g$id, '/index.html">', l, "</a>"), paste0("<span>", l, "</span>"))[k]
  portada("", logo_upc(""), '<p class="titulo" role="heading" aria-level="1">Investigación <br>UPC&nbsp;Aguachica</p>', paste0('<div class="logos">', paste0(l, collapse = ""), "</div>"))
  html('<div class="grupos">', paste0(vapply(seq_len(nrow(on)), function(i) {
    d <- grupo_datos(on$id[i]); p <- productos(on$id[i])
    paste0('<a class="grupo" href="', on$id[i], '/index.html"><h2>', esc(on$sigla[i]), "</h2>", if (on$nombre[i] != on$sigla[i]) paste0("<p>", esc(on$nombre[i]), "</p>"), '<p class="ficha">', categoria(d$categoria, FALSE), " · ",
           nrow(leer("datos", on$id[i], "integrantes.csv")), " integrantes · ", num(sum(p$tipo == "Artículos científicos")), " artículos científicos</p></a>") }, ""), collapse = ""), "</div>")
  if (nrow(off)) html('<h2 id="proximamente">Próximamente</h2><ul class="proximos">', paste0("<li><strong>", esc(off$sigla), "</strong>", ifelse(off$nombre == off$sigla, "", paste0("<span>", esc(off$nombre), "</span>")), "</li>", collapse = ""), "</ul>")
}

# --- Ficha de un integrante, con los datos de su CvLAC -------------------------
# Tienen ficha los integrantes actuales con CvLAC público. contenido/<id>/fichas.csv es solo para
# excepciones: escribir bien un nombre, fijar su dirección o quitar la ficha (publicar = no).
fichas <- function(id) {
  i <- leer("datos", id, "integrantes.csv")
  f <- data.frame(cod_rh = sub(".*cod_rh=", "", i$cvlac), nombre = i$nombre)
  f$slug <- gsub("[^a-z]+", "-", tolower(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", f$nombre)))
  f$slug <- ifelse(duplicated(f$slug), paste0(f$slug, "-", f$cod_rh), f$slug)
  if (file.exists(file.path(RAIZ, "contenido", id, "fichas.csv"))) {
    x <- leer("contenido", id, "fichas.csv"); m <- match(f$cod_rh, x$cod_rh)
    for (v in c("nombre", "slug")) { k <- !is.na(m) & x[[v]][m] != ""; k[is.na(k)] <- FALSE; f[[v]][k] <- x[[v]][m[k]] }
    f <- f[!f$cod_rh %in% x$cod_rh[x$publicar == "no"], ]
  }
  f[file.exists(file.path(RAIZ, "datos", id, "cv", paste0(f$cod_rh, ".json"))), ]
}
propio <- function(x) {                        # nombres de instituciones escritos todo en mayúscula
  y <- gsub("(*UCP)(^|[\\s-])(\\w)", "\\1\\U\\2", tolower(x), perl = TRUE)
  y <- gsub("(*UCP)(?<=\\s)(De|Del|La|Las|Los|Y|En|E)(?=\\s)", "\\L\\1", y, perl = TRUE)
  ifelse(x == toupper(x), y, x)
}
FICHA_ORDEN <- c("Artículos científicos", "Otros artículos", "Libros", "Capítulos de libro", "Otras publicaciones", "Proyectos",
                 "Ponencias y eventos", "Eventos artísticos", "Tecnología e innovación", "Consultorías e informes", "Apropiación social", "Trabajos dirigidos", "Cursos dictados")
ficha <- function(id, cod) {
  g <- grupo_datos(id); f <- fichas(id); f <- f[f$cod_rh == cod, ]
  d <- fromJSON(file.path(RAIZ, "datos", id, "cv", paste0(cod, ".json")))
  i <- leer("datos", id, "integrantes.csv"); i <- i[endsWith(i$cvlac, cod), ]
  p <- d$productos; tab <- function(x) if (is.data.frame(x)) x else data.frame()
  if (NROW(p)) {
    # el CvLAC a veces trae solo al dueño como autor: se completan los coautores que sí registra el grupo
    q <- productos(id); rep <- if (file.exists(file.path(RAIZ, "contenido", id, "repetidos.csv"))) leer("contenido", id, "repetidos.csv") else NULL
    m <- match(clave_t(p$titulo), clave_t(rep$conservar)); k <- !is.na(m) & rep$titulo_mostrar[m] != ""; k[is.na(k)] <- FALSE
    p$titulo[k] <- rep$titulo_mostrar[m[k]]
    m <- match(paste(p$tipo, clave_t(p$titulo)), paste(q$tipo, clave_t(q$titulo)))
    k <- !is.na(m) & lengths(strsplit(q$autores[m], ", ")) > lengths(strsplit(p$autores, ", ")); p$autores[k] <- q$autores[m[k]]
    if (file.exists(file.path(RAIZ, "contenido", "eventos.csv"))) {
      e <- leer("contenido", "eventos.csv"); e <- e[e$unir == "si", ]
      m <- cual_evento(p$evento, p$anio, e); p$evento[!is.na(m)] <- e$evento[m[!is.na(m)]]
      m <- ifelse(p$tipo == "Ponencias y eventos" & p$evento == "", cual_evento(p$titulo, p$anio, e), NA); p$titulo[!is.na(m)] <- e$evento[m[!is.na(m)]]
    }
    p$medio <- sub("Coturor", "Cotutor", ifelse(p$evento == "", p$medio, paste0(p$evento, ifelse(p$medio == "", "", " · "), p$medio)))
    a <- strsplit(p$autores, ", "); yo <- clave_t(f$nombre)
    p$autores <- vapply(a, function(x) if (length(x) < 2) "" else paste(ifelse(clave_t(x) == yo, f$nombre, x), collapse = ", "), "")
  }
  en <- tab(d$enlaces); en <- rbind(if (NROW(en)) en[c("url", "red")], data.frame(url = i$cvlac, red = "CvLAC"))
  im <- foto(id, f$slug, f$nombre, "../../")
  lg <- circulo(id, g$sigla, "../../", "../index.html")
  portada("corta persona", lg, paste0('<p class="titulo" role="heading" aria-level="1">',
       esc(f$nombre), '</p><p class="lema">', if (nzchar(d$categoria)) paste0(esc(d$categoria), " de Minciencias. "),
       if (i$lider == "si") "Líder del grupo" else "Integrante del grupo", " desde ", i$desde, '.</p><p class="enlaces">',
       paste0('<a href="', esc(en$url), '">', esc(en$red), "</a>", collapse = ""), "</p>"), im)
  html(nav_grupo(id, "integrantes", "../"))
  fo <- tab(d$formacion); if (NROW(fo)) fo <- fo[grepl("^(Posdoc|Doctorado|Maestr|Especiali|Pregrado|T[eé]cn)", fo$nivel) & fo$titulo != "", ]
  rec <- d$reconocimientos
  lista <- function(titulo, li, n = 6) if (length(li)) paste0("<section><h2>", titulo, "</h2><ul>", paste0(head(li, n), collapse = ""), "</ul>",
    if (length(li) > n) paste0('<details class="resto"><summary>Ver ', length(li) - n, " más</summary><ul>", paste0(li[-(1:n)], collapse = ""), "</ul></details>"), "</section>")
  html('<div class="perfil">',
       lista("Formación", if (NROW(fo)) paste0("<li><strong>", esc(oracion(fo$titulo)), "</strong><span>", esc(sub("/.*", "", fo$nivel)), " · ", esc(propio(fo$institucion)),
             ifelse(fo$anio == "", "", paste0(" · ", fo$anio)), "</span></li>")),
       lista("Líneas de investigación", if (length(d$lineas)) paste0("<li><strong>", esc(oracion(d$lineas)), "</strong></li>")),
       lista("Reconocimientos", if (length(rec)) paste0("<li><strong>", esc(sub(",[^,]*$", "", rec)), "</strong><span>",
             esc(propio(sub(" - [^-]*$", "", sub(".*,", "", rec)))), " · ", esc(tolower(sub(".* - ", "", rec))), "</span></li>")), "</div>")
  tp <- intersect(FICHA_ORDEN, p$tipo); ancla <- function(t) tolower(gsub("[^A-Za-z]+", "-", chartr("áéíóúñ", "aeioun", t)))
  if (length(tp)) html('<nav class="indice" aria-label="Producción">', paste0('<a href="#', ancla(tp), '">', tp, " <span>", vapply(tp, function(t) sum(p$tipo == t), 0L), "</span></a>", collapse = ""), "</nav>")
  for (t in tp) {
    z <- p[p$tipo == t, ]; n <- 6
    fila <- vapply(seq_len(nrow(z)), function(j) { y <- z[j, ]
      paste0('<li><span class="anio">', ifelse(y$anio == "", "s. f.", y$anio), '</span><div><p class="tit">', esc(y$titulo), "</p>",
        if (nzchar(y$medio)) paste0('<p class="meta">', esc(y$medio), "</p>"), if (nzchar(y$autores)) paste0('<p class="aut">', esc(y$autores), "</p>"),
        if (nzchar(y$doi)) paste0('<a class="doi" href="https://doi.org/', esc(y$doi), '">Ver publicación</a>'), "</div></li>") }, "")
    html('<h2 id="', ancla(t), '">', t, '</h2><ul class="productos">', paste0(head(fila, n), collapse = ""), "</ul>",
         if (length(fila) > n) paste0('<details class="resto"><summary>Ver ', length(fila) - n, ' más</summary><ul class="productos">', paste0(fila[-(1:n)], collapse = ""), "</ul></details>"))
  }
  html('<p class="fuente">Fuente: <a href="', esc(i$cvlac), '">CvLAC de ', esc(f$nombre), "</a>, Minciencias. Reúne toda su producción registrada, no solo la del grupo. Datos actualizados el ", fecha_larga(d$actualizado), ".</p>")
}
