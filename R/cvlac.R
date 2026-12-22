# Lectura de la hoja de vida pública (CvLAC). La usa R/actualizar.R, que carga antes las utilidades.
#   procesar_cv(html, fecha) devuelve NULL si la persona la tiene privada, o una lista: categoría, enlaces, formación, líneas,
#   reconocimientos y productos. No se leen nacionalidad, sexo, experiencia laboral, actividades
#   de jurado ni los nombres de los estudiantes de los trabajos dirigidos.

SECCIONES_CV <- c(
  "Artículos" = "Artículos científicos", "Textos en publicaciones no científicas" = "Otros artículos",
  "Libros" = "Libros", "Libros de divulgación y/o Compilación de divulgación" = "Libros",
  "Libro de Formación" = "Libros", "Manuales y Guías Especializadas" = "Libros",
  "Capitulos de libro" = "Capítulos de libro",
  "Documentos de trabajo" = "Otras publicaciones", "Otra producción blibliográfica" = "Otras publicaciones",
  "Ediciones/revisiones" = "Otras publicaciones", "Boletines" = "Otras publicaciones",
  "Proyectos" = "Proyectos", "Eventos científicos" = "Ponencias y eventos", "Eventos artísticos" = "Eventos artísticos",
  "Consultorías" = "Consultorías e informes", "Informes técnicos" = "Consultorías e informes",
  "Informes de investigación" = "Consultorías e informes", "Concepto técnico" = "Consultorías e informes",
  "Softwares" = "Tecnología e innovación", "Prototipos" = "Tecnología e innovación",
  "Productos tecnológicos" = "Tecnología e innovación", "Innovación de proceso o procedimiento" = "Tecnología e innovación",
  "Innovación generada en la gestión empresarial" = "Tecnología e innovación", "Planta piloto" = "Tecnología e innovación",
  "Cartas, mapas y similares" = "Tecnología e innovación", "Normas y Regulaciones" = "Tecnología e innovación",
  "Fortalecimiento o solución de asuntos de interés social" = "Apropiación social",
  "Fortalecimiento de cadenas productivas" = "Apropiación social",
  "Generación de insumos de política pública y normatividad" = "Apropiación social",
  "Producciones de contenido digital Audiovisual" = "Apropiación social",
  "Producciones de contenido digital Sonoro" = "Apropiación social",
  "Producciones de contenido digital Recursos gráficos" = "Apropiación social",
  "Producción de estrategias y contenidos transmedia" = "Apropiación social", "Desarrollos web" = "Apropiación social",
  "Publicaciones editoriales no especializadas" = "Apropiación social",
  "Trabajos dirigidos/tutorías" = "Trabajos dirigidos", "Cursos de corta duración" = "Cursos dictados")

fila_cv <- function(tipo, titulo, anio = "", medio = "", autores = "", doi = "")
  data.frame(tipo = tipo, titulo = titulo, anio = anio, medio = medio, autores = autores, doi = doi)

# nombres: autores conocidos del grupo, para separar "AUTOR, AUTOR, TÍTULO" cuando el título no va entre comillas
leer_producto_cv <- function(b, tipo, seccion, nombres) {
  b <- sub("(?s)<br\\s*/?>\\s*<b>\\s*(Palabras|Areas|Sectores).*", "", b, perl = TRUE)
  b <- gsub("(?s)Tipo:[^<]*<br\\s*/?>|<img[^>]*>", "", b, perl = TRUE)
  m <- gsub("&nbsp;", "¦", b, fixed = TRUE)                       # separador que usa ScienTI
  x <- limpiar(m)
  y_ult <- function(z) { v <- regmatches(z, gregexpr("(?<!\\d)(?:19|20)\\d{2}(?!\\d)", z, perl = TRUE))[[1]]; if (length(v)) v[length(v)] else "" }
  if (tipo == "Proyectos") {
    p <- strsplit(b, "<br\\s*/?>", perl = TRUE)[[1]]
    ini <- extraer(limpiar(b), "Inicio: *\\S* *((?:19|20)\\d{2})"); fin <- extraer(limpiar(b), "Fin: *\\S* *((?:19|20)\\d{2})")
    per <- if (fin == "") paste("Desde", ini) else if (fin == ini) ini else paste0(ini, "–", fin)
    return(fila_cv(tipo, limpiar(p[2]), ini, paste0(sub("^.*?: *", "", limpiar(p[1])), " · ", per)))
  }
  if (tipo == "Trabajos dirigidos") {
    p <- trimws(strsplit(x, "¦", fixed = TRUE)[[1]]); est <- grep("^Estado:", p)[1]
    t <- quitar_autores(p[1], nombres)$titulo
    prog <- if (!is.na(est)) sub(",\\s*$", "", p[est + 1]) else ""
    return(fila_cv(tipo, t, if (!is.na(est)) extraer(p[est + 2], "((?:19|20)\\d{2})") else "",
                   paste(Filter(nzchar, c(nombre_propio(prog), extraer(gsub("¦", " ", x), "Dirigió como: ([^,]*),"))), collapse = " · ")))
  }
  x <- limpiar(gsub("¦", " ", x, fixed = TRUE))
  if (tipo == "Eventos artísticos") return(fila_cv(tipo, extraer(x, "^Nombre del evento: (.*?) Fecha de inicio:"), extraer(x, "Fecha de inicio: ?((?:19|20)\\d{2})")))
  if (grepl("^Nombre del (producto|libro):", x)) {
    t <- extraer(x, "^Nombre del (?:producto|libro): (.*?), Fecha de presentación:")
    return(fila_cv(tipo, t, extraer(x, "Fecha de presentación: ((?:19|20)\\d{2})"), extraer(x, "Editorial: (.*?)\\s*,?\\s*$")))
  }
  if (grepl("\"", x, fixed = TRUE)) {
    r <- regmatches(x, regexec("^(?:(.*?), )?\"(.*)\"\\s*(.*?)\\s*\\.?\\s*En: ?(.*)$", x, perl = TRUE))[[1]]
    if (length(r) == 5) {
      cola <- r[5]
      medio <- switch(seccion,
        "Artículos" = limpiar(sub("(?s).*?En:.*?<br\\s*/?>(.*?)<i>\\s*ISSN.*", "\\1", b, perl = TRUE)),
        "Capitulos de libro" = sub("\\s*\\.$", "", r[4]),
        "Libros" = extraer(cola, "ed: ?(.*?) ISBN"),
        extraer(cola, "(?:19|20)\\d{2}\\. (.*?)\\.? (?:ISSN|p\\.)"))
      an <- switch(seccion, "Artículos" = extraer(cola, ", ?((?:19|20)\\d{2}) ?,"),
                   "Capitulos de libro" = extraer(cola, ", ?((?:19|20)\\d{2})\\s*$"), extraer(cola, "((?:19|20)\\d{2})\\."))
      if (an == "") an <- y_ult(sub("DOI:.*", "", cola))
      return(fila_cv(tipo, r[3], an, medio, sub(",\\s*$", "", r[2]), sub("[.;,)]+$", "", extraer(cola, "DOI: *(10\\.\\S+)"))))
    }
  }
  if (grepl("\"", x, fixed = TRUE) && grepl("Fecha de presentación:", x)) {
    r <- regmatches(x, regexec("^(?:(.*?), )?\"(.*)\"\\s*\\.?\\s*Fecha de presentación: ?((?:19|20)\\d{2})", x, perl = TRUE))[[1]]
    if (length(r) == 4) return(fila_cv(tipo, r[3], r[4], "", r[2]))
  }
  if (grepl("Institución solicitante:", x)) {
    q <- quitar_autores(sub("\\.*\\s*Institución solicitante:.*$", "", x), nombres)
    return(fila_cv(tipo, q$titulo, extraer(x, "Fecha de envío: ?\\S* ?- ?((?:19|20)\\d{2})"), "", q$autores))
  }
  cab <- sub("\\s*\\.? ?En: .*$", "", sub(",? (Nombre comercial|Finalidad|contrato/registro):.*$", "", x))
  q <- quitar_autores(cab, nombres)
  fila_cv(tipo, q$titulo, extraer(x, ", ?((?:19|20)\\d{2}) ?,"), "", q$autores)
}
# Un trozo es autor si está en la lista de nombres conocidos o si parece un nombre de persona: entre
# tres y seis palabras en mayúscula y sin tildes (así los escribe ScienTI) que empiezan por un nombre de pila conocido,
# o entre tres y cinco sin artículos ni preposiciones y que no empiezan como un título.
NO_NOMBRE <- "\\b(DE|DEL|LA|LAS|EL|LOS|EN|Y|E|O|CON|PARA|POR|SOBRE|AL|A|UN|UNA)\\b|^(SOFTWARE|SIMULADOR|PLAN|DISENO|ANALISIS|ESTUDIO|MANUAL|SISTEMA|MAPA|INFORME|PROYECTO|PROGRAMA|CURSO|TALLER|DIPLOMADO|SEMINARIO|MODELO|GUIA|BASE|PLATAFORMA|APLICATIVO|DIAGNOSTICO|PROTOTIPO|MARCO|NIIF|[A-Z]*(CION|MIENTO))\\b"
quitar_autores <- function(x, nombres) {
  p <- strsplit(sub(",\\s*$", "", x), ", ?")[[1]]; i <- 0
  pila <- attr(nombres, "pila")
  es_autor <- function(z) clave(z) %in% nombres ||
    (grepl("^[A-Z]+( [A-Z]+){2,5}$", trimws(z)) && (sub(" .*", "", trimws(z)) %in% pila || (lengths(strsplit(trimws(z), " ")) <= 5 && !grepl(NO_NOMBRE, trimws(z), perl = TRUE))))
  while (i < length(p) - 1 && es_autor(p[i + 1])) i <- i + 1
  resto <- x; for (k in seq_len(i)) resto <- sub("^[^,]*,\\s*", "", resto)
  list(autores = paste(head(p, i), collapse = ", "), titulo = sub("[,\\s]+$", "", resto, perl = TRUE))
}
# autores que el mismo CvLAC nombra sin ambigüedad: antes de un título entre comillas, tutores y participantes
nombres_en <- function(html) {
  t <- gsub("(?s)Tipo:[^<]*<br\\s*/?>", "", html, perl = TRUE)
  m <- function(p) regmatches(t, gregexpr(p, t, perl = TRUE))[[1]]
  a <- c(sub("(?s)<blockquote>\\s*", "", m("(?s)<blockquote>\\s*[A-Z][A-Z, ]{8,600}(?=, *\")"), perl = TRUE),
         sub(".*: *", "", m("Cotutor\\(es\\): *[A-Z][A-Z, ]{5,300}")), sub(".*</i>", "", m("<i>Nombre: *</i>[A-Z][A-Z ]{5,80}")))
  a <- trimws(unlist(strsplit(a, ","))); unique(a[grepl("^[A-Z]+( [A-Z]+){1,5}$", a)])
}

procesar_cv <- function(html, fecha = Sys.Date(), nombres = character()) {
  html <- gsub("(?s)<!--.*?-->", "", html, perl = TRUE)
  p <- strsplit(html, "<h3[^>]*>", perl = TRUE)[[1]]
  sec <- limpiar(sub("(?s)</h3>.*", "", p, perl = TRUE)); sec[1] <- ""
  parte <- function(n) { k <- which(clave(sec) == clave(n)); if (length(k)) sub("(?s)^.*?</h3>", "", p[k[1]], perl = TRUE) else "" }
  todas <- function(x, patron) regmatches(x, gregexpr(patron, x, perl = TRUE))[[1]]
  h <- parte("Hoja de vida")
  nombre <- limpiar(sub("(?s).*?<td>\\s*Nombre\\s*</td>\\s*<td>(.*?)</td>.*", "\\1", h, perl = TRUE))
  if (h == "" || nombre == "" || nchar(nombre) > 100) stop("la página del CvLAC llegó incompleta")
  # quien pidió no mostrar su hoja de vida queda sin ficha
  if (grepl("no est[^ ]* disponible por solicitud", limpiar(html))) return(NULL)
  yo <- clave(nombre); vistos <- c(toupper(sin_tilde(nombre)), nombres_en(html))
  pila <- unique(c(attr(nombres, "pila"), sub(" .*", "", vistos)))
  nombres <- structure(unique(c(clave(vistos), nombres)), pila = pila)
  cat_ <- if (grepl("Categor", h)) extraer(limpiar(sub("(?s).*?Categor[^<]*</td>\\s*<td>(.*?)</td>.*", "\\1", h, perl = TRUE)), "^(.*?)\\s*(?:con vigencia.*)?$") else ""

  a <- todas(paste(parte("Redes sociales académicas"), parte("Identificadores de autor")), "(?s)<a [^>]*href=\"[^\"]*\"[^>]*>.*?</a>")
  enl <- data.frame(url = sub("(?s).*?href=\"([^\"]*)\".*", "\\1", a, perl = TRUE), red = limpiar(a))
  sitio <- c("orcid.org/\\d" = "ORCID", "scholar\\.google\\.[a-z.]+/citations" = "Google Scholar", "researchgate\\.net/profile" = "ResearchGate",
             "scopus\\.com" = "Scopus", "academia\\.edu/" = "Academia.edu", "linkedin\\.com/in/" = "LinkedIn")
  enl$red <- vapply(enl$url, function(u) { k <- vapply(names(sitio), grepl, logical(1), u, perl = TRUE); if (any(k)) sitio[[which(k)[1]]] else "" }, "")
  enl <- enl[enl$red != "" & grepl("^https?://", enl$url), ]; enl <- enl[!duplicated(enl$red), ]

  f <- todas(parte("Formación Académica"), "(?s)<td><b>.*?</td>")
  formacion <- do.call(rbind, lapply(f, function(x) {
    q <- limpiar(strsplit(sub("(?s)^<td><b>.*?</b>", "", x, perl = TRUE), "<br\\s*/?>", perl = TRUE)[[1]])
    y <- regmatches(q[3], gregexpr("(?:19|20)\\d{2}", q[3], perl = TRUE))[[1]]
    data.frame(nivel = limpiar(sub("(?s)^<td><b>(.*?)</b>.*", "\\1", x, perl = TRUE)), titulo = q[2], institucion = q[1],
               anio = if (length(y) >= 2) y[2] else "")
  }))
  li <- function(n) limpiar(todas(parte(n), "(?s)<li>.*?</li>"))
  lin <- li("Líneas de investigación"); lin <- sub(",? *Activa: ?S[ií]$", "", lin[!grepl("Activa: ?No$", lin)])
  rec <- sub("de ((?:19|20)\\d{2})$", " de \\1", li("Reconocimientos"), perl = TRUE); rec <- gsub(" +", " ", rec)

  prod <- do.call(rbind, lapply(seq_along(p), function(i) {
    k <- match(clave(sec[i]), clave(names(SECCIONES_CV))); if (is.na(k)) return(NULL)
    tipo <- unname(SECCIONES_CV[k]); cuerpo <- sub("(?s)^.*?</h3>", "", p[i], perl = TRUE)
    if (tipo == "Ponencias y eventos") {
      e <- strsplit(cuerpo, "Nombre del evento:", fixed = TRUE)[[1]][-1]
      return(do.call(rbind, lapply(e, function(x) {
        t <- limpiar(x); ev <- extraer(t, "^(.*?) Tipo de evento:")
        lugar <- extraer(t, "Realizado el:.*? en (.*?) - "); an <- extraer(t, "Realizado el: ?((?:19|20)\\d{2})")
        po <- extraer(limpiar(todas(x, "(?s)Nombre del producto:.*?(?=</li>)")), "^Nombre del producto: ?(.*?) ?Tipo de producto:")
        quien <- limpiar(todas(x, "(?s)Nombre: ?</i>.*?(?=</li>)")); rol <- extraer(quien[startsWith(clave(sub("^Nombre: ?", "", quien)), yo)], "Rol en el evento: ?(.*)$")
        rol <- if (length(rol)) rol[1] else ""
        po <- unique(po[po != ""])
        if (length(po)) data.frame(fila_cv(tipo, po, an, paste(Filter(nzchar, c(nombre_propio(lugar), rol)), collapse = " · ")), evento = ev)
        else data.frame(fila_cv(tipo, ev, an, paste(Filter(nzchar, c(nombre_propio(lugar), rol)), collapse = " · ")), evento = "")
      })))
    }
    b <- sub("(?s)^<blockquote[^>]*>|</blockquote>$", "", todas(cuerpo, "(?s)<blockquote>.*?</blockquote>"), perl = TRUE)
    if (!length(b)) return(NULL)
    d <- do.call(rbind, lapply(b, leer_producto_cv, tipo = tipo, seccion = names(SECCIONES_CV)[k], nombres = nombres))
    d$evento <- ""; d
  }))
  if (!is.null(prod)) {
    prod <- prod[nchar(prod$titulo) >= 5, ]           # registros vacíos o de prueba
    prod$titulo <- arreglar_signos(prod$titulo); prod$medio <- arreglar_signos(prod$medio); prod$evento <- arreglar_signos(prod$evento)
    prod$autores <- nombre_propio(prod$autores)
    prod <- prod[!duplicated(paste(prod$tipo, clave(prod$titulo), prod$anio, clave(prod$evento))), ]
    prod <- prod[order(-as.integer(ifelse(prod$anio == "", "0", prod$anio))), ]
  }
  list(nombre = nombre_propio(nombre), categoria = cat_, actualizado = format(fecha), enlaces = enl, formacion = formacion,
       lineas = lin, reconocimientos = rec, productos = prod)
}
