# =====================================================================
# Actualiza los datos de los grupos desde su página pública GrupLAC (ScienTI, Minciencias)
#   Entrada : grupos.csv (solo los grupos con activo = si)
#   Salida  : datos/<id>/grupo.csv, lineas.csv, integrantes.csv, productos.csv,
#             proyectos.csv, redes.csv
#   Uso     : Rscript R/actualizar.R              descarga de ScienTI
#             Rscript R/actualizar.R carpeta      lee <carpeta>/<nro>.html ya descargados
#
#   Reglas
#   - Solo se usa información pública. No se guardan los nombres de los estudiantes de los
#     trabajos dirigidos ni las actividades de jurado o evaluador.
#   - Un producto registrado por varios integrantes (mismo tipo, título y año) cuenta una vez.
#   - Si la página llega vacía o con muchos menos datos que la vez anterior, se conservan
#     los datos anteriores y el script termina con error.
#   Solo R base.
# =====================================================================
URL_G <- "https://scienti.minciencias.gov.co/gruplac/jsp/visualiza/visualizagr.jsp?nro="
URL_C <- "https://scienti.minciencias.gov.co/cvlac/visualizador/generarCurriculoCv.do?cod_rh="
options(timeout = 180)
Sys.setenv(TZ = "America/Bogota")        # la fecha de actualización es la de Colombia

# --- Utilidades ---------------------------------------------------------
leer_html <- function(f) {
  x <- readBin(f, "raw", file.size(f))
  t <- rawToChar(x[x != as.raw(0)])
  if (validUTF8(t)) { Encoding(t) <- "UTF-8"; t } else iconv(t, "windows-1252", "UTF-8", sub = "")
}
ENT <- c(aacute = "á", eacute = "é", iacute = "í", oacute = "ó", uacute = "ú", ntilde = "ñ", uuml = "ü",
         Aacute = "Á", Eacute = "É", Iacute = "Í", Oacute = "Ó", Uacute = "Ú", Ntilde = "Ñ", Uuml = "Ü",
         nbsp = " ", quot = "\"", lt = "<", gt = ">", iquest = "¿", iexcl = "¡", ordm = "º", ordf = "ª",
         deg = "°", ndash = "–", mdash = "—", laquo = "«", raquo = "»", amp = "&")
limpiar <- function(x) {
  x <- gsub("<[^>]*>", " ", x, perl = TRUE)
  for (e in names(ENT)) x <- gsub(paste0("&", e, ";"), ENT[[e]], x, fixed = TRUE)
  x <- gsub("[[:cntrl:]\u00a0]+", " ", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x, perl = TRUE))
}
sin_tilde <- function(x) chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x)
clave <- function(x) gsub("[^A-Z0-9]", "", toupper(sin_tilde(x)))
# ScienTI cambia comillas y guiones por "¿" o "?": ¿texto¿ o ?texto? -> “texto”; palabra ¿ palabra -> palabra – palabra
# Las preguntas de verdad (¿...?) no se tocan.
arreglar_signos <- function(x) {
  y <- gsub("(^|[\\s(])\\?(?=\\S)([^¿?]*[^¿?\\s])\\?", "\\1“\\2”", x, perl = TRUE)
  y <- gsub("(?<=\\s)\\?(?=\\s)|(?<=[\\p{L}\\d])\\?(?=[\\p{L}\\d])", "–", y, perl = TRUE)
  y <- gsub("(^|[\\s(])¿(\\S[^¿?]*)¿", "\\1“\\2”", y, perl = TRUE)
  k <- !grepl("?", y, fixed = TRUE)
  z <- gsub("(?<=[^\\s(])\\s?¿\\s?", " – ", y, perl = TRUE)
  z <- sub("\\s*–\\s*$", "", sub("^¿", "", z))
  y <- ifelse(k, z, y)
  y <- gsub("(?<=\\d) ?– ?(?=\\d)", "–", y, perl = TRUE)
  trimws(gsub("covid ?– ?19", "COVID-19", y, ignore.case = TRUE, perl = TRUE))
}
extraer <- function(x, patron) {            # primer grupo de captura, o ""
  m <- regmatches(x, regexec(patron, x, perl = TRUE))
  vapply(m, function(v) if (length(v) > 1) trimws(v[2]) else "", character(1))
}
guardar <- function(d, f) {
  con <- file(f, open = "w", encoding = "UTF-8"); on.exit(close(con))
  write.csv(d, con, row.names = FALSE, na = "")
}
leer <- function(f) read.csv(f, colClasses = "character", encoding = "UTF-8")

# --- Secciones del GrupLAC y tipo con el que se muestran ------------------
TIPOS <- c(
  "Artículos publicados" = "Artículos", "Otros artículos publicados" = "Artículos",
  "Libros publicados" = "Libros", "Libros de formación" = "Libros", "Otros Libros publicados" = "Libros",
  "Libros de divulgación y/o Compilación de divulgación" = "Libros", "Manuales y Guías Especializadas" = "Libros",
  "Capítulos de libro publicados" = "Capítulos de libro",
  "Documentos de trabajo" = "Otras publicaciones", "Otra publicación divulgativa" = "Otras publicaciones",
  "Notas científicas" = "Otras publicaciones", "Traducciones" = "Otras publicaciones",
  "Traducciones Filológicas y Edición de Fuentes" = "Otras publicaciones", "Ediciones" = "Otras publicaciones",
  "Cartas, mapas o similares" = "Tecnología e innovación", "Diseños industriales" = "Tecnología e innovación",
  "Innovaciones en Procesos y Procedimientos" = "Tecnología e innovación",
  "Innovaciones generadas en la Gestión Empresarial" = "Tecnología e innovación",
  "Otros productos tecnológicos" = "Tecnología e innovación", "Prototipos" = "Tecnología e innovación",
  "Plantas piloto" = "Tecnología e innovación", "Productos nutracéuticos" = "Tecnología e innovación",
  "Nuevas variedades animal" = "Tecnología e innovación", "Nuevas variedades vegetal" = "Tecnología e innovación",
  "Poblaciones mejoradas de razas pecuarias" = "Tecnología e innovación",
  "Nuevos registros científicos" = "Tecnología e innovación", "Regulaciones y Normas" = "Tecnología e innovación",
  "Reglamentos técnicos" = "Tecnología e innovación", "Signos distintivos" = "Tecnología e innovación",
  "Softwares" = "Tecnología e innovación", "Empresas de base tecnológica" = "Tecnología e innovación",
  "Esquemas de trazados de circuito integrado" = "Tecnología e innovación",
  "Informes técnicos" = "Consultorías e informes", "Conceptos técnicos" = "Consultorías e informes",
  "Consultorías científico-tecnológicas" = "Consultorías e informes",
  "Informes de investigación" = "Consultorías e informes",
  "Publicaciones editoriales no especializadas" = "Apropiación social",
  "Producciones de contenido digital - Audiovisual" = "Apropiación social",
  "Producciones de contenido digital - Sonoro" = "Apropiación social",
  "Producciones de contenido digital - Recursos gráficos" = "Apropiación social",
  "Desarrollo web" = "Apropiación social", "Generación de Contenido Impreso" = "Apropiación social",
  "Generación de Contenido Multimedia" = "Apropiación social", "Generación de Contenido Virtual" = "Apropiación social",
  "Generaciónes de contenido de audio" = "Apropiación social",
  "Estrategias de Comunicación del Conocimiento" = "Apropiación social",
  "Estrategias Pedagógicas para el fomento a la CTI" = "Apropiación social",
  "Espacios de Participación Ciudadana" = "Apropiación social",
  "Participación Ciudadana en Proyectos de CTI" = "Apropiación social",
  "Eventos Científicos" = "Eventos científicos",
  "Curso de Corta Duración Dictados" = "Formación", "Trabajos dirigidos/turorías" = "Formación")
tipo_de <- function(sec) {
  if (clave(sec) %in% clave(names(TIPOS))) return(unname(TIPOS[match(clave(sec), clave(names(TIPOS)))]))
  if (grepl("^(PROCESOS?|PRODUCTOS)DEAPROPIACIONSOCIAL|^DIVULGACIONPUBLICADELACIENCIA", clave(sec))) return("Apropiación social")
  NA_character_
}

# --- Lectura de los ítems de una sección -----------------------------------
# Dos formatos: "N.- <strong>Clase</strong> : Título<br>detalle"  y  "<strong>N. Clase:</strong> Título<br>detalle"
items <- function(html) {
  f <- strsplit(html, "<tr[^>]*>", perl = TRUE)[[1]]
  a <- grepl("[0-9]+\\.-\\s*<(strong|b)>", f, perl = TRUE)
  b <- !a & grepl("<strong>\\s*[0-9]+\\.\\s", f, perl = TRUE)
  f[a] <- sub("(?s)^.*?[0-9]+\\.-\\s*<(strong|b)>", "", f[a], perl = TRUE)
  f[b] <- sub("(?s)^.*?<strong>\\s*[0-9]+\\.\\s", "", f[b], perl = TRUE)
  f <- f[a | b]
  if (!length(f)) return(NULL)
  resto <- sub("(?s)^.*?</(strong|b)>\\s*:?", "", f, perl = TRUE)
  data.frame(clase = sub("\\s*:$", "", limpiar(sub("(?s)</(strong|b)>.*", "", f, perl = TRUE))),
             titulo = limpiar(sub("(?s)</?br.*", "", resto, perl = TRUE)),
             detalle = limpiar(sub("(?s)^.*?</?br\\s*/?>", "", resto, perl = TRUE)))
}
anio_de <- function(d) {
  y <- rep("", length(d))
  for (p in c("Año de inicio: ((?:19|20)\\d{2})", "Año: ((?:19|20)\\d{2})", ", ((?:19|20)\\d{2}) vol", 
              "desde ((?:19|20)\\d{2})-", "hasta \\w+ ((?:19|20)\\d{2})", "Desde \\d+ ((?:19|20)\\d{2})",
              "^((?:19|20)\\d{2})/", "^((?:19|20)\\d{2}),", "^[^,0-9]*, ((?:19|20)\\d{2}),",
              ", ((?:19|20)\\d{2}),", "\\b((?:19|20)\\d{2})\\b")) {
    k <- y == ""; y[k] <- extraer(d[k], paste0("(*UCP)", p))
  }
  y
}
medio_de <- function(tipo, d) {             # revista, libro, editorial o lugar
  switch(tipo,
    "Artículos" = extraer(d, "^[^,]*, (.*?) ISSN"),
    "Capítulos de libro" = extraer(d, "^[^,]*, \\d{4}, (.*?), ISBN"),
    "Libros" = extraer(d, "Ed\\. (.*?)(?: Autores:|$)"),
    "Eventos científicos" = {
      l <- sub("^No Informado$", "", extraer(d, "^(.*?), desde")); a <- extraer(d, "Ámbito: ([^,]*),")
      ifelse(l != "" & a != "", paste0(l, " · ", a), paste0(l, a))
    },
    "Formación" = nombre_propio(extraer(d, "Programa académico: (.*?) Número de páginas")),
    rep("", length(d)))
}
nombre_propio <- function(x) {
  y <- gsub("(*UCP)(^|[\\s-])(\\w)", "\\1\\U\\2", tolower(x), perl = TRUE)
  y <- gsub("(*UCP)(?<=\\s)(De|Del|La|Las|Los|Y)(?=\\s)", "\\L\\1", y, perl = TRUE)
  trimws(y)
}

procesar <- function(html, fecha = Sys.Date()) {
  p <- strsplit(html, "class=\"?celdaEncabezado\"?[^>]*>", perl = TRUE)[[1]]
  sec <- limpiar(sub("(?s)</(td|span)>.*", "", p, perl = TRUE)); sec[1] <- ""
  parte <- function(n) { k <- which(clave(sec) == clave(n)); if (length(k)) p[k[1]] else "" }

  # datos básicos
  f <- strsplit(parte("Datos básicos"), "<tr[^>]*>", perl = TRUE)[[1]]
  dato <- function(n) {
    k <- grep(clave(n), clave(limpiar(f)))
    if (!length(k)) return("")
    limpiar(sub("(?s)^.*?celdas2\"?[^>]*>", "", f[k[1]], perl = TRUE))
  }
  grupo <- data.frame(formacion = dato("Año y mes de formación"), ciudad = dato("Departamento - Ciudad"),
                      lider = dato("Líder"), correo = dato("E-mail"),
                      categoria = extraer(dato("Clasificación"), "^(A1|A|B|C|Reconocido)\\b"),
                      area = dato("Área de conocimiento"), actualizado = format(fecha))

  # líneas
  l <- regmatches(parte("Líneas de investigación declaradas por el grupo"),
                  gregexpr("(?s)>\\s*[0-9]+\\.-[^<]*<", parte("Líneas de investigación declaradas por el grupo"), perl = TRUE))[[1]]
  lineas <- data.frame(linea = limpiar(gsub("^>\\s*[0-9]+\\.-|<$", "", l, perl = TRUE)))

  # integrantes actuales
  h <- parte("Integrantes del grupo")
  m <- regmatches(h, gregexpr("(?s)cod_rh=[0-9]+[^>]*>[^<]+</a>(\\s*</td>\\s*<td[^>]*>[^<]*){3}", h, perl = TRUE))[[1]]
  per <- limpiar(sub("(?s).*<td[^>]*>", "", m, perl = TRUE))
  integ <- data.frame(nombre = nombre_propio(limpiar(sub("(?s)^[^>]*>([^<]+)</a>.*", "\\1", m, perl = TRUE))),
                      desde = extraer(per, "^((?:19|20)\\d{2})"),
                      cvlac = paste0(URL_C, sub("(?s)^cod_rh=([0-9]+).*", "\\1", m, perl = TRUE)),
                      actual = grepl("Actual", per))
  total <- nrow(integ)
  integ <- unique(integ[integ$actual, c("nombre", "desde", "cvlac")])
  integ <- integ[!duplicated(integ$cvlac), ]
  es_lider <- clave(integ$nombre) == clave(grupo$lider)
  integ <- cbind(integ, lider = ifelse(es_lider, "si", "no"))[order(!es_lider, clave(integ$nombre)), ]

  # productos
  prod <- do.call(rbind, lapply(seq_along(p), function(i) {
    t <- tipo_de(sec[i]); if (is.na(t)) return(NULL)
    d <- items(p[i]); if (is.null(d)) return(NULL)
    aut <- extraer(d$detalle, "(?:Autores|Tutor\\(es\\)/Cotutor\\(es\\)): (.*)$")
    doi <- sub("[.;,)]+$", "", extraer(d$detalle, "(10\\.\\d{4,9}/[^\\s,<>\"]+)"))
    data.frame(tipo = t, seccion = sec[i], clase = d$clase, titulo = d$titulo, anio = anio_de(d$detalle),
               medio = medio_de(t, d$detalle), autores = nombre_propio(gsub("\\s*,\\s*", ", ", sub("[ ,]+$", "", aut))), doi = doi)
  }))
  brutos <- nrow(prod)
  prod <- prod[prod$titulo != "", ]
  prod$titulo <- arreglar_signos(prod$titulo); prod$medio <- arreglar_signos(prod$medio)
  # los autores vienen sin tildes ni eñes: a los integrantes se les pone el nombre de la lista del grupo
  prod$autores <- vapply(strsplit(prod$autores, ", ", fixed = TRUE), function(a) {
    k <- match(clave(a), clave(integ$nombre)); paste(ifelse(is.na(k), a, integ$nombre[k]), collapse = ", ") }, "")
  prod <- prod[order(-nchar(prod$autores)), ]          # ante repetidos queda el registro con más autores
  prod <- prod[!duplicated(paste(prod$tipo, clave(prod$titulo), prod$anio)), ]
  prod <- prod[order(-as.integer(ifelse(prod$anio == "", "0", prod$anio)), prod$tipo, clave(prod$titulo)), ]

  # proyectos y redes
  y <- items(parte("Proyectos"))
  proy <- data.frame(clase = y$clase, titulo = arreglar_signos(y$titulo), inicio = extraer(y$detalle, "^(\\d{4})"),
                     fin = ifelse(grepl("Actual", y$detalle), "Actual", extraer(y$detalle, "- (\\d{4})")))
  proy <- proy[order(proy$fin != "Actual"), ]
  proy <- proy[!duplicated(clave(proy$titulo)) & proy$titulo != "", ]
  proy <- proy[order(-as.integer(ifelse(proy$inicio == "", "0", proy$inicio)), clave(proy$titulo)), ]
  r <- items(parte("Redes de Conocimiento Especializado"))
  redes <- if (is.null(r)) data.frame(red = character(), desde = character()) else
    data.frame(red = r$clase, desde = anio_de(r$detalle))
  redes <- redes[!duplicated(clave(redes$red)), ]
  message(sprintf("  integrantes: %d (%d actuales) | productos: %d registros, %d únicos | proyectos: %d registros, %d únicos",
                  total, nrow(integ), brutos, nrow(prod), nrow(y), nrow(proy)))
  list(grupo = grupo, lineas = lineas, integrantes = integ, productos = prod, proyectos = proy, redes = redes)
}

# --- Recorrido por los grupos activos ---------------------------------------
if (sys.nframe() == 0) {
  arg <- commandArgs(trailingOnly = TRUE)
  g <- leer("grupos.csv"); g <- g[g$activo == "si" & g$nro != "", ]
  fallos <- character()
  for (i in seq_len(nrow(g))) {
    message(g$sigla[i])
    ok <- tryCatch({
      if (length(arg)) f <- file.path(arg[1], paste0(g$nro[i], ".html")) else {
        f <- tempfile(fileext = ".html")
        for (intento in 1:3) {
          e <- tryCatch(download.file(paste0(URL_G, g$nro[i]), f, mode = "wb", quiet = TRUE, method = "libcurl",
                          headers = c("User-Agent" = "Mozilla/5.0 (Grupos de investigacion UPC Aguachica)")),
                        error = function(e) 1L, warning = function(w) 1L)
          if (identical(as.integer(e), 0L) && file.size(f) > 5000) break
          Sys.sleep(20 * intento)
        }
        if (!file.exists(f) || file.size(f) < 5000) stop("ScienTI no respondió")
      }
      d <- procesar(leer_html(f), as.Date(format(file.mtime(f), "%Y-%m-%d")))   # fecha en que se descargó la página
      if (!nrow(d$integrantes) || !nrow(d$productos)) stop("la página llegó sin integrantes o sin productos")
      dir <- file.path("datos", g$id[i]); ant <- file.path(dir, "productos.csv")
      if (file.exists(ant) && nrow(d$productos) < 0.7 * nrow(leer(ant)))
        stop("llegaron muchos menos productos que la vez anterior; se conservan los datos anteriores")
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      for (n in names(d)) guardar(d[[n]], file.path(dir, paste0(n, ".csv")))
      TRUE
    }, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
    if (!ok) fallos <- c(fallos, g$sigla[i])
    if (!length(arg)) Sys.sleep(3)
  }
  if (length(fallos)) { message("Sin actualizar: ", paste(fallos, collapse = ", ")); quit(status = 1) }
}
