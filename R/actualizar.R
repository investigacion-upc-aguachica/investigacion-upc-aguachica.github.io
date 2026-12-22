# =====================================================================
# Actualiza los datos de los grupos desde su página pública GrupLAC (ScienTI, Minciencias)
#   Entrada : grupos.csv (activo = si, o activo = datos: se descarga pero aún no se muestra)
#   Salida  : datos/<id>/grupo.csv, lineas.csv, integrantes.csv, productos.csv,
#             proyectos.csv, redes.csv
#             datos/<id>/cv/<cod_rh>.json   hoja de vida de cada integrante actual, salvo
#             los que tengan publicar = no en contenido/<id>/fichas.csv
#   Uso     : Rscript R/actualizar.R              descarga de ScienTI
#             Rscript R/actualizar.R carpeta      lee <carpeta>/<nro>.html y <cod_rh>.html ya descargados
#
#   Reglas
#   - Solo se usa información pública. No se guardan los nombres de los estudiantes de los
#     trabajos dirigidos ni las actividades de jurado o evaluador.
#   - Un producto registrado por varios integrantes (mismo tipo, título y año) cuenta una vez.
#   - Si la página llega vacía o con muchos menos datos que la vez anterior, se conservan
#     los datos anteriores y el script termina con error.
#   R base y jsonlite.
# =====================================================================
URL_G <- "https://scienti.minciencias.gov.co/gruplac/jsp/visualiza/visualizagr.jsp?nro="
URL_C <- "https://scienti.minciencias.gov.co/cvlac/visualizador/generarCurriculoCv.do?cod_rh="
options(timeout = 120)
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
  if (any(grepl("&#[0-9]+;", x))) x <- vapply(x, function(z) {
    for (n in unique(regmatches(z, gregexpr("&#[0-9]+;", z))[[1]])) z <- gsub(n, intToUtf8(as.integer(gsub("\\D", "", n))), z, fixed = TRUE); z }, "", USE.NAMES = FALSE)
  roto <- c("Ã¡" = "á", "Ã©" = "é", "Ã\u00ad" = "í", "Ã³" = "ó", "Ãº" = "ú", "Ã±" = "ñ", "Ã“" = "Ó", "Ã‘" = "Ñ")   # tildes dañadas en ScienTI
  if (any(grepl("Ã", x, fixed = TRUE))) for (r in names(roto)) x <- gsub(r, roto[[r]], x, fixed = TRUE)
  x <- gsub("\U10019F", "ti", x, fixed = TRUE)          # ligadura "ti" que algunos pegan desde un PDF
  x <- gsub("[[:cntrl:]\u00a0]+", " ", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x, perl = TRUE))
}
sin_tilde <- function(x) chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x)
clave <- function(x) gsub("[^A-Z0-9]", "", toupper(sin_tilde(x)))
# ScienTI cambia comillas y guiones por "¿" o "?": ¿texto¿ o ?texto? -> “texto”; palabra ¿ palabra -> palabra – palabra
# Las preguntas de verdad (¿...?) no se tocan.
arreglar_signos <- function(x) {
  x <- gsub("¿{2,}", "¿", x)
  y <- gsub("(^|[\\s(])\\?(?=\\S)([^¿?]*[^¿?\\s])\\?(?![\\p{L}\\d])", "\\1“\\2”", x, perl = TRUE)
  y <- gsub("(?<=\\s)\\?(?=\\s)|(?<=[\\p{L}\\d])\\?(?=[\\p{L}\\d])", "–", y, perl = TRUE)
  y <- gsub("(^|[\\s(])\\?(?=\\S)([^¿?]*[^¿?\\s])\\?(?![\\p{L}\\d])", "\\1“\\2”", y, perl = TRUE)      # otra vez: adentro podía haber guiones dañados
  y <- gsub("(^|[\\s(])¿(\\S[^¿?]*)¿(?![\\p{L}\\d])", "\\1“\\2”", y, perl = TRUE)
  k <- !grepl("?", y, fixed = TRUE)
  z <- gsub("(?<=[^\\s(])\\s?¿\\s?", " – ", y, perl = TRUE)
  z <- sub("\\s*–\\s*$", "", sub("^¿", "", z))
  y <- ifelse(k, z, y)
  y <- gsub("(?<=\\d) ?– ?(?=\\d)", "–", y, perl = TRUE)
  # letras con tilde que se perdieron: GESTI¿N, GU¿A, DISE¿OS (solo palabras seguras)
  y <- gsub("(?<=[CS])I ?– ?N\\b", "IÓN", y, perl = TRUE)
  for (r in list(c("\\bGESTI ?– ?N\\b", "GESTIÓN"), c("\\bGU ?– ?A\\b", "GUÍA"), c("\\bDISE ?– ?O(S?)\\b", "DISEÑO\\1"), c("\\bHIDR ?– ?ULIC", "HIDRÁULIC"), c("\\bR ?– ?GID", "RÍGID")))
    y <- gsub(r[1], r[2], y, perl = TRUE)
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
  d <- data.frame(clase = sub("\\s*:$", "", limpiar(sub("(?s)</(strong|b)>.*", "", f, perl = TRUE))),
             titulo = limpiar(sub("(?s)</?br.*", "", resto, perl = TRUE)),
             detalle = limpiar(sub("(?s)^.*?</?br\\s*/?>", "", resto, perl = TRUE)))
  # en las estrategias pedagógicas (semilleros) el nombre va en negrilla y después solo viene la fecha
  k <- grepl("^desde [A-Z]\\w+ \\d{4} hasta", d$titulo)
  d$detalle[k] <- d$titulo[k]; d$titulo[k] <- d$clase[k]
  d
}
anio_de <- function(d) {
  y <- rep("", length(d))
  for (p in c("Año de inicio: ((?:19|20)\\d{2})", "Año: ((?:19|20)\\d{2})", ", ((?:19|20)\\d{2}) vol", 
              "desde ((?:19|20)\\d{2})-", "^desde \\w+ ((?:19|20)\\d{2})", "hasta \\w+ ((?:19|20)\\d{2})", "Desde \\d+ ((?:19|20)\\d{2})",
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
  # a veces el título del trabajo de grado termina con los nombres de los estudiantes: "TÍTULO. NOMBRE / NOMBRE"
  k <- prod$tipo == "Formación"; prod$titulo[k] <- sub("(*UCP)\\. +(\\p{Lu}+ ){1,4}\\p{Lu}+( / (\\p{Lu}+ ?)+)+$", "", prod$titulo[k], perl = TRUE)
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
descargar <- function(url, minimo = 5000, intentos = 3) {
  f <- tempfile(fileext = ".html")
  for (intento in seq_len(intentos)) {
    e <- tryCatch(download.file(url, f, mode = "wb", quiet = TRUE, method = "libcurl",
                    headers = c("User-Agent" = "Mozilla/5.0 (Grupos de investigacion UPC Aguachica)")),
                  error = function(e) 1L, warning = function(w) 1L)
    if (identical(as.integer(e), 0L) && file.size(f) > minimo) break
    if (intento < intentos) Sys.sleep(20 * intento)
  }
  if (!file.exists(f) || file.size(f) < minimo) stop("ScienTI no respondió")
  f
}
fecha_de <- function(f) as.Date(format(file.mtime(f), "%Y-%m-%d"))     # fecha en que se descargó la página

if (sys.nframe() == 0) {
  source("R/cvlac.R", encoding = "UTF-8")
  arg <- commandArgs(trailingOnly = TRUE)
  traer <- function(url, archivo, ...) if (length(arg)) file.path(arg[1], archivo) else { Sys.sleep(2); descargar(url, ...) }
  g <- leer("grupos.csv"); g <- g[g$activo %in% c("si", "datos") & g$nro != "", ]
  fallos <- character()
  for (i in seq_len(nrow(g))) {
    message(g$sigla[i]); dir <- file.path("datos", g$id[i])
    ok <- tryCatch({
      f <- traer(paste0(URL_G, g$nro[i]), paste0(g$nro[i], ".html"))
      d <- procesar(leer_html(f), fecha_de(f))
      if (!nrow(d$integrantes) || !nrow(d$productos)) stop("la página llegó sin integrantes o sin productos")
      ant <- file.path(dir, "productos.csv")
      if (file.exists(ant) && nrow(d$productos) < 0.7 * nrow(leer(ant)))
        stop("llegaron muchos menos productos que la vez anterior; se conservan los datos anteriores")
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      for (n in names(d)) guardar(d[[n]], file.path(dir, paste0(n, ".csv")))
      TRUE
    }, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
    if (!ok) fallos <- c(fallos, g$sigla[i])

    # hojas de vida de los integrantes actuales
    if (!file.exists(file.path(dir, "productos.csv"))) next
    fi <- leer(file.path(dir, "integrantes.csv")); fi$cod_rh <- sub(".*cod_rh=", "", fi$cvlac)
    ff <- file.path("contenido", g$id[i], "fichas.csv")
    if (file.exists(ff)) { no <- leer(ff); fi <- fi[!fi$cod_rh %in% no$cod_rh[no$publicar == "no"], ] }
    aut <- unique(unlist(strsplit(leer(file.path(dir, "productos.csv"))$autores, ", ")))
    nombres <- structure(clave(aut), pila = unique(toupper(sin_tilde(sub(" .*", "", aut)))))
    dir.create(file.path(dir, "cv"), showWarnings = FALSE)
    viejos <- list.files(file.path(dir, "cv"), "\\.json$", full.names = TRUE)      # ya no son integrantes o no quieren ficha
    unlink(viejos[!sub("\\.json$", "", basename(viejos)) %in% fi$cod_rh])
    malos <- character(); seguidos <- 0
    for (j in seq_len(nrow(fi))) {
      if (seguidos == 5) { message("  ScienTI dejó de responder: se dejan los demás CvLAC como estaban"); malos <- c(malos, fi$nombre[j:nrow(fi)]); break }
      if (length(arg) && !file.exists(file.path(arg[1], paste0(fi$cod_rh[j], ".html")))) next      # no está en la carpeta
      sal <- file.path(dir, "cv", paste0(fi$cod_rh[j], ".json"))
      ok <- tryCatch({
        f <- traer(paste0(URL_C, fi$cod_rh[j]), paste0(fi$cod_rh[j], ".html"), minimo = 2000, intentos = 2)
        cv <- procesar_cv(leer_html(f), fecha_de(f), nombres)
        if (is.null(cv)) { unlink(sal); message("  CvLAC privado, sin ficha: ", fi$nombre[j]) } else {
          if (is.null(cv$productos)) cv$productos <- data.frame()
          if (file.exists(sal) && nrow(cv$productos) < 0.5 * NROW(jsonlite::fromJSON(sal)$productos)) stop("llegaron muchos menos productos que la vez anterior")
          con <- file(sal, open = "w", encoding = "UTF-8"); writeLines(jsonlite::toJSON(cv, pretty = 1), con); close(con)
        }
        seguidos <- 0; TRUE
      }, error = function(e) { message("  ERROR en el CvLAC de ", fi$nombre[j], ": ", conditionMessage(e)); FALSE })
      if (!ok) { malos <- c(malos, fi$nombre[j]); seguidos <- seguidos + 1 }
    }
    message("  CvLAC leídos: ", nrow(fi) - length(malos), " de ", nrow(fi), if (length(malos)) paste0(". Quedan con los datos anteriores: ", paste(malos, collapse = ", ")))
    if (length(malos) > 0.2 * nrow(fi)) fallos <- c(fallos, paste("CvLAC de", g$sigla[i]))   # unos pocos no dan la corrida por fallida
  }
  if (length(fallos)) { message("Sin actualizar: ", paste(fallos, collapse = ", ")); quit(status = 1) }
}
