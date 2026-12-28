# =============================================================================
# Metaanálisis paso a paso con metafor / Meta-analysis step by step with metafor
# (Hernández-Mendo, Morales-Sánchez, Reigal y Rodríguez Medina, 2026)
#
# Aplicación Shiny didáctica, en castellano e inglés. Incluye un ejemplo con
# DATOS SIMULADOS (no deben citarse como resultados) y permite subir datos propios.
#
# Instalación (una sola vez):
#   install.packages(c("shiny", "bslib", "metafor", "readxl"))
#   (readxl solo hace falta para subir archivos de Excel)
# Ejecución: abrir este archivo en RStudio y pulsar "Run App".
# Para abrirla directamente en inglés, añadir ?lang=en a la dirección.
# =============================================================================

library(shiny)
library(bslib)
library(metafor)

# 1. Datos de ejemplo -----------------------------------------------------------
ejemplo <- data.frame(
  muestra    = sprintf("S%02d", 1:15),
  estudio    = c("E01","E01","E02","E03","E04","E04","E05","E06","E07",
                 "E08","E09","E10","E11","E12","E13"),
  pais       = c("Brasil","Brasil","Serbia","Malasia","Canadá","Canadá",
                 "España","Portugal","Portugal","República Checa","China",
                 "España","Grecia","Argentina","Paraguay"),
  n          = c(590, 173, 365, 436, 412, 290, 766, 1148, 239, 243, 526,
                 150, 134, 669, 120),
  alfa       = c(.58, .72, .60, .58, .74, .69, .59, .65, .71, .74, .64,
                 .78, .79, .59, .78),
  items      = 3,
  edad_media = c(14.9, 13.0, 13.8, 16.4, 40.4, 17.4, 13.7, 18.5, 14.4,
                 21.5, 19.8, 26.5, 24.0, 15.2, 16.8),
  formato    = c("papel","papel","papel","papel","online","online","papel",
                 "online","papel","online","papel","online","papel",
                 "online","papel")
)
ejemplo_en <- ejemplo
ejemplo_en$pais <- c("Brazil","Brazil","Serbia","Malaysia","Canada","Canada",
                     "Spain","Portugal","Portugal","Czech Republic","China",
                     "Spain","Greece","Argentina","Paraguay")
ejemplo_en$formato <- ifelse(ejemplo$formato == "papel", "paper", "online")
names(ejemplo_en)[7:8] <- c("mean_age", "format")

# Nombres de las columnas básicas en cada idioma, y variantes que se aceptan
col_es <- c(muestra = "muestra", estudio = "estudio", pais = "pais", n = "n",
            alfa = "alfa", items = "items")
col_en <- c(muestra = "sample", estudio = "study", pais = "country", n = "n",
            alfa = "alpha", items = "items")
sinonimos <- list(
  muestra = c("muestra", "sample", "id"),
  estudio = c("estudio", "study"),
  pais    = c("pais", "country"),
  n       = c("n", "ni", "tamano_muestral", "sample_size"),
  alfa    = c("alfa", "alpha", "alfa_de_cronbach", "cronbach_alpha", "cronbachs_alpha", "cronbach_s_alpha"),
  items   = c("items", "item", "n_items", "numero_de_items", "number_of_items"))

# 2. Lectura y comprobación de archivos -------------------------------------------
# Los errores se devuelven como c(es = ..., en = ...) para mostrarlos en el idioma activo.
fallo <- function(es, en) stop(structure(class = c("dato_invalido", "error", "condition"),
                                         list(message = es, call = NULL, txt = c(es = es, en = en))))
simplifica <- function(x) {
  x <- chartr("áéíóúüñ", "aeiouun", tolower(trimws(x)))
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", x))
}
a_numero <- function(x) {
  if (is.numeric(x)) return(x)
  suppressWarnings(as.numeric(sub(",", ".", trimws(as.character(x)), fixed = TRUE)))
}
vacio <- function(x) is.na(x) | trimws(as.character(x)) %in% c("", "NA")

lee_archivo <- function(ruta, nombre) {
  ext <- tolower(tools::file_ext(nombre))
  nom <- encodeString(nombre, quote = '"')
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE))
      fallo('Para leer Excel falta un paquete. Ejecuta install.packages("readxl") o guarda el archivo como CSV.',
            'A package is needed to read Excel files. Run install.packages("readxl") or save the file as CSV.')
    d <- tryCatch(as.data.frame(readxl::read_excel(ruta, .name_repair = "minimal")), error = function(e)
      fallo("No se ha podido abrir el archivo de Excel.", "The Excel file could not be opened."))
    lectura <- sprintf("as.data.frame(readxl::read_excel(%s))", nom)
  } else if (ext %in% c("csv", "txt", "tsv")) {
    bytes <- readBin(ruta, "raw", file.size(ruta))
    if (any(bytes == as.raw(0)))
      fallo("El archivo no es un CSV de texto. Guárdalo como CSV UTF-8.", "The file is not a plain-text CSV. Save it as CSV UTF-8.")
    bom <- length(bytes) > 3 && identical(bytes[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
    txt <- rawToChar(if (bom) bytes[-(1:3)] else bytes)
    latin <- !validUTF8(txt)
    if (latin) txt <- iconv(txt, "windows-1252", "UTF-8", sub = "?") else Encoding(txt) <- "UTF-8"
    cab <- strsplit(txt, "\r\n|\r|\n")[[1]][1]
    if (is.na(cab)) fallo("El archivo está vacío.", "The file is empty.")
    cuenta <- vapply(c(";", ",", "\t"), function(s) lengths(regmatches(cab, gregexpr(s, cab, fixed = TRUE))), 0L)
    sep <- c(";", ",", "\t")[which.max(cuenta)]
    d <- tryCatch(read.table(text = txt, sep = sep, header = TRUE, quote = '"', colClasses = "character",
                             check.names = FALSE, comment.char = "", fill = TRUE, encoding = "UTF-8"),
                  error = function(e) fallo("No se ha podido leer el archivo. Comprueba que la primera fila contiene los nombres de las columnas.",
                                            "The file could not be read. Check that the first row contains the column names."))
    coma <- sep != "," && any(grepl("^\\s*-?[0-9]*,[0-9]+\\s*$", unlist(d)))
    lectura <- sprintf("read.csv(%s, sep = %s%s%s)", nom, encodeString(sep, quote = '"'),
                       if (coma) ', dec = ","' else "",
                       if (bom) ', fileEncoding = "UTF-8-BOM"' else if (latin) ', fileEncoding = "windows-1252"' else "")
  } else fallo("Formato no admitido. Sube un archivo .csv o .xlsx.", "Unsupported format. Upload a .csv or .xlsx file.")
  
  # Se quitan filas y columnas vacías
  if (ncol(d)) d <- d[, !(names(d) %in% c("", NA) & vapply(d, function(x) all(vacio(x)), NA)), drop = FALSE]
  if (nrow(d) && ncol(d)) d <- d[!apply(vapply(d, vacio, logical(nrow(d))) |> matrix(nrow = nrow(d)), 1, all), , drop = FALSE]
  if (!nrow(d)) fallo("El archivo no contiene filas de datos.", "The file contains no data rows.")
  names(d) <- make.names(names(d), unique = TRUE)
  
  # Se identifican las columnas básicas
  s <- simplifica(gsub(".", "_", names(d), fixed = TRUE))
  origen <- list()
  for (k in names(sinonimos)) {
    j <- match(sinonimos[[k]], s); j <- j[!is.na(j)]
    if (length(j)) origen[[k]] <- names(d)[j[1]]
  }
  faltan <- setdiff(c("muestra", "n", "alfa", "items"), names(origen))
  if (length(faltan))
    fallo(paste0("Faltan columnas obligatorias: ", paste(col_es[faltan], collapse = ", "), ". Columnas encontradas: ", paste(names(d), collapse = ", "), "."),
          paste0("Required columns are missing: ", paste(col_en[faltan], collapse = ", "), ". Columns found: ", paste(names(d), collapse = ", "), "."))
  otras <- setdiff(names(d), unlist(origen))
  r <- setNames(d[unlist(origen)], names(origen))
  
  # Se comprueban los valores. "fila" cuenta desde la primera fila de datos.
  filas <- function(x) { w <- which(x); paste0(paste(head(w, 8), collapse = ", "), if (length(w) > 8) "...") }
  revisa <- function(k, mal, es, en) if (any(mal))
    fallo(sprintf("Columna «%s», fila(s) de datos %s: %s", origen[[k]], filas(mal), es),
          sprintf("Column \u201c%s\u201d, data row(s) %s: %s", origen[[k]], filas(mal), en))
  revisa("muestra", vacio(r$muestra), "falta el identificador.", "the identifier is missing.")
  for (k in c("n", "alfa", "items")) {
    r[[k]] <- a_numero(r[[k]])
    revisa(k, is.na(r[[k]]), "falta el valor o no es un número.", "the value is missing or is not a number.")
  }
  revisa("alfa", r$alfa >= 1 | r$alfa <= -1, "el alfa debe ser menor que 1 (por ejemplo, 0.78 y no 78).", "alpha must be below 1 (for example, 0.78 rather than 78).")
  revisa("n", r$n < 4 | r$n %% 1 != 0, "n debe ser un número entero de 4 o más, sin separador de miles.", "n must be a whole number of 4 or more, with no thousands separator.")
  revisa("items", r$items < 2 | r$items %% 1 != 0, "el número de ítems debe ser un entero de 2 o más.", "the number of items must be a whole number of 2 or more.")
  if (nrow(r) < 4) fallo("Hacen falta al menos 4 muestras.", "At least 4 samples are needed.")
  r$muestra <- trimws(as.character(r$muestra))
  if (anyDuplicated(r$muestra)) {
    rep <- paste(unique(r$muestra[duplicated(r$muestra)]), collapse = ", ")
    fallo(paste0("Hay identificadores de muestra repetidos: ", rep, ". Cada fila necesita uno distinto."),
          paste0("Some sample identifiers are repeated: ", rep, ". Each row needs a different one."))
  }
  if (!is.null(r$estudio)) {
    revisa("estudio", vacio(r$estudio), "falta el estudio.", "the study is missing.")
    r$estudio <- trimws(as.character(r$estudio))
  }
  if (!is.null(r$pais)) { r$pais <- trimws(as.character(r$pais)); r$pais[vacio(r$pais)] <- NA }
  for (o in otras) {
    x <- d[[o]]; x[vacio(x)] <- NA
    num <- a_numero(x)
    r[[paste0("mod_", o)]] <- if (all(is.na(num) == is.na(x))) num else trimws(as.character(x))
  }
  rownames(r) <- NULL
  list(datos = r, origen = origen, lectura = lectura, nombre = nombre, propio = TRUE)
}
del_ejemplo <- function(d, en) {
  basicas <- names(col_es)
  names(d)[!names(d) %in% basicas] <- paste0("mod_", names(d)[!names(d) %in% basicas])
  list(datos = d, origen = as.list(if (en) col_en else col_es), propio = FALSE,
       nombre = if (en) "example_data.csv" else "datos_ejemplo.csv",
       lectura = if (en) 'read.csv("example_data.csv", fileEncoding = "UTF-8-BOM")'
       else 'read.csv2("datos_ejemplo.csv", fileEncoding = "UTF-8-BOM")')
}
# Plantilla: en castellano, con ; y coma decimal, que es lo que espera Excel en España
escribe_plantilla <- function(archivo, en) {
  d <- if (en) ejemplo_en else ejemplo
  b <- if (en) col_en else col_es
  names(d)[match(names(b), names(d))] <- b
  con <- file(archivo, "wb"); on.exit(close(con))
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  tx <- capture.output(if (en) write.csv(d, row.names = FALSE, quote = FALSE) else write.csv2(d, row.names = FALSE, quote = FALSE))
  writeBin(charToRaw(paste0(enc2utf8(paste(tx, collapse = "\r\n")), "\r\n")), con)
}
# Columnas que pueden servir como moderadores
candidatas <- function(d, tipo) {
  m <- grep("^mod_", names(d), value = TRUE)
  ok <- vapply(m, function(v) {
    u <- length(unique(na.omit(d[[v]])))
    if (tipo == "cont") is.numeric(d[[v]]) && u >= 3 else u >= 2 && u <= 6 && (!is.numeric(d[[v]]) || u <= 3)
  }, NA)
  sub("^mod_", "", m[ok])
}

# 3. Funciones auxiliares -----------------------------------------------------------
f1 <- function(x) formatC(x, format = "f", digits = 1)
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(round(x, 3) + 0, format = "f", digits = 3)
fp <- function(p) ifelse(p < .001, "p < 0.001", paste("p =", f3(p)))
fpt <- function(p) ifelse(p < .001, "< 0.001", f3(p))
bonito <- function(x) gsub("[._]+", " ", x)
alfa_de <- function(m, ...) predict(m, transf = transf.iabt, ...)
r2 <- function(m) if (is.null(m$R2) || is.na(m$R2)) NA else m$R2
fr2 <- function(x) ifelse(is.na(x), "\u2013", paste0(formatC(x, format = "f", digits = 0), "%"))
# Párrafo con formato; escapa los textos que vienen del archivo del usuario
H <- function(fmt, ...) {
  a <- lapply(list(...), function(x) if (is.character(x)) htmltools::htmlEscape(x) else x)
  p(HTML(do.call(sprintf, c(list(fmt), a))))
}

# Textos en dos idiomas: ambos están en la página y el CSS muestra el activo
strong <- function(...) tags$strong(..., .noWS = "outside")
em     <- function(...) tags$em(..., .noWS = "outside")
code   <- function(...) tags$code(..., .noWS = "outside")
B  <- function(es, en) tagList(span(class = "i-es", lang = "es", es, .noWS = c("outside", "inside")),
                               span(class = "i-en", lang = "en", en, .noWS = c("outside", "inside")))
BB <- function(es, en) tagList(div(class = "i-es", lang = "es", es), div(class = "i-en", lang = "en", en))
P  <- function(es, en) BB(p(es), p(en))
lista <- function(...) tags$ul(lapply(list(...), tags$li))
def <- function(t, ...) tagList(strong(t), ": ", ...)

bloque <- function(titulo, ..., clase = "") div(class = paste("bloque", clase), h3(titulo), ...)
que       <- function(...) bloque(B("Qué se hace", "What this step does"), ...)
porque    <- function(...) bloque(B("Por qué", "Why"), ...)
codigo    <- function(id) bloque(B("Código", "Code"), verbatimTextOutput(id))
resultado <- function(...) bloque(B("Resultado", "Result"), ...)
interpreta <- function(...) bloque(B("Cómo se interpreta", "How to interpret it"), ..., clase = "interpreta")
errorf    <- function(es, en) bloque(B("Error frecuente", "Common mistake"), P(es, en), clase = "cuidado")
cabecera <- function(num, titulo, pregunta) div(class = "cabecera",
                                                if (!is.null(num)) div(class = "num", B("Paso ", "Step "), " ", num), h2(titulo), p(class = "pregunta", pregunta))
tabla <- function(id) div(class = "tabla-scroll", tableOutput(id))
salida_r <- function(id) tags$details(tags$summary(B("Ver la salida completa de R", "Show the full R output")), verbatimTextOutput(id))
si_hay <- function(id, ...) tagList(uiOutput(paste0("aviso", id)), conditionalPanel(paste0("output.hay", id), ...))
boton_png <- function(id) downloadButton(id, B("Descargar PNG", "Download PNG"), class = "btn-sm btn-outline-primary")

pasos <- list(
  inicio = B("Inicio", "Home"), propios = B("Usar mis datos", "Use my data"),
  p1 = B("1. Datos", "1. Data"), p2 = B("2. Tamaño del efecto", "2. Effect size"),
  p3 = B("3. Modelo global", "3. Overall model"), p4 = B("4. Heterogeneidad", "4. Heterogeneity"),
  p5a = B("5a. Moderador continuo", "5a. Continuous moderator"),
  p5b = B("5b. Moderador categórico", "5b. Categorical moderator"),
  p5c = B("5c. Ambos moderadores", "5c. Both moderators"),
  p6 = B("6. Gráfico de bosque", "6. Forest plot"), p7 = B("7. Sesgo de publicación", "7. Publication bias"),
  p8 = B("8. Sensibilidad", "8. Sensitivity"), p9 = B("9. Dependencia", "9. Dependence"),
  fin = B("Resumen", "Summary"))

css <- "
body:not(.en) .i-en, body.en .i-es{display:none!important}
.barra{display:flex;flex-wrap:wrap;gap:.3rem 1.5rem;align-items:center;justify-content:space-between;width:100%;padding:.8rem 1.5rem;border-bottom:1px solid #dde3e5}
.btn .fa-download,.btn svg{margin-right:.45rem}
.shiny-file-input-progress .progress-bar{font-size:0}
.shiny-file-input-progress{height:.4rem}
.barra .tit{font-size:1.15rem;line-height:1.3}
.barra .cita{font-size:.88rem;color:#4a5b62}
.barra .form-group{margin:0;width:auto}
.barra .shiny-options-group{display:flex;gap:1rem}
.barra .radio-inline,.barra .form-check-inline{margin:0;font-size:.95rem;white-space:nowrap}
.pasos a{display:block;padding:.32rem .7rem;border-left:3px solid #d5dde0;color:#33454d;text-decoration:none;font-size:.94rem}
.pasos a:hover{background:#eaf1f2}
.pasos a.activo{border-left-color:#0b6470;background:#e0edef;color:#084a53;font-weight:600}
.fuente{font-size:.88rem;background:#f4f6f7;border-radius:6px;padding:.5rem .7rem;overflow-wrap:anywhere}
.contenido{max-width:900px;margin:0 auto;padding-bottom:1rem}
.cabecera{margin-bottom:1.4rem}
.cabecera .num{color:#0b6470;font-weight:600}
.cabecera h2{font-size:1.75rem;margin:.1rem 0 .3rem}
.pregunta{font-size:1.12rem;color:#4a5b62;margin:0}
.bloque{margin-bottom:1.6rem}
.bloque h3{font-size:1.12rem;font-weight:600;margin-bottom:.5rem}
.interpreta{background:#e8f2f3;border-radius:8px;padding:1rem 1.2rem .5rem}
.cuidado{background:#fdf3e1;border-radius:8px;padding:1rem 1.2rem .5rem}
.malo{background:#fbe9e7;border-radius:8px;padding:1rem 1.2rem .2rem;margin-bottom:1.2rem}
.bueno{background:#e5f3e8;border-radius:8px;padding:1rem 1.2rem .2rem;margin-bottom:1.2rem}
.contenido pre{background:#f4f6f7;border:1px solid #dde3e5;border-radius:6px;padding:.8rem 1rem;font-size:.84rem;white-space:pre;overflow-x:auto}
.tabla-scroll{overflow-x:auto}
.tabla-scroll table{font-size:.92rem;font-variant-numeric:tabular-nums}
.formula{font-family:Georgia,serif;font-size:1.12rem;margin:.5rem 0 .8rem}
details{margin-bottom:1.6rem} summary{cursor:pointer;color:#0b6470;margin-bottom:.5rem}
.navega{display:flex;justify-content:space-between;border-top:1px solid #dde3e5;padding-top:1rem;max-width:900px;margin:0 auto 2rem}
.aviso{font-size:.88rem;color:#5b6a70}
"
js <- "
Shiny.addCustomMessageHandler('paso', function(id){
  document.querySelectorAll('.pasos a').forEach(function(a){ a.classList.toggle('activo', a.id === 'ir_' + id); });
  document.getElementById('ant').disabled = (id === 'inicio');
  document.getElementById('sig').disabled = (id === 'fin');
  window.scrollTo(0,0);
  var m = document.querySelector('.main'); if (m) m.scrollTop = 0;
});
Shiny.addCustomMessageHandler('idioma', function(l){
  document.body.classList.toggle('en', l === 'en');
  document.documentElement.lang = l;
  document.title = l === 'en' ? 'Meta-analysis step by step' : 'Metaanálisis paso a paso';
});
"
fila_col <- function(nombre, oblig, es, en) tags$tr(tags$td(nombre), tags$td(if (oblig) B("Sí", "Yes") else "No"), tags$td(B(es, en)))

# 4. Interfaz -----------------------------------------------------------------------
ui <- page_sidebar(
  title = div(class = "barra",
              div(div(class = "tit", B("Metaanálisis paso a paso con metafor", "Meta-analysis step by step with metafor")),
                  div(class = "cita", B("(Hernández-Mendo, Morales-Sánchez, Reigal y Rodríguez Medina, 2026)",
                                        "(Hernández-Mendo, Morales-Sánchez, Reigal, & Rodríguez Medina, 2026)"))),
              radioButtons("lang", NULL, c("Castellano" = "es", "English" = "en"), inline = TRUE, width = "auto")),
  window_title = "Metaanálisis paso a paso",
  lang = "es", fillable = FALSE,
  theme = bs_theme(version = 5, primary = "#0b6470",
                   base_font = "system-ui, -apple-system, 'Segoe UI', sans-serif",
                   code_font = "Menlo, Consolas, monospace"),
  tags$head(tags$style(HTML(css)), tags$script(HTML(js))),
  sidebar = sidebar(width = 300,
                    div(class = "pasos", lapply(names(pasos), function(i)
                      actionLink(paste0("ir_", i), pasos[[i]], class = if (i == "inicio") "activo"))),
                    uiOutput("fuente"),
                    strong(B("Experimenta", "Experiment")),
                    p(class = "aviso", style = "margin:0", B("Estos cambios se aplican a todos los pasos.", "These changes apply to every step.")),
                    selectizeInput("excluir", B("Excluir muestras", "Exclude samples"), choices = NULL, multiple = TRUE,
                                   options = list(plugins = list("remove_button"))),
                    selectInput("cont", B("Moderador continuo", "Continuous moderator"), choices = c("\u2014" = ".ninguno")),
                    selectInput("cat", B("Moderador categórico", "Categorical moderator"), choices = c("\u2014" = ".ninguno")),
                    selectInput("metodo", B("Estimador de tau²", "tau² estimator"),
                                c("REML" = "REML", "DerSimonian-Laird (DL)" = "DL", "Paule-Mandel (PM)" = "PM", "ML" = "ML")),
                    checkboxInput("knha", B("Corrección de Knapp-Hartung", "Knapp-Hartung correction"), TRUE),
                    actionButton("reset", B("Restablecer opciones", "Reset options"), class = "btn-sm btn-outline-primary")),
  
  div(class = "contenido", navset_hidden(id = "paso",
                                         nav_panel_hidden("inicio",
                                                          cabecera(NULL, B("¿Qué fiabilidad tiene una escala cuando se usa en muchos estudios?", "How reliable is a scale when it is used across many studies?"),
                                                                   B("Un metaanálisis combina los resultados de varios estudios para responder a una misma pregunta.", "A meta-analysis combines the results of several studies to answer the same question.")),
                                                          bloque(B("El ejemplo", "The example"),
                                                                 P("La subescala de regulación introyectada de la Sport Motivation Scale-II tiene 3 ítems. Cada vez que un estudio la aplica, obtiene un alfa de Cronbach distinto. El alfa va normalmente de 0 a 1 e indica hasta qué punto los ítems son consistentes entre sí; por convención, 0.70 suele tomarse como mínimo aceptable.",
                                                                   "The introjected regulation subscale of the Sport Motivation Scale-II has 3 items. Each study that uses it obtains a different Cronbach's alpha. Alpha usually ranges from 0 to 1 and shows how consistent the items are with one another; by convention, 0.70 is often taken as the minimum acceptable value."),
                                                                 BB(tagList(p("Aquí se combinan 15 muestras para responder a tres preguntas:"),
                                                                            tags$ol(tags$li("¿Cuál es el alfa medio?"), tags$li("¿Cuánto varía de una muestra a otra?"), tags$li("¿Qué características de las muestras explican esa variación?")),
                                                                            p("Este tipo de metaanálisis se llama ", em("generalización de la fiabilidad"), ".")),
                                                                    tagList(p("Here, 15 samples are combined to answer three questions:"),
                                                                            tags$ol(tags$li("What is the average alpha?"), tags$li("How much does it vary from one sample to another?"), tags$li("Which sample characteristics explain that variation?")),
                                                                            p("This type of meta-analysis is called ", em("reliability generalization"), ".")))),
                                                          bloque(B("Cómo usar la aplicación", "How to use the app"), BB(
                                                            lista("Avanza por los pasos con la lista de la izquierda o con los botones del final de cada página.",
                                                                  "Cada paso explica qué se hace y por qué, y muestra el código, el resultado y su interpretación.",
                                                                  tagList("En ", strong("Experimenta"), " puedes excluir muestras, elegir los moderadores o cambiar el método. Todo se actualiza."),
                                                                  tagList("En ", strong("Usar mis datos"), " puedes subir tu propio archivo y repetir todo el análisis con él.")),
                                                            lista("Move through the steps with the list on the left or the buttons at the bottom of each page.",
                                                                  "Each step explains what is done and why, and shows the code, the result and how to interpret it.",
                                                                  tagList("Under ", strong("Experiment"), " you can exclude samples, choose the moderators or change the method. Everything updates."),
                                                                  tagList("Under ", strong("Use my data"), " you can upload your own file and run the whole analysis on it.")))),
                                                          bloque(B("Los datos del ejemplo son simulados", "The example data are simulated"), clase = "cuidado",
                                                                 P("Los valores se han creado con fines didácticos. No son resultados de la literatura y no deben citarse como tales.",
                                                                   "The values were created for teaching purposes. They are not results from the literature and must not be cited as such."))),
                                         
                                         nav_panel_hidden("propios",
                                                          cabecera(NULL, B("Usar mis datos", "Use my data"),
                                                                   B("Sube una tabla con los alfas de Cronbach de tus estudios y repite todos los pasos.", "Upload a table with the Cronbach's alphas from your studies and run every step on it.")),
                                                          bloque(B("1. Descarga el archivo de ejemplo", "1. Download the example file"),
                                                                 P("Tiene la estructura necesaria. Ábrelo en Excel, sustituye las filas por las tuyas y guárdalo como CSV o como libro de Excel (.xlsx).",
                                                                   "It has the required structure. Open it in Excel, replace the rows with your own and save it as CSV or as an Excel workbook (.xlsx)."),
                                                                 downloadButton("plantilla", B("Descargar datos_ejemplo.csv", "Download example_data.csv"), class = "btn-outline-primary")),
                                                          bloque(B("2. Comprueba las columnas", "2. Check the columns"),
                                                                 P("Una fila por muestra y los nombres de las columnas en la primera fila. El orden no importa, y se aceptan los nombres en los dos idiomas.",
                                                                   "One row per sample, with the column names in the first row. The order does not matter, and names are accepted in either language."),
                                                                 div(class = "tabla-scroll", tags$table(class = "table",
                                                                                                        tags$thead(tags$tr(tags$th(B("Columna", "Column")), tags$th(B("Obligatoria", "Required")), tags$th(B("Contenido", "Content")))),
                                                                                                        tags$tbody(
                                                                                                          fila_col(B("muestra", "sample"), TRUE, "Identificador distinto en cada fila.", "Identifier, different in every row."),
                                                                                                          fila_col("n", TRUE, "Tamaño muestral, sin separador de miles.", "Sample size, with no thousands separator."),
                                                                                                          fila_col(B("alfa", "alpha"), TRUE, "Alfa de Cronbach, por ejemplo 0.78 o 0,78.", "Cronbach's alpha, for example 0.78."),
                                                                                                          fila_col("items", TRUE, "Número de ítems de la escala en esa muestra.", "Number of items in the scale for that sample."),
                                                                                                          fila_col(B("estudio", "study"), FALSE, "Estudio del que procede. Hace falta para el paso 9.", "Study the sample comes from. Needed for step 9."),
                                                                                                          fila_col(B("pais", "country"), FALSE, "Aparece en las etiquetas del gráfico de bosque.", "Shown in the forest plot labels."),
                                                                                                          fila_col(B("Otras, con el nombre que quieras", "Any others, with any name"), FALSE,
                                                                                                                   "Posibles moderadores: columnas numéricas (edad, año...) o de texto con 2 a 6 categorías (formato, sexo...). Las celdas vacías se admiten.",
                                                                                                                   "Possible moderators: numeric columns (age, year...) or text columns with 2 to 6 categories (format, sex...). Empty cells are allowed.")))),
                                                                 P("Todas las filas deben referirse a la misma escala o subescala. Hacen falta al menos 4 muestras; para estudiar moderadores o sesgo de publicación se recomiendan 10 o más.",
                                                                   "All rows must refer to the same scale or subscale. At least 4 samples are needed; 10 or more are recommended for studying moderators or publication bias.")),
                                                          bloque(B("3. Sube tu archivo", "3. Upload your file"),
                                                                 fileInput("archivo", NULL, accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"), width = "100%",
                                                                           buttonLabel = B("Elegir archivo", "Choose file"), placeholder = "CSV / XLSX"),
                                                                 textInput("escala", B("Nombre de la escala (opcional, para el gráfico)", "Scale name (optional, for the plot)"), width = "100%"),
                                                                 uiOutput("estado"),
                                                                 p(class = "aviso", B("La aplicación no guarda el archivo: solo se usa mientras está abierta.", "The app does not keep the file: it is only used while the app is open.")))),
                                         
                                         nav_panel_hidden("p1",
                                                          cabecera(1, B("Datos", "Data"), B("¿Qué información hace falta de cada estudio?", "What information is needed from each study?")),
                                                          que(BB(p("Se prepara una tabla con una fila por muestra. Para combinar alfas hacen falta tres datos: el ", strong("alfa"), ", el ", strong("tamaño muestral (n)"), " y el ", strong("número de ítems"), ". Las demás características se recogen porque podrían explicar las diferencias; son los ", strong("moderadores"), "."),
                                                                 p("A table is prepared with one row per sample. Combining alphas requires three values: the ", strong("alpha"), ", the ", strong("sample size (n)"), " and the ", strong("number of items"), ". Other characteristics are recorded because they might explain the differences; these are the ", strong("moderators"), "."))),
                                                          bloque(B("Por qué una fila por muestra", "Why one row per sample"),
                                                                 P("Un estudio puede aportar más de una muestra. Por eso se guardan por separado la muestra y el estudio; en el paso 9 se comprueba si esto afecta al resultado.",
                                                                   "A study can contribute more than one sample, so sample and study are recorded separately. Step 9 checks whether this affects the result.")),
                                                          codigo("c1"), resultado(tabla("t1")), interpreta(uiOutput("i1"))),
                                         
                                         nav_panel_hidden("p2",
                                                          cabecera(2, B("Tamaño del efecto", "Effect size"), B("¿Cómo se ponen los alfas en una escala que permita combinarlos?", "How are alphas put on a scale that allows them to be combined?")),
                                                          que(P("Se transforma cada alfa con la fórmula de Bonett (2002) y se calcula su varianza:", "Each alpha is transformed with Bonett's (2002) formula and its variance is calculated:"),
                                                              div(class = "formula", HTML("y = &minus;ln(1 &minus; &alpha;) &emsp;&emsp; v = 2k / [(k &minus; 1)(n &minus; 2)]")),
                                                              P("donde k es el número de ítems y n, el tamaño muestral.", "where k is the number of items and n is the sample size.")),
                                                          porque(P("El alfa no puede pasar de 1, así que su distribución es asimétrica, sobre todo con valores altos. La transformación la acerca a la normal, que es lo que supone el modelo. La varianza mide la imprecisión: cuanto mayor es la muestra, menor es la varianza y más peso tendrá en el metaanálisis.",
                                                                   "Alpha cannot exceed 1, so its distribution is skewed, especially at high values. The transformation brings it closer to the normal distribution, which the model assumes. The variance measures imprecision: the larger the sample, the smaller its variance and the more weight it has in the meta-analysis.")),
                                                          codigo("c2"), resultado(tabla("t2")),
                                                          bloque(B("Pruébalo", "Try it"), P("Cambia los valores y observa cómo responden la transformación y el intervalo de confianza.", "Change the values and see how the transformation and the confidence interval respond."),
                                                                 layout_columns(col_widths = c(4, 4, 4),
                                                                                sliderInput("s_alfa", B("Alfa", "Alpha"), .30, .95, .70, .01, ticks = FALSE),
                                                                                sliderInput("s_n", B("Tamaño muestral", "Sample size"), 30, 1200, 200, 10, ticks = FALSE, sep = ""),
                                                                                sliderInput("s_k", B("Número de ítems", "Number of items"), 2, 20, 3, 1, ticks = FALSE)), uiOutput("calc")),
                                                          interpreta(BB(p("Un valor transformado mayor corresponde a un alfa mayor. Estos valores solo se usan para calcular; al final los resultados se devuelven a la escala del alfa con ", code("transf.iabt"), "."),
                                                                        p("A higher transformed value corresponds to a higher alpha. These values are only used for the calculations; the results are converted back to the alpha scale with ", code("transf.iabt"), ".")))),
                                         
                                         nav_panel_hidden("p3",
                                                          cabecera(3, B("Modelo de efectos aleatorios", "Random-effects model"), B("¿Cuál es el alfa medio?", "What is the average alpha?")),
                                                          que(P("Se calcula una media ponderada de los alfas transformados. El peso de cada muestra es 1 / (v + tau²): depende de su imprecisión (v) y de cuánto difieren las muestras entre sí (tau²).",
                                                                "A weighted average of the transformed alphas is calculated. The weight of each sample is 1 / (v + tau²): it depends on its imprecision (v) and on how much the samples differ from one another (tau²).")),
                                                          bloque(B("Por qué efectos aleatorios", "Why random effects"),
                                                                 P("Las muestras suelen diferir en población, contexto y procedimiento, así que no es razonable suponer que todas comparten un mismo alfa verdadero. El modelo de efectos aleatorios supone que los alfas verdaderos varían y estima su media.",
                                                                   "Samples usually differ in population, context and procedure, so it is not reasonable to assume that they all share the same true alpha. The random-effects model assumes that the true alphas vary and estimates their mean.")),
                                                          bloque(B("Las dos opciones del código", "The two options in the code"), BB(
                                                            lista(def("method", "cómo se estima tau². REML es una opción muy recomendada."),
                                                                  def("test", "con «knha» se aplica la corrección de Knapp-Hartung, que tiene en cuenta que tau² es una estimación y suele dar intervalos más realistas con pocos estudios. Con «z» no se aplica.")),
                                                            lista(def("method", "how tau² is estimated. REML is widely recommended."),
                                                                  def("test", "\u201cknha\u201d applies the Knapp-Hartung correction, which allows for tau² being an estimate and usually gives more realistic intervals when there are few studies. \u201cz\u201d does not apply it.")))),
                                                          codigo("c3"), resultado(tabla("t3")), salida_r("r3"), interpreta(uiOutput("i3")),
                                                          errorf(tagList("Confundir los dos intervalos. El de confianza (IC) dice con qué precisión se conoce la ", strong("media"), ". El de predicción (IP) dice dónde cabría esperar el alfa verdadero de una ", strong("nueva muestra"), ", y es más ancho cuando hay heterogeneidad."),
                                                                 tagList("Mixing up the two intervals. The confidence interval (CI) shows how precisely the ", strong("mean"), " is known. The prediction interval (PI) shows where the true alpha of a ", strong("new sample"), " could be expected, and it is wider when there is heterogeneity."))),
                                         
                                         nav_panel_hidden("p4",
                                                          cabecera(4, B("Heterogeneidad", "Heterogeneity"), B("¿Varían los alfas más de lo que se esperaría por azar?", "Do the alphas vary more than would be expected by chance?")),
                                                          que(P("Se obtienen tres medidas complementarias:", "Three complementary measures are obtained:"), BB(
                                                            lista(def("Q", "contrasta si todas las muestras comparten el mismo alfa verdadero."),
                                                                  def("I²", "porcentaje de la variabilidad total que se atribuye a diferencias reales y no al error de muestreo."),
                                                                  def("tau²", "varianza de los alfas verdaderos, en la escala transformada.")),
                                                            lista(def("Q", "tests whether all samples share the same true alpha."),
                                                                  def("I²", "percentage of the total variability attributed to real differences rather than sampling error."),
                                                                  def("tau²", "variance of the true alphas, on the transformed scale.")))),
                                                          porque(P("Si la heterogeneidad es alta, el alfa medio describe mal a cada muestra concreta, y conviene buscar qué explica las diferencias.",
                                                                   "When heterogeneity is high, the average alpha is a poor description of any particular sample, and it is worth looking for what explains the differences.")),
                                                          codigo("c4"), resultado(tabla("t4")), interpreta(uiOutput("i4")),
                                                          errorf("Leer I² como la magnitud de las diferencias. Es una proporción: con muestras muy grandes puede ser alta aunque los alfas se parezcan. Para saber cuánto varían, mira el intervalo de predicción.",
                                                                 "Reading I² as the size of the differences. It is a proportion: with very large samples it can be high even if the alphas are similar. To see how much they vary, look at the prediction interval.")),
                                         
                                         nav_panel_hidden("p5a",
                                                          cabecera("5a", B("Moderador continuo", "Continuous moderator"), uiOutput("preg5a", inline = TRUE)),
                                                          si_hay("5a",
                                                                 que(P("Una metarregresión: una regresión en la que cada caso es una muestra, ponderada por su precisión. El R² indica qué proporción de tau² explica el moderador.",
                                                                       "A meta-regression: a regression in which each case is a sample, weighted by its precision. R² shows the proportion of tau² explained by the moderator.")),
                                                                 codigo("c5a"),
                                                                 resultado(plotOutput("g5a", height = "430px"),
                                                                           p(class = "aviso", B("Cada círculo es una muestra; los mayores tienen más peso. La línea es el alfa estimado y la banda, su IC del 95%.", "Each circle is a sample; larger circles have more weight. The line is the estimated alpha and the band is its 95% CI.")), tabla("t5a")),
                                                                 bloque(B("Calcula el alfa estimado para un valor", "Calculate the estimated alpha for a value"), sliderInput("valor", uiOutput("lab_valor", inline = TRUE), 13, 41, 25, 1, sep = "", ticks = FALSE), uiOutput("pred_valor")),
                                                                 salida_r("r5a"),
                                                                 bloque(B("Diagnóstico: ¿depende de una sola muestra?", "Diagnosis: does it depend on a single sample?"),
                                                                        P("La distancia de Cook mide cuánto cambiaría el modelo al quitar cada muestra. Aquí se repite el análisis sin la más influyente.", "Cook's distance measures how much the model would change if each sample were removed. Here the analysis is repeated without the most influential one."), tabla("t5inf")),
                                                                 interpreta(uiOutput("i5a")),
                                                                 errorf("Aplicar el resultado a personas. La relación es entre muestras: no demuestra que el moderador influya en cada persona, ni que sea la causa.",
                                                                        "Applying the result to individuals. The relationship is between samples: it does not show that the moderator affects each person, or that it is the cause."))),
                                         
                                         nav_panel_hidden("p5b",
                                                          cabecera("5b", B("Moderador categórico", "Categorical moderator"), uiOutput("preg5b", inline = TRUE)),
                                                          si_hay("5b",
                                                                 que(uiOutput("que5b")), codigo("c5b"), resultado(tabla("t5b")), salida_r("r5b"), interpreta(uiOutput("i5b")),
                                                                 errorf("Concluir que los grupos son iguales porque p > 0.05. Con pocas muestras, el análisis puede no detectar una diferencia que existe.",
                                                                        "Concluding that the groups are equal because p > 0.05. With few samples, the analysis may miss a difference that exists."))),
                                         
                                         nav_panel_hidden("p5c",
                                                          cabecera("5c", B("Ambos moderadores", "Both moderators"), B("¿Se mantiene cada efecto al tener en cuenta el otro?", "Does each effect hold when the other is taken into account?")),
                                                          si_hay("5c",
                                                                 que(P("Se incluyen los dos moderadores en el mismo modelo. Cada coeficiente indica el efecto de uno manteniendo constante el otro.", "Both moderators are included in the same model. Each coefficient shows the effect of one while the other is held constant.")),
                                                                 porque(uiOutput("porque5c")), codigo("c5c"), resultado(tabla("t5c")), salida_r("r5c"), interpreta(uiOutput("i5c")),
                                                                 errorf("Incluir demasiados moderadores. Una regla orientativa pide unas 10 muestras por moderador; con menos, el modelo es solo exploratorio.",
                                                                        "Including too many moderators. A rule of thumb asks for about 10 samples per moderator; with fewer, the model is only exploratory."))),
                                         
                                         nav_panel_hidden("p6",
                                                          cabecera(6, B("Gráfico de bosque", "Forest plot"), B("¿Cómo se ve todo el metaanálisis de un vistazo?", "What does the whole meta-analysis look like at a glance?")),
                                                          que(P("Se representa cada muestra con su alfa y su IC, y debajo el resultado global.", "Each sample is shown with its alpha and CI, with the overall result below.")),
                                                          resultado(plotOutput("g6", height = "auto"), boton_png("d6")),
                                                          bloque(B("Cómo se lee", "How to read it"), clase = "interpreta", BB(
                                                            lista(def("Cuadrado", "alfa de la muestra. Cuanto mayor, más peso."), def("Línea horizontal", "su IC del 95%. Cuanto más corta, más precisión."),
                                                                  def("Rombo", "alfa medio; su anchura es el IC."), def("Línea discontinua del rombo", "intervalo de predicción."), def("Línea vertical", "criterio convencional de 0.70.")),
                                                            lista(def("Square", "the sample's alpha. The larger it is, the more weight."), def("Horizontal line", "its 95% CI. The shorter it is, the more precision."),
                                                                  def("Diamond", "average alpha; its width is the CI."), def("Dotted line through the diamond", "prediction interval."), def("Vertical line", "conventional criterion of 0.70."))), uiOutput("i6")),
                                                          codigo("c6")),
                                         
                                         nav_panel_hidden("p7",
                                                          cabecera(7, B("Sesgo de publicación", "Publication bias"), B("¿Faltan estudios que no se llegaron a publicar?", "Are there missing studies that were never published?")),
                                                          que(BB(
                                                            lista(def("Gráfico de embudo", "enfrenta el resultado con su error típico. Sin sesgo ni heterogeneidad, los puntos forman un embudo simétrico."),
                                                                  def("Prueba de Egger", "contrasta si hay asimetría."), def("Trim-and-fill", "estima cuántas muestras faltarían para lograr la simetría, las añade y recalcula el resultado.")),
                                                            lista(def("Funnel plot", "plots each result against its standard error. Without bias or heterogeneity, the points form a symmetric funnel."),
                                                                  def("Egger's test", "tests for asymmetry."), def("Trim-and-fill", "estimates how many samples would be missing for symmetry, adds them and recalculates the result.")))),
                                                          porque(P("Los estudios con malos resultados se publican menos. Si faltan muestras con alfas bajos, el alfa medio estará inflado.", "Studies with poor results are published less often. If samples with low alphas are missing, the average alpha will be inflated.")),
                                                          codigo("c7"),
                                                          resultado(selectInput("est_tf", B("Estimador de trim-and-fill", "Trim-and-fill estimator"), c("L0", "R0", "Q0")),
                                                                    plotOutput("g7", height = "470px"),
                                                                    p(class = "aviso", B("Puntos negros: muestras observadas. Círculos blancos: muestras imputadas.", "Black dots: observed samples. White circles: imputed samples.")), boton_png("d7"), br(), br(), tabla("t7")),
                                                          interpreta(uiOutput("i7")),
                                                          errorf("Equiparar asimetría con sesgo de publicación. También aparece si las muestras pequeñas difieren de verdad de las grandes. Con heterogeneidad alta, trim-and-fill es inestable: cambia el estimador y observa cuántas muestras añade.",
                                                                 "Equating asymmetry with publication bias. It also appears when small samples genuinely differ from large ones. With high heterogeneity, trim-and-fill is unstable: change the estimator and see how many samples it adds.")),
                                         
                                         nav_panel_hidden("p8",
                                                          cabecera(8, B("Análisis de sensibilidad", "Sensitivity analysis"), B("¿Depende el resultado de alguna muestra concreta?", "Does the result depend on any particular sample?")),
                                                          que(BB(p("Se repite el metaanálisis quitando una muestra cada vez (", em("leave-one-out"), ") y se calculan índices de influencia."),
                                                                 p("The meta-analysis is repeated leaving out one sample at a time (", em("leave-one-out"), "), and influence measures are calculated."))),
                                                          porque(P("Un resultado es sólido si no cambia al quitar cualquiera de las muestras.", "A result is robust if it does not change when any single sample is removed.")),
                                                          codigo("c8"), resultado(tabla("t8")), interpreta(uiOutput("i8")),
                                                          errorf("Eliminar una muestra solo por ser influyente. Primero hay que revisar si hay un error o una razón metodológica, y después informar del resultado con y sin ella.",
                                                                 "Removing a sample just because it is influential. First check for an error or a methodological reason, then report the result with and without it.")),
                                         
                                         nav_panel_hidden("p9",
                                                          cabecera(9, B("Dependencia entre muestras", "Dependence between samples"), B("¿Importa que un estudio aporte varias muestras?", "Does it matter if a study contributes several samples?")),
                                                          si_hay("9",
                                                                 que(P("Se ajusta un modelo multinivel, con muestras dentro de estudios. Separa la variación en dos partes: entre estudios y entre muestras de un mismo estudio.", "A multilevel model is fitted, with samples nested within studies. It splits the variation into two parts: between studies and between samples from the same study.")),
                                                                 porque(P("El modelo del paso 3 supone que las muestras son independientes. Las de un mismo estudio comparten equipo, procedimiento y a menudo país, así que podrían parecerse más entre sí.", "The model in step 3 assumes that the samples are independent. Those from the same study share a team, a procedure and often a country, so they may be more alike.")),
                                                                 codigo("c9"), resultado(tabla("t9")), salida_r("r9"), interpreta(uiOutput("i9")))),
                                         
                                         nav_panel_hidden("fin",
                                                          cabecera(NULL, B("Resumen", "Summary"), B("Las respuestas a las preguntas del principio, con las opciones que tienes seleccionadas.", "The answers to the opening questions, with the options you have selected.")),
                                                          bloque(B("Conclusiones", "Conclusions"), uiOutput("resumen"), clase = "interpreta"),
                                                          bloque(B("Llévate el código", "Take the code with you"),
                                                                 P("Descarga un script de R con todos los pasos y las opciones que has elegido. Guárdalo en la misma carpeta que el archivo de datos.", "Download an R script with every step and the options you chose. Save it in the same folder as the data file."),
                                                                 downloadButton("guion", B("Descargar script de R", "Download R script"), class = "btn-outline-primary")),
                                                          bloque(B("Qué conviene informar en un metaanálisis", "What to report in a meta-analysis"), BB(
                                                            lista("El modelo, el estimador de tau² y la corrección utilizada.", "El efecto medio con su IC y su intervalo de predicción.", "Q, I² y tau².", "Los moderadores, incluidos los que no resultaron significativos.", "Los análisis de sesgo y de sensibilidad, con sus límites.", "La versión de R y de metafor."),
                                                            lista("The model, the tau² estimator and the correction used.", "The average effect with its CI and prediction interval.", "Q, I² and tau².", "The moderators, including those that were not significant.", "The bias and sensitivity analyses, with their limitations.", "The versions of R and metafor."))),
                                                          bloque(B("Referencias", "References"), lista(
                                                            tagList("Bonett, D. G. (2002). Sample size requirements for testing and estimating coefficient alpha. ", em("Journal of Educational and Behavioral Statistics, 27"), "(4), 335-340."),
                                                            tagList("Duval, S. ", B("y", "&"), " Tweedie, R. (2000). Trim and fill: A simple funnel-plot-based method of testing and adjusting for publication bias in meta-analysis. ", em("Biometrics, 56"), "(2), 455-463."),
                                                            tagList("Egger, M., Davey Smith, G., Schneider, M. ", B("y", "&"), " Minder, C. (1997). Bias in meta-analysis detected by a simple, graphical test. ", em("BMJ, 315"), "(7109), 629-634."),
                                                            tagList("Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. ", em("Journal of Statistical Software, 36"), "(3), 1-48."))),
                                                          p(class = "aviso", paste0("R ", getRversion(), "; metafor ", packageVersion("metafor")))))),
  div(class = "navega", actionButton("ant", B("Anterior", "Previous"), class = "btn-outline-primary", disabled = NA),
      actionButton("sig", B("Siguiente", "Next"), class = "btn-primary"))
)

# 5. Servidor -------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Idioma
  en <- reactive(identical(input$lang, "en"))
  L  <- function(es, eng) if (en()) eng else es
  observeEvent(input$lang, session$sendCustomMessage("idioma", input$lang))
  observeEvent(session$clientData$url_search, once = TRUE, {
    if (identical(parseQueryString(session$clientData$url_search)$lang, "en")) updateRadioButtons(session, "lang", selected = "en")
  })
  cita <- function(x) if (en()) paste0("\u201c", bonito(x), "\u201d") else paste0("«", bonito(x), "»")
  ic   <- function(a, b) if (en()) paste(f2(a), "to", f2(b)) else paste("de", f2(a), "a", f2(b))
  rango <- function(a, b) paste(a, L("a", "to"), b)
  enumera <- function(x) if (length(x) < 2) x else paste(paste(head(x, -1), collapse = ", "), L("y", "and"), tail(x, 1))
  tab <- function(es, eng, ...) setNames(data.frame(..., check.names = FALSE), L(es, eng))
  
  # Navegación
  actual <- reactiveVal("inicio")
  ir <- function(i) { actual(i); nav_select("paso", i); session$sendCustomMessage("paso", i) }
  lapply(names(pasos), function(i) observeEvent(input[[paste0("ir_", i)]], ir(i)))
  mover <- function(d) { j <- match(actual(), names(pasos)) + d; if (j >= 1 && j <= length(pasos)) ir(names(pasos)[j]) }
  observeEvent(input$ant, mover(-1)); observeEvent(input$sig, mover(1))
  observeEvent(input$ver, ir("p1"))
  
  # Origen de los datos
  nuevos <- FALSE
  subido <- reactiveVal(NULL); problema <- reactiveVal(NULL)
  observeEvent(input$archivo, {
    r <- tryCatch(lee_archivo(input$archivo$datapath, input$archivo$name),
                  dato_invalido = function(e) e$txt,
                  error = function(e) c(es = "No se ha podido leer el archivo.", en = "The file could not be read."))
    if (is.list(r)) { nuevos <<- TRUE; subido(r); problema(NULL); restablece() } else problema(r)
  })
  observeEvent(input$volver, { nuevos <<- TRUE; subido(NULL); problema(NULL); restablece() })
  base <- reactive(if (is.null(subido())) del_ejemplo(if (en()) ejemplo_en else ejemplo, en()) else subido())
  propio <- reactive(base()$propio)
  output$plantilla <- downloadHandler(function() L("datos_ejemplo.csv", "example_data.csv"), function(file) escribe_plantilla(file, en()), "text/csv")
  output$fuente <- renderUI(div(class = "fuente", strong(L("Datos: ", "Data: ")),
                                if (propio()) paste0(base()$nombre, " (", nrow(base()$datos), L(" muestras)", " samples)")) else L("ejemplo simulado", "simulated example")))
  output$estado <- renderUI({
    b <- base()
    tagList(
      if (!is.null(problema())) div(class = "malo", p(strong(L("No se puede usar este archivo. ", "This file cannot be used. ")), problema()[[L("es", "en")]]),
                                    p(L("Corrígelo y vuelve a subirlo. Mientras tanto se mantienen los datos anteriores.", "Correct it and upload it again. The previous data stay in use for now."))),
      if (propio()) div(class = "bueno",
                        H(L("<b>%s</b>: %d muestras cargadas. Todos los pasos usan ya estos datos.", "<b>%s</b>: %d samples loaded. Every step now uses these data."), b$nombre, nrow(b$datos)),
                        H(L("Moderadores continuos: %s. Categóricos: %s.", "Continuous moderators: %s. Categorical: %s."), nada(cand_c()), nada(cand_k())),
                        if (is.null(b$datos$estudio)) p(L("No hay columna de estudio, así que el paso 9 no estará disponible.", "There is no study column, so step 9 will not be available.")),
                        p(actionButton("ver", L("Empezar el análisis", "Start the analysis"), class = "btn-primary btn-sm"), " ",
                          actionButton("volver", L("Volver a los datos de ejemplo", "Go back to the example data"), class = "btn-outline-primary btn-sm"))))
  })
  nada <- function(x) if (length(x)) paste(bonito(x), collapse = ", ") else L("ninguno", "none")
  
  # Moderadores elegidos (si la selección no existe en los datos, se usa la primera posible)
  cand_c <- reactive(candidatas(base()$datos, "cont"))
  cand_k <- reactive(candidatas(base()$datos, "cat"))
  elige <- function(sel, cand, evita = NULL) {
    if (identical(sel, ".ninguno") && iniciado()) return(NULL)
    if (length(sel) && sel %in% cand) return(sel)
    cand <- setdiff(cand, evita)
    if (length(cand)) cand[1] else NULL
  }
  iniciado <- reactiveVal(FALSE)
  cont <- reactive(elige(input$cont, cand_c()))
  catg <- reactive(elige(input$cat, cand_k(), cont()))
  pon_selectores <- function(inicio = FALSE) {
    b <- base()$datos; a <- cand_c(); k <- cand_k()
    sa <- if (inicio) elige(NULL, a) else isolate(cont())
    sk <- if (inicio) elige(NULL, k, sa) else isolate(catg())
    op <- function(x) c("\u2014" = ".ninguno", setNames(x, bonito(x)))
    updateSelectInput(session, "cont", choices = op(a), selected = if (is.null(sa)) ".ninguno" else sa)
    updateSelectInput(session, "cat",  choices = op(k), selected = if (is.null(sk)) ".ninguno" else sk)
    et <- if (is.null(b$pais)) b$muestra else ifelse(is.na(b$pais), b$muestra, paste0(b$muestra, " (", b$pais, ")"))
    updateSelectizeInput(session, "excluir", choices = setNames(b$muestra, et),
                         selected = if (inicio) character(0) else intersect(isolate(input$excluir), b$muestra))
  }
  observeEvent(base(), { pon_selectores(inicio = !iniciado() || nuevos); iniciado(TRUE); nuevos <<- FALSE })
  restablece <- function() {
    pon_selectores(TRUE)
    updateSelectInput(session, "metodo", selected = "REML")
    updateCheckboxInput(session, "knha", value = TRUE)
    updateSelectInput(session, "est_tf", selected = "L0")
  }
  observeEvent(input$reset, restablece())
  
  # Datos en uso. x_cont y x_cat son los moderadores elegidos.
  excluidas <- reactive(intersect(input$excluir, base()$datos$muestra))
  datos <- reactive({
    d <- base()$datos
    d <- d[!d$muestra %in% excluidas(), ]
    validate(need(nrow(d) >= 4, L("Quedan muy pocas muestras. Deja al menos 4.", "Too few samples remain. Keep at least 4.")))
    if (!is.null(cont())) d$x_cont <- d[[paste0("mod_", cont())]]
    if (!is.null(catg())) { x <- d[[paste0("mod_", catg())]]; d$x_cat <- factor(x, levels = unique(x)) }
    det <- cbind(if (!is.null(d$pais)) d$pais, if (!is.null(catg())) as.character(d$x_cat))
    d$etiqueta <- d$muestra
    if (!is.null(det)) {
      pa <- apply(det, 1, function(x) paste(x[!is.na(x)], collapse = ", "))
      d$etiqueta <- ifelse(pa == "", d$muestra, paste0(d$muestra, " (", pa, ")"))
    }
    escalc(measure = "ABT", ai = alfa, mi = items, ni = n, data = d)
  })
  con_x <- function(v) { d <- datos(); d <- d[complete.cases(as.data.frame(d)[v]), ]; if ("x_cat" %in% v) d$x_cat <- droplevels(d$x_cat); d }
  d_cont <- reactive(con_x("x_cont")); d_cat <- reactive(con_x("x_cat")); d_dos <- reactive(con_x(c("x_cont", "x_cat")))
  
  # ¿Se puede hacer cada paso opcional? Devuelve NULL o el motivo por el que no.
  no5a <- reactive({
    if (!length(cand_c())) return(L("Tus datos no tienen ninguna columna numérica que sirva como moderador continuo (al menos 3 valores distintos).", "Your data have no numeric column that can serve as a continuous moderator (at least 3 different values)."))
    if (is.null(cont())) return(L("Elige un moderador continuo en el panel de la izquierda.", "Choose a continuous moderator in the panel on the left."))
    if (nrow(d_cont()) < 5 || length(unique(d_cont()$x_cont)) < 3) return(L("Hacen falta al menos 5 muestras con dato en este moderador y 3 valores distintos.", "At least 5 samples with a value for this moderator and 3 different values are needed."))
    NULL
  })
  no5b <- reactive({
    if (!length(cand_k())) return(L("Tus datos no tienen ninguna columna con 2 a 6 categorías que sirva como moderador categórico.", "Your data have no column with 2 to 6 categories that can serve as a categorical moderator."))
    if (is.null(catg())) return(L("Elige un moderador categórico en el panel de la izquierda.", "Choose a categorical moderator in the panel on the left."))
    t <- table(d_cat()$x_cat)
    if (length(t) < 2) return(L("Con las muestras seleccionadas solo queda una categoría, así que no hay nada que comparar.", "Only one category remains with the selected samples, so there is nothing to compare."))
    if (any(t < 2)) return(paste0(L("Cada categoría necesita al menos 2 muestras. Tienen menos: ", "Each category needs at least 2 samples. These have fewer: "), paste(names(t)[t < 2], collapse = ", "), L(". Agrúpalas con otras en tu archivo.", ". Merge them with others in your file.")))
    NULL
  })
  no5c <- reactive({
    if (!is.null(no5a())) return(no5a()); if (!is.null(no5b())) return(no5b())
    if (cont() == catg()) return(L("Los dos moderadores son la misma columna. Elige otra.", "Both moderators are the same column. Choose another one."))
    d <- d_dos()
    if (nlevels(d$x_cat) >= 2 && all(table(d$x_cat) >= 2)) {
      X <- model.matrix(~ x_cont + x_cat, d)
      if (nrow(X) - ncol(X) >= 2 && qr(X)$rank == ncol(X)) return(NULL)
    }
    L("No hay suficientes muestras con datos en los dos moderadores para separar sus efectos.", "There are not enough samples with data on both moderators to separate their effects.")
  })
  no9 <- reactive({
    d <- datos()
    if (is.null(d$estudio)) return(L("Tu archivo no tiene una columna de estudio, así que no se puede comprobar la dependencia. Si algún estudio aporta varias muestras, añádela.", "Your file has no study column, so dependence cannot be checked. If any study contributes several samples, add it."))
    if (!anyDuplicated(d$estudio)) return(L("Con las muestras seleccionadas, ningún estudio aporta más de una, así que este paso no hace falta.", "With the selected samples, no study contributes more than one, so this step is not needed."))
    if (length(unique(d$estudio)) < 3) return(L("Hacen falta al menos 3 estudios distintos.", "At least 3 different studies are needed."))
    NULL
  })
  motivos <- list(`5a` = no5a, `5b` = no5b, `5c` = no5c, `9` = no9)
  lapply(names(motivos), function(i) {
    output[[paste0("hay", i)]] <- reactive(is.null(motivos[[i]]()))
    outputOptions(output, paste0("hay", i), suspendWhenHidden = FALSE)
    output[[paste0("aviso", i)]] <- renderUI(if (!is.null(motivos[[i]]())) div(class = "bloque cuidado", p(motivos[[i]]())))
  })
  
  # Modelos
  prueba <- reactive(if (input$knha) "knha" else "z")
  intenta <- function(expr) {
    r <- tryCatch(expr, error = function(e) NULL)
    validate(need(r, L("El modelo no converge con estos datos. Prueba con otro estimador de tau².", "The model does not converge with these data. Try another tau² estimator.")))
    r
  }
  ajusta <- function(d, mods = NULL) {
    args <- list(yi = d$yi, vi = d$vi, slab = d$muestra, method = input$metodo, test = prueba())
    if (!is.null(mods)) args <- c(args, list(mods = mods, data = d))
    m <- intenta(do.call(rma, args))
    # La salida de R muestra los nombres de columna del usuario
    if (!is.null(mods)) rownames(m$beta) <- sub("^x_cat", if (is.null(catg())) "" else catg(), sub("^x_cont", if (is.null(cont())) "" else cont(), rownames(m$beta)))
    m
  }
  modelo  <- reactive(ajusta(datos()))
  m_cont  <- reactive({ req(is.null(no5a())); ajusta(d_cont(), ~ x_cont) })
  m_cat   <- reactive({ req(is.null(no5b())); ajusta(d_cat(), ~ x_cat) })
  m_dos   <- reactive({ req(is.null(no5c())); ajusta(d_dos(), ~ x_cont + x_cat) })
  cook    <- reactive({ m_cont(); x <- cooks.distance(ajusta(d_cont(), ~ x_cont)); x[!is.finite(x)] <- 0; as.numeric(x) })
  influyente <- reactive(d_cont()$muestra[which.max(cook())])
  m_cont2 <- reactive({ d <- d_cont(); ajusta(d[d$muestra != influyente(), ], ~ x_cont) })
  pcat_dos <- reactive({ m <- m_dos(); anova(m, btt = 3:m$p)$QMp })
  tf <- reactive({
    r <- tryCatch(trimfill(modelo(), estimator = input$est_tf), error = function(e) NULL)
    validate(need(r, L("Este estimador no converge con las muestras seleccionadas. Prueba con otro.", "This estimator does not converge with the selected samples. Try another one.")))
    r
  })
  m_tf  <- reactive(intenta(rma(tf()$yi, tf()$vi, method = input$metodo, test = prueba())))
  egger <- reactive(intenta(regtest(modelo())))
  multi <- reactive({
    req(is.null(no9()))
    a <- list(yi = quote(yi), V = quote(vi), random = ~ 1 | estudio/muestra, data = datos(), method = if (input$metodo == "ML") "ML" else "REML")
    if (input$knha) a <- c(a, list(test = "t", dfs = "contain"))
    intenta(do.call(rma.mv, a))
  })
  infl <- reactive(influence(modelo()))
  l1o  <- reactive(intenta(leave1out(modelo(), transf = transf.iabt)))
  
  # Gráfico de bosque: ejes y etiquetas
  eje <- reactive({
    d <- datos(); q <- alfa_de(modelo()); e <- qnorm(.975) * sqrt(d$vi)
    lo <- max(0, floor(min(1 - exp(-(d$yi - e)), q$pi.lb, .69) * 10) / 10)
    hi <- min(1, ceiling(max(1 - exp(-(d$yi + e)), q$pi.ub, .71) * 10) / 10)
    w <- hi - lo; ch <- max(nchar(c(d$etiqueta, mlab(), cab_bosque()[1])))
    list(alim = c(lo, hi), steps = round(w * 10) + 1, xlim = round(c(lo - w * max(.55, .0155 * ch), hi + w * .45), 2))
  })
  mlab <- reactive(L("Efectos aleatorios (IC e IP 95%)", "Random effects (95% CI and PI)"))
  cab_bosque <- reactive({
    de <- c(if (!is.null(base()$datos$pais)) L("país", "country"), if (!is.null(catg())) bonito(catg()))
    c(paste0(L("Muestra", "Sample"), if (length(de)) paste0(" (", paste(de, collapse = ", "), ")")), L("Alfa [IC 95%]", "Alpha [95% CI]"))
  })
  xlab <- reactive({
    es <- if (nzchar(trimws(input$escala)) && propio()) trimws(input$escala) else if (!propio()) L("regulación introyectada", "introjected regulation")
    paste0(L("Alfa de Cronbach", "Cronbach's alpha"), if (!is.null(es)) paste0(" (", es, ")"))
  })
  xemb <- reactive(L("Alfa transformado (Bonett)", "Transformed alpha (Bonett)"))
  
  # Código mostrado -------------------------------------------------------------------
  cita_r <- function(x) encodeString(x, quote = '"')
  N <- reactive(if (en()) c(d = "dat", col_en, m = "model", mc = "mr_cont", mk = "mr_cat", md = "mr_both", s = "mr_cont_without", tf = "tf", mt = "model_tf")
                else c(d = "datos", col_es, m = "modelo", mc = "mr_cont", mk = "mr_cat", md = "mr_ambos", s = "mr_cont_sin", tf = "tf", mt = "modelo_tf"))
  opc <- reactive(sprintf('method = "%s", test = "%s"', input$metodo, prueba()))
  cod <- reactive({
    n <- N(); b <- base(); D <- n[["d"]]; o <- opc()
    g <- function(...) paste(c(...), collapse = "\n")
    ren <- names(b$origen)[unlist(b$origen) != n[names(b$origen)]]
    r <- list()
    r$c1 <- g("library(metafor)", "", paste0(D, " <- ", b$lectura),
              if (grepl("read_excel", b$lectura)) sprintf("names(%s) <- make.names(names(%s), unique = TRUE)", D, D),
              if (length(ren)) c("", L("# Nombres de columna que usa este código", "# Column names used by this code"),
                                 sprintf('names(%s)[names(%s) == %s] <- "%s"', D, D, cita_r(unlist(b$origen[ren])), n[ren])),
              if (length(excluidas())) c("", L("# Muestras excluidas", "# Excluded samples"),
                                         sprintf("%s <- subset(%s, !%s %%in%% c(%s))", D, D, n[["muestra"]], paste(cita_r(excluidas()), collapse = ", "))),
              if (!is.null(catg())) c("", L("# La primera categoría es la referencia", "# The first category is the reference"),
                                      sprintf("%s$%s <- factor(%s$%s, levels = unique(%s$%s))", D, catg(), D, catg(), D, catg())),
              "", sprintf("print(%s)", D))
    r$c2 <- g(L('# "ABT" = transformación de Bonett; ai = alfa, mi = ítems, ni = tamaño muestral', '# "ABT" = Bonett\'s transformation; ai = alpha, mi = items, ni = sample size'),
              sprintf('%s <- escalc(measure = "ABT", ai = %s, mi = items, ni = n, data = %s)', D, n[["alfa"]], D),
              sprintf('print(%s[, c("%s", "n", "%s", "yi", "vi")])', D, n[["muestra"]], n[["alfa"]]))
    r$c3 <- g(sprintf("%s <- rma(yi, vi, data = %s, %s)", n[["m"]], D, o), sprintf("print(summary(%s))", n[["m"]]), "",
              L("# Resultado en la escala del alfa, con IC e IP", "# Result on the alpha scale, with CI and PI"), sprintf("print(predict(%s, transf = transf.iabt, digits = 3))", n[["m"]]))
    r$c4 <- g(sprintf("print(c(Q = %1$s$QE, p = %1$s$QEp, I2 = %1$s$I2, tau2 = %1$s$tau2))", n[["m"]]),
              sprintf("print(confint(%s))   %s", n[["m"]], L("# intervalos de confianza de tau2 e I2", "# confidence intervals for tau2 and I2")))
    if (is.null(no5a())) r$c5a <- g(sprintf("%s <- rma(yi, vi, mods = ~ %s, data = %s,\n               %s)", n[["mc"]], cont(), D, o), sprintf("print(summary(%s))", n[["mc"]]),
                                    sprintf("print(predict(%s, newmods = %s, transf = transf.iabt, digits = 3))", n[["mc"]], input$valor), sprintf("regplot(%s, transf = transf.iabt)", n[["mc"]]), "",
                                    L("# Diagnóstico y repetición sin la muestra más influyente", "# Diagnosis and repetition without the most influential sample"), sprintf("print(influence(%s))", n[["mc"]]),
                                    sprintf("%s <- rma(yi, vi, mods = ~ %s, data = %s,\n                   subset = %s != %s, %s)", n[["s"]], cont(), D, n[["muestra"]], cita_r(influyente()), o), sprintf("print(summary(%s))", n[["s"]]))
    if (is.null(no5b())) { k <- nlevels(d_cat()$x_cat)
    r$c5b <- g(sprintf("%s <- rma(yi, vi, mods = ~ %s, data = %s,\n              %s)", n[["mk"]], catg(), D, o), sprintf("print(summary(%s))", n[["mk"]]), "",
               L("# Alfa estimado en cada categoría (la primera fila es la referencia)", "# Estimated alpha in each category (the first row is the reference)"),
               sprintf("print(predict(%s, newmods = %s, transf = transf.iabt, digits = 3))", n[["mk"]], if (k == 2) "c(0, 1)" else sprintf("rbind(0, diag(%d))", k - 1))) }
    if (is.null(no5c())) r$c5c <- g(sprintf("print(aggregate(%s ~ %s, data = %s, FUN = mean))", cont(), catg(), D), "",
                                    sprintf("%s <- rma(yi, vi, mods = ~ %s + %s, data = %s,\n                %s)", n[["md"]], cont(), catg(), D, o), sprintf("print(summary(%s))", n[["md"]]),
                                    if (m_dos()$p > 3) c(sprintf("print(anova(%s, btt = 3:%d))   %s", n[["md"]], m_dos()$p, L("# prueba conjunta del moderador categórico", "# joint test of the categorical moderator"))))
    e <- eje(); v <- function(x) paste0("c(", paste(format(x, trim = TRUE), collapse = ", "), ")")
    det <- c(if (!is.null(b$datos$pais)) n[["pais"]], catg())
    r$c6 <- g(if (length(det)) sprintf("%s <- paste0(%s$%s, \" (\", %s, \")\")", L("etiquetas", "labels"), D, n[["muestra"]], paste0(D, "$", det, collapse = ', ", ", '))
              else sprintf("%s <- %s$%s", L("etiquetas", "labels"), D, n[["muestra"]]),
              sprintf("forest(%s, transf = transf.iabt, slab = %s,", n[["m"]], L("etiquetas", "labels")),
              sprintf("       xlab = %s,", cita_r(xlab())), sprintf("       header = c(%s),", paste(cita_r(cab_bosque()), collapse = ", ")),
              '       refline = .70, digits = 2, order = "obs",', sprintf("       alim = %s, steps = %d, xlim = %s,", v(e$alim), as.integer(e$steps), v(e$xlim)),
              sprintf("       addpred = TRUE, mlab = %s)", cita_r(mlab())))
    r$c7 <- g(sprintf("print(regtest(%s))   %s", n[["m"]], L("# prueba de Egger", "# Egger's test")), "", sprintf('tf <- trimfill(%s, estimator = "%s")', n[["m"]], input$est_tf), "print(tf)", "",
              L("# Reajuste con las muestras imputadas y las mismas opciones del modelo principal", "# Refit with the imputed samples and the same options as the main model"),
              sprintf("%s <- rma(tf$yi, tf$vi, %s)", n[["mt"]], o), sprintf("print(predict(%s, transf = transf.iabt, digits = 3))", n[["mt"]]), "",
              sprintf("funnel(tf, xlab = %s, ylab = %s, legend = FALSE)", cita_r(xemb()), cita_r(L("Error típico", "Standard error"))))
    r$c8 <- g(sprintf("print(leave1out(%s, transf = transf.iabt, digits = 3))", n[["m"]]), sprintf("print(influence(%s))   %s", n[["m"]], L("# las muestras influyentes llevan un asterisco", "# influential samples are marked with an asterisk")))
    if (is.null(no9())) r$c9 <- g(sprintf("mm <- rma.mv(yi, vi, random = ~ 1 | %s/%s, data = %s,", n[["estudio"]], n[["muestra"]], D),
                                  sprintf('             method = "%s"%s)', if (input$metodo == "ML") "ML" else "REML", if (input$knha) ', test = "t", dfs = "contain"' else ""),
                                  "print(mm)", "print(predict(mm, transf = transf.iabt, digits = 3))",
                                  if (input$metodo %in% c("DL", "PM")) c("", L("# rma.mv() no admite DL ni PM, así que aquí se usa REML", "# rma.mv() does not support DL or PM, so REML is used here")))
    r
  })
  lapply(c("c1","c2","c3","c4","c5a","c5b","c5c","c6","c7","c8","c9"), function(i) output[[i]] <- renderText(req(cod()[[i]])))
  output$guion <- downloadHandler(function() L("metaanalisis.R", "meta_analysis.R"), function(file) {
    ti <- c(c1 = L("1. Datos", "1. Data"), c2 = L("2. Tamaño del efecto", "2. Effect size"), c3 = L("3. Modelo global", "3. Overall model"), c4 = L("4. Heterogeneidad", "4. Heterogeneity"),
            c5a = L("5a. Moderador continuo", "5a. Continuous moderator"), c5b = L("5b. Moderador categórico", "5b. Categorical moderator"), c5c = L("5c. Ambos moderadores", "5c. Both moderators"),
            c6 = L("6. Gráfico de bosque", "6. Forest plot"), c7 = L("7. Sesgo de publicación", "7. Publication bias"), c8 = L("8. Sensibilidad", "8. Sensitivity"), c9 = L("9. Dependencia", "9. Dependence"))
    k <- cod()
    writeLines(enc2utf8(c(paste0("# ", L("Metaanálisis del alfa de Cronbach con metafor. Archivo de datos: ", "Meta-analysis of Cronbach's alpha with metafor. Data file: "), base()$nombre),
                          if (!propio()) L("# DATOS SIMULADOS con fines didácticos: no deben citarse como resultados.", "# SIMULATED DATA for teaching purposes: do not cite them as results."), "",
                          unlist(lapply(names(k), function(i) c(paste0("# ", ti[[i]], " ", strrep("-", 60)), k[[i]], ""))), "print(sessionInfo())")), file, useBytes = TRUE)
  })
  
  # Salidas completas de R
  output$r3  <- renderPrint({ m <- modelo(); print(summary(m)) })
  output$r5a <- renderPrint({ m <- m_cont(); print(summary(m)) })
  output$r5b <- renderPrint({ m <- m_cat(); print(summary(m)) })
  output$r5c <- renderPrint({ m <- m_dos(); print(summary(m)) })
  output$r9  <- renderPrint({ m <- multi(); print(m) })
  
  # Paso 1 ----------------------------------------------------------------------------
  output$t1 <- renderTable({
    d <- as.data.frame(datos()); n <- N()
    r <- list(d$muestra); nm <- n[["muestra"]]
    if (!is.null(d$estudio)) { r <- c(r, list(d$estudio)); nm <- c(nm, n[["estudio"]]) }
    if (!is.null(d$pais)) { r <- c(r, list(d$pais)); nm <- c(nm, n[["pais"]]) }
    r <- c(r, list(as.integer(d$n), f2(d$alfa), as.integer(d$items))); nm <- c(nm, "n", n[["alfa"]], "items")
    if (!is.null(cont())) { r <- c(r, list(ifelse(is.na(d$x_cont), "", format(d$x_cont, trim = TRUE)))); nm <- c(nm, cont()) }
    if (!is.null(catg())) { r <- c(r, list(as.character(d$x_cat))); nm <- c(nm, catg()) }
    setNames(as.data.frame(r), nm)
  }, striped = TRUE, na = "")
  output$i1 <- renderUI({
    d <- datos(); tot <- format(sum(d$n), big.mark = L(" ", ","))
    tagList(
      if (is.null(d$estudio)) H(L("Hay %d muestras, con %s participantes en total.", "There are %d samples, with %s participants in total."), nrow(d), tot)
      else H(L("Hay %d muestras de %d estudios, con %s participantes en total.", "There are %d samples from %d studies, with %s participants in total."), nrow(d), length(unique(d$estudio)), tot),
      H(L("Los alfas van de %s a %s. Por debajo de 0.70: %d de %d.", "Alphas range from %s to %s. Below 0.70: %d of %d."), f2(min(d$alfa)), f2(max(d$alfa)), sum(d$alfa < .70), nrow(d)),
      if (max(d$items) <= 5) p(L("Con tan pocos ítems no sorprende encontrar alfas bajos: el alfa tiende a ser menor que en escalas más largas.", "With so few items, low alphas are not surprising: alpha tends to be lower than in longer scales.")),
      if (length(unique(d$items)) > 1) H(L("El número de ítems no es igual en todas las muestras (de %d a %d). Como el alfa depende de la longitud, conviene tenerlo en cuenta al compararlas.", "The number of items is not the same in every sample (%d to %d). Alpha depends on scale length, so keep this in mind when comparing them."), as.integer(min(d$items)), as.integer(max(d$items))))
  })
  
  # Paso 2
  output$t2 <- renderTable({ d <- datos()
  tab(c("Muestra", "n", "Alfa", "Alfa transformado (yi)", "Varianza (vi)"), c("Sample", "n", "Alpha", "Transformed alpha (yi)", "Variance (vi)"),
      d$muestra, as.integer(d$n), f2(d$alfa), f3(as.numeric(d$yi)), formatC(as.numeric(d$vi), format = "f", digits = 4)) }, striped = TRUE, align = "lrrrr")
  output$calc <- renderUI({
    y <- -log(1 - input$s_alfa); v <- 2 * input$s_k / ((input$s_k - 1) * (input$s_n - 2)); b <- 1 - exp(-(y + c(-1, 1) * qnorm(.975) * sqrt(v)))
    H(L("y = <b>%s</b>; v = <b>%s</b>. El IC del 95%% del alfa va <b>%s</b>.", "y = <b>%s</b>; v = <b>%s</b>. The 95%% CI for alpha is <b>%s</b>."), f3(y), formatC(v, format = "f", digits = 4), ic(b[1], b[2]))
  })
  
  # Paso 3
  output$t3 <- renderTable({ q <- alfa_de(modelo())
  tab(c("Resultado", "Valor"), c("Result", "Value"), L(c("Alfa medio", "Intervalo de confianza (95%)", "Intervalo de predicción (95%)"), c("Average alpha", "Confidence interval (95%)", "Prediction interval (95%)")),
      c(f3(q$pred), rango(f3(q$ci.lb), f3(q$ci.ub)), rango(f3(q$pi.lb), f3(q$pi.ub)))) }, align = "lr")
  output$i3 <- renderUI({
    q <- alfa_de(modelo())
    pos <- if (q$ci.ub < .70) L("Todo el intervalo queda por debajo de 0.70: la fiabilidad media no alcanza el criterio convencional.", "The whole interval is below 0.70: average reliability does not reach the conventional criterion.")
    else if (q$ci.lb >= .70) L("Todo el intervalo está en 0.70 o por encima: la fiabilidad media alcanza el criterio convencional.", "The whole interval is at or above 0.70: average reliability reaches the conventional criterion.")
    else L("El intervalo incluye 0.70, así que no se puede afirmar si la fiabilidad media está por encima o por debajo del criterio convencional.", "The interval includes 0.70, so it is not possible to say whether average reliability is above or below the conventional criterion.")
    tagList(H(L("El alfa medio estimado es <b>%s</b>, con un IC del 95%% %s. %s", "The estimated average alpha is <b>%s</b>, with a 95%% CI of %s. %s"), f2(q$pred), ic(q$ci.lb, q$ci.ub), pos),
            if (modelo()$tau2 < 1e-6) p(L("La varianza entre muestras se ha estimado en 0, así que el intervalo de predicción coincide con el de confianza.", "The between-sample variance is estimated at 0, so the prediction interval is the same as the confidence interval."))
            else H(L("En una nueva muestra parecida a estas, el alfa verdadero podría estar en un rango más amplio: <b>%s</b>.", "In a new sample similar to these, the true alpha could lie in a wider range: <b>%s</b>."), ic(q$pi.lb, q$pi.ub)),
            if (!input$knha) p(L("Has desactivado Knapp-Hartung. Compara el IC con y sin la corrección.", "You have turned off Knapp-Hartung. Compare the CI with and without the correction.")))
  })
  
  # Paso 4
  output$t4 <- renderTable({
    m <- modelo(); ci <- tryCatch(confint(m)$random, error = function(e) NULL)
    int <- function(f, s, fm) if (is.null(ci)) "\u2013" else rango(paste0(fm(ci[f, "ci.lb"]), s), paste0(fm(ci[f, "ci.ub"]), s))
    tab(c("Medida", "Valor", "IC 95% o valor p"), c("Measure", "Value", "95% CI or p value"), c("Q", "I²", "tau²"),
        c(sprintf("%s (%s = %d)", f2(m$QE), L("gl", "df"), m$k - 1L), paste0(f2(m$I2), "%"), f3(m$tau2)), c(fp(m$QEp), int("I^2(%)", "%", f2), int("tau^2", "", f3)))
  }, align = "lrr")
  output$i4 <- renderUI({
    m <- modelo(); q <- alfa_de(m)
    tagList(if (m$QEp < .05) H(L("La prueba Q es significativa (%s): los alfas varían más de lo esperable solo por error de muestreo.", "The Q test is significant (%s): the alphas vary more than sampling error alone would produce."), fp(m$QEp))
            else H(L("La prueba Q no es significativa (%s). Con pocas muestras tiene poca potencia, así que no demuestra que los alfas sean iguales.", "The Q test is not significant (%s). It has little power with few samples, so this does not show that the alphas are equal."), fp(m$QEp)),
            H(L("Cerca del <b>%.0f%%</b> de la variabilidad se atribuye a diferencias reales entre muestras.", "About <b>%.0f%%</b> of the variability is attributed to real differences between samples."), m$I2),
            H(L("En la práctica, los alfas verdaderos podrían ir %s.", "In practice, the true alphas could range from %s."), ic(q$pi.lb, q$pi.ub)),
            if (m$QEp < .05) p(L("Los siguientes pasos buscan qué lo explica.", "The next steps look for what explains this.")))
  })
  
  # Paso 5a
  output$preg5a <- renderUI(if (is.null(cont())) L("¿Cambia el alfa según una característica numérica de las muestras?", "Does alpha change with a numeric characteristic of the samples?")
                            else paste0(L("¿Se relaciona el alfa con ", "Is alpha related to "), cita(cont()), "?"))
  output$lab_valor <- renderUI(if (is.null(cont())) "" else bonito(cont()))
  ultimo <- NULL
  observe({
    req(is.null(no5a())); x <- base()$datos[[paste0("mod_", cont())]]; x <- x[!is.na(x)]
    if (identical(x, ultimo)) return(); ultimo <<- x
    st <- 10^floor(log10(diff(range(x)) / 20)); mi <- floor(min(x) / st) * st; ma <- ceiling(max(x) / st) * st
    updateSliderInput(session, "valor", min = mi, max = ma, step = st, value = if (propio()) round(median(x) / st) * st else 25)
  })
  output$g5a <- renderPlot({
    par(mar = c(4.5, 4.5, 1, 1))
    regplot(m_cont(), mod = "x_cont", transf = transf.iabt, xlab = bonito(cont()), ylab = L("Alfa de Cronbach", "Cronbach's alpha"),
            bg = "#0b647088", col = "#0b6470", lcol = c("#084a53", "#9bbfc4"), shade = "#e0edef",
            label = d_cont()$muestra == influyente(), labsize = 1, offset = c(1.6, 2.5), bty = "l", las = 1)
  }, res = 96, alt = function() L("Relación entre el moderador y el alfa de cada muestra", "Relationship between the moderator and each sample's alpha"))
  coefs <- function(m, nombres) tab(c("Término", "Coeficiente", "IC 95%", "p"), c("Term", "Coefficient", "95% CI", "p"), nombres, f3(as.numeric(m$beta)), rango(f3(m$ci.lb), f3(m$ci.ub)), fpt(m$pval))
  output$t5a <- renderTable(coefs(m_cont(), c(L("Constante", "Intercept"), paste(bonito(cont()), L("(por unidad)", "(per unit)")))), align = "lrrr")
  output$pred_valor <- renderUI({
    q <- alfa_de(m_cont(), newmods = input$valor); x <- d_cont()$x_cont; x2 <- x[d_cont()$muestra != influyente()]; v <- input$valor
    tagList(H(L("Alfa estimado: <b>%s</b> (IC del 95%% %s).", "Estimated alpha: <b>%s</b> (95%% CI %s)."), f2(q$pred), ic(q$ci.lb, q$ci.ub)),
            if (v > max(x) || v < min(x)) p(class = "aviso", L("No hay muestras con ese valor: es una extrapolación.", "No samples have this value: it is an extrapolation."))
            else if (v > max(x2) || v < min(x2)) p(class = "aviso", sprintf(L("En esa zona solo hay una muestra (%s), así que esta estimación es muy poco fiable.", "There is only one sample in that region (%s), so this estimate is very unreliable."), influyente())))
  })
  output$t5inf <- renderTable({ a <- m_cont(); b <- m_cont2(); v <- input$valor
  tab(c("Modelo", "Pendiente", "p", "R²", sprintf("Alfa si %s = %s", bonito(cont()), v)), c("Model", "Slope", "p", "R²", sprintf("Alpha if %s = %s", bonito(cont()), v)),
      c(L("Con todas las muestras", "With all samples"), paste(L("Sin", "Without"), influyente())), f3(c(a$beta[2], b$beta[2])), fpt(c(a$pval[2], b$pval[2])), fr2(c(r2(a), r2(b))),
      f2(c(alfa_de(a, newmods = v)$pred, alfa_de(b, newmods = v)$pred))) }, align = "lrrrr")
  falta <- function(d) { k <- nrow(datos()) - nrow(d); if (k > 0) H(L("Muestras sin dato, que no entran en este análisis: %d.", "Samples with missing data, not included in this analysis: %d."), k) }
  output$i5a <- renderUI({
    m <- m_cont(); b <- m_cont2(); d <- d_cont(); co <- sort(cook(), decreasing = TRUE); sig <- m$pval[2] < .05
    tagList(
      if (sig) H(if (m$beta[2] > 0) L("A mayor valor de %s, el alfa tiende a ser más <b>alto</b> (%s).", "The higher the value of %s, the <b>higher</b> alpha tends to be (%s).")
                 else L("A mayor valor de %s, el alfa tiende a ser más <b>bajo</b> (%s).", "The higher the value of %s, the <b>lower</b> alpha tends to be (%s)."), cita(cont()), fp(m$pval[2]))
      else H(L("No se detecta una relación clara entre %s y el alfa (%s).", "No clear relationship is found between %s and alpha (%s)."), cita(cont()), fp(m$pval[2])),
      if (!is.na(r2(m))) H(L("Explica en torno al %.0f%% de la heterogeneidad. El R² es muy impreciso con pocas muestras: tómalo como orientativo.", "It explains around %.0f%% of the heterogeneity. R² is very imprecise with few samples, so treat it as a rough guide."), r2(m)),
      H(L("La muestra más influyente es <b>%s</b> (valor: %s), con una distancia de Cook de %s; la siguiente tiene %s. Sin ella, la pendiente pasa de %s a %s (%s).", "The most influential sample is <b>%s</b> (value: %s), with a Cook's distance of %s; the next one has %s. Without it, the slope goes from %s to %s (%s)."),
        influyente(), format(d$x_cont[d$muestra == influyente()]), f2(co[1]), f2(co[2]), f3(m$beta[2]), f3(b$beta[2]), fp(b$pval[2])),
      if (co[1] > 1) p(L("Una distancia tan alta indica que la pendiente depende mucho de esa muestra. Hay que informar de ambos resultados.", "Such a high distance means that the slope depends heavily on that sample. Both results should be reported.")),
      if (m$k < 10) p(L("Hay menos de 10 muestras: considera este análisis solo exploratorio.", "There are fewer than 10 samples: treat this analysis as exploratory only.")), falta(d))
  })
  
  # Paso 5b
  output$preg5b <- renderUI(if (is.null(catg())) L("¿Cambia el alfa entre grupos de muestras?", "Does alpha differ between groups of samples?")
                            else paste0(L("¿Cambia la fiabilidad según ", "Does reliability differ by "), cita(catg()), "?"))
  output$que5b <- renderUI({ req(is.null(no5b())); l <- levels(d_cat()$x_cat)
  H(if (length(l) == 2) L("La misma metarregresión, con una variable de dos categorías. «%s» es la referencia (0) y «%s» vale 1. El coeficiente es la diferencia entre ambas.", "The same meta-regression, with a two-category variable. \u201c%s\u201d is the reference (0) and \u201c%s\u201d is 1. The coefficient is the difference between them.")
    else L("La misma metarregresión, con una variable de varias categorías. «%s» es la referencia y cada coeficiente es la diferencia de otra categoría con ella (%s). Una prueba conjunta contrasta si hay alguna diferencia.", "The same meta-regression, with a variable that has several categories. \u201c%s\u201d is the reference, and each coefficient is another category's difference from it (%s). A joint test checks whether there is any difference."), l[1], paste(l[-1], collapse = ", ")) })
  pred_cat <- reactive({ k <- nlevels(d_cat()$x_cat); alfa_de(m_cat(), newmods = if (k == 2) c(0, 1) else rbind(0, diag(k - 1))) })
  output$t5b <- renderTable({ q <- pred_cat(); d <- d_cat()
  tab(c(bonito(catg()), "Muestras", "Alfa estimado", "IC 95%"), c(bonito(catg()), "Samples", "Estimated alpha", "95% CI"), levels(d$x_cat), as.integer(table(d$x_cat)), f2(q$pred), rango(f2(q$ci.lb), f2(q$ci.ub))) }, align = "lrrr")
  output$i5b <- renderUI({
    m <- m_cat(); q <- pred_cat(); d <- d_cat()
    tagList(H(L("Alfa estimado: %s.", "Estimated alpha: %s."), enumera(paste0(f2(q$pred), " (", levels(d$x_cat), ")"))),
            if (m$QMp < .05) H(if (nlevels(d$x_cat) == 2) L("La diferencia es significativa (%s).", "The difference is significant (%s).") else L("Hay diferencias significativas entre las categorías (%s).", "There are significant differences between the categories (%s)."), fp(m$QMp))
            else H(L("No hay diferencias significativas (%s): los datos no permiten afirmar que %s influya.", "There are no significant differences (%s): the data do not show that %s has an effect."), fp(m$QMp), cita(catg())),
            if (!is.na(r2(m))) H(L("Explica el %.0f%% de la heterogeneidad según el R².", "It explains %.0f%% of the heterogeneity according to R²."), r2(m)), falta(d))
  })
  
  # Paso 5c
  output$porque5c <- renderUI({ req(is.null(no5c())); d <- d_dos(); e <- tapply(d$x_cont, d$x_cat, mean)
  H(L("La media de %s es %s. Si dos moderadores están relacionados, sus efectos se confunden, y al analizarlos por separado no se sabe a cuál atribuir las diferencias.", "The mean of %s is %s. If two moderators are related, their effects are confounded, and analysing them separately does not show which one the differences are due to."),
    cita(cont()), enumera(paste0(f2(e), " (", names(e), ")"))) })
  output$t5c <- renderTable({ l <- levels(d_dos()$x_cat); coefs(m_dos(), c(L("Constante", "Intercept"), paste(bonito(cont()), L("(por unidad)", "(per unit)")), paste0(bonito(catg()), ": ", l[-1], " (vs. ", l[1], ")"))) }, align = "lrrr")
  output$i5c <- renderUI({
    a <- m_cont(); m <- m_dos(); s1 <- a$pval[2] < .05; s2 <- m$pval[2] < .05; pk <- pcat_dos(); x <- cita(cont()); y <- cita(catg())
    tagList(H(L("Por separado, %s daba %s. Teniendo en cuenta %s, da %s, y la pendiente pasa de %s a %s.", "On its own, %s gave %s. Taking %s into account, it gives %s, and the slope goes from %s to %s."), x, fp(a$pval[2]), y, fp(m$pval[2]), f3(a$beta[2]), f3(m$beta[2])),
            H(if (s1 && !s2) L("%s deja de ser significativo. Si la pendiente apenas cambia, lo que ha aumentado es sobre todo la incertidumbre: se estiman más coeficientes con las mismas muestras.", "%s is no longer significant. If the slope barely changes, it is mainly the uncertainty that has grown: more coefficients are estimated from the same samples.")
              else if (s1 && s2) L("%s sigue siendo significativo.", "%s remains significant.") else if (s2) L("%s pasa a ser significativo.", "%s becomes significant.") else L("%s no es significativo en ninguno de los dos modelos.", "%s is not significant in either model."), x),
            H(if (pk < .05) L("%s muestra un efecto propio (%s).", "%s shows an effect of its own (%s).") else L("%s no muestra un efecto propio claro (%s).", "%s shows no clear effect of its own (%s)."), y, fp(pk)), falta(d_dos()))
  })
  
  # Paso 6
  dibuja_bosque <- function() {
    e <- eje(); par(mar = c(4, 1, 0, 1))
    forest(modelo(), transf = transf.iabt, slab = datos()$etiqueta, xlab = xlab(), header = cab_bosque(), refline = .70, digits = 2, order = "obs",
           alim = e$alim, steps = e$steps, xlim = e$xlim, addpred = TRUE, mlab = mlab())
  }
  output$g6 <- renderPlot(dibuja_bosque(), res = 96, height = function() 190 + 29 * tryCatch(nrow(datos()), error = function(e) 5), alt = function() L("Gráfico de bosque del metaanálisis", "Forest plot of the meta-analysis"))
  output$i6 <- renderUI({
    d <- datos(); e <- qnorm(.975) * sqrt(d$vi); hi <- 1 - exp(-(d$yi + e)); lo <- 1 - exp(-(d$yi - e)); g <- egger()
    tagList(H(L("Muestras con todo el IC por debajo de 0.70: %d de %d. Con todo el IC por encima: %d.", "Samples with the whole CI below 0.70: %d of %d. With the whole CI above it: %d."), sum(hi < .70), nrow(d), sum(lo > .70)),
            if (g$pval < .05 && cor(sqrt(d$vi), d$yi) > 0) p(L("Fíjate también en que las muestras con alfas más altos suelen tener cuadrados pequeños: esa pista reaparece en el paso 7.", "Note too that samples with higher alphas tend to have small squares: this clue comes up again in step 7.")))
  })
  output$d6 <- downloadHandler("forest_plot.png", function(file) { png(file, width = 2200, height = 620 + 60 * nrow(datos()), res = 220); on.exit(dev.off()); dibuja_bosque() })
  
  # Paso 7
  dibuja_embudo <- function() { par(mar = c(4.5, 4.5, 1, 1)); funnel(tf(), xlab = xemb(), ylab = L("Error típico", "Standard error"), legend = FALSE) }
  output$g7 <- renderPlot(dibuja_embudo(), res = 96, alt = function() L("Gráfico de embudo con las muestras imputadas", "Funnel plot with the imputed samples"))
  output$d7 <- downloadHandler("funnel_plot.png", function(file) { png(file, width = 1800, height = 1500, res = 220); on.exit(dev.off()); dibuja_embudo() })
  output$t7 <- renderTable({ a <- alfa_de(modelo()); b <- alfa_de(m_tf())
  tab(c("Modelo", "Muestras", "Alfa", "IC 95%"), c("Model", "Samples", "Alpha", "95% CI"), c("Original", L("Con trim-and-fill", "With trim-and-fill")), as.integer(c(modelo()$k, m_tf()$k)), f3(c(a$pred, b$pred)), rango(f3(c(a$ci.lb, b$ci.lb)), f3(c(a$ci.ub, b$ci.ub)))) }, align = "lrrr")
  output$i7 <- renderUI({
    e <- egger(); d <- datos(); a <- alfa_de(modelo())$pred; b <- alfa_de(m_tf())$pred; k0 <- as.integer(tf()$k0)
    tagList(
      if (e$pval < .05) H(if (cor(sqrt(d$vi), d$yi) > 0) L("La prueba de Egger detecta asimetría (%s). Las muestras pequeñas tienden a tener alfas más altos.", "Egger's test finds asymmetry (%s). Small samples tend to have higher alphas.")
                          else L("La prueba de Egger detecta asimetría (%s). Las muestras pequeñas tienden a tener alfas más bajos.", "Egger's test finds asymmetry (%s). Small samples tend to have lower alphas."), fp(e$pval))
      else H(L("La prueba de Egger no detecta asimetría (%s), aunque con pocas muestras tiene poca potencia.", "Egger's test finds no asymmetry (%s), although it has little power with few samples."), fp(e$pval)),
      if (k0 == 0) p(L("Trim-and-fill no añade ninguna muestra.", "Trim-and-fill adds no samples."))
      else H(L("Muestras que añade trim-and-fill: %d. El alfa medio pasa de %s a %s.", "Samples added by trim-and-fill: %d. The average alpha goes from %s to %s."), k0, f3(a), f3(b)),
      p(L("Presenta este ajuste como un análisis de sensibilidad, no como el valor corregido.", "Present this adjustment as a sensitivity analysis, not as the corrected value.")),
      if (nrow(d) < 10) p(L("Hay menos de 10 muestras: no se recomienda sacar conclusiones de estas pruebas.", "There are fewer than 10 samples: drawing conclusions from these tests is not recommended.")))
  })
  
  # Paso 8
  output$t8 <- renderTable({ l <- l1o(); i <- infl()
  tab(c("Muestra excluida", "Alfa medio", "IC 95%", "I²", "Distancia de Cook", "Influyente"), c("Sample left out", "Average alpha", "95% CI", "I²", "Cook's distance", "Influential"),
      datos()$etiqueta, f3(l$estimate), rango(f3(l$ci.lb), f3(l$ci.ub)), paste0(f1(l$I2), "%"), f3(i$inf$cook.d), ifelse(i$is.infl %in% TRUE, L("Sí", "Yes"), "No")) }, striped = TRUE, align = "lrrrrl")
  output$i8 <- renderUI({
    l <- l1o(); n <- datos()$muestra[which(infl()$is.infl)]
    tagList(H(L("Al quitar una muestra cada vez, el alfa medio va de %s a %s: una diferencia máxima de %s.", "Leaving out one sample at a time, the average alpha ranges from %s to %s: a maximum difference of %s."), f3(min(l$estimate)), f3(max(l$estimate)), f3(diff(range(l$estimate)))),
            if (length(n)) H(L("Metafor marca como influyentes: %s.", "Metafor flags these as influential: %s."), paste(n, collapse = ", ")) else p(L("Metafor no marca ninguna muestra como influyente en el modelo global.", "Metafor flags no sample as influential in the overall model.")),
            p(L("Esto se refiere solo al alfa medio. Una muestra puede influir poco aquí y mucho en una metarregresión: compruébalo en el paso 5a.", "This refers only to the average alpha. A sample can have little influence here and a lot in a meta-regression: check it in step 5a.")))
  })
  
  # Paso 9
  output$t9 <- renderTable({ a <- alfa_de(modelo()); b <- alfa_de(multi())
  tab(c("Modelo", "Alfa", "IC 95%", "IP 95%"), c("Model", "Alpha", "95% CI", "95% PI"), L(c("Efectos aleatorios (paso 3)", "Multinivel"), c("Random effects (step 3)", "Multilevel")), f3(c(a$pred, b$pred)),
      rango(f3(c(a$ci.lb, b$ci.lb)), f3(c(a$ci.ub, b$ci.ub))), rango(f3(c(a$pi.lb, b$pi.lb)), f3(c(a$pi.ub, b$pi.ub)))) }, align = "lrrr")
  output$i9 <- renderUI({
    m <- multi(); a <- alfa_de(modelo())$pred; b <- alfa_de(m)$pred; r <- sum(table(datos()$estudio) > 1)
    tagList(H(L("El alfa medio es %s con el modelo multinivel y %s con el del paso 3. %s", "The average alpha is %s with the multilevel model and %s with the model in step 3. %s"), f3(b), f3(a),
              if (abs(a - b) < .01) L("El alfa medio apenas cambia.", "The average alpha barely changes.") else L("Conviene informar de ambos.", "Both should be reported.")),
            H(L("La varianza estimada es %s entre estudios y %s entre muestras de un mismo estudio.", "The estimated variance is %s between studies and %s between samples from the same study."), f3(m$sigma2[1]), f3(m$sigma2[2])),
            H(L("Estudios que aportan más de una muestra: %d.", "Studies contributing more than one sample: %d."), r),
            if (r < 5) p(L("Con tan pocos, hay muy poca información para separar los dos niveles. No se puede concluir que no haya dependencia.", "With so few, there is very little information for separating the two levels. It cannot be concluded that there is no dependence.")))
  })
  
  # Resumen
  output$resumen <- renderUI({
    m <- modelo(); q <- alfa_de(m); a <- is.null(no5a()); k <- is.null(no5b())
    tagList(
      if (!propio()) p(em(L("Resultados con los datos simulados del ejemplo: no deben citarse.", "Results from the simulated example data: do not cite them."))),
      H(L("<b>¿Cuál es el alfa medio?</b> %s, con un IC del 95%% %s (%d muestras).", "<b>What is the average alpha?</b> %s, with a 95%% CI of %s (%d samples)."), f2(q$pred), ic(q$ci.lb, q$ci.ub), m$k),
      H(L("<b>¿Cuánto varía?</b> I² = %.0f%%. En una nueva muestra, el alfa verdadero podría ir %s.", "<b>How much does it vary?</b> I² = %.0f%%. In a new sample, the true alpha could range from %s."), m$I2, ic(q$pi.lb, q$pi.ub)),
      if (!a && !k) H(L("<b>¿Qué lo explica?</b> No se ha analizado ningún moderador.", "<b>What explains it?</b> No moderator has been analysed.")) else tagList(
        p(strong(L("¿Qué lo explica?", "What explains it?"))),
        tags$ul(
          if (a) tags$li(sprintf(L("%s: %s por separado. Muestra más influyente: %s.", "%s: %s on its own. Most influential sample: %s."), cita(cont()), fp(m_cont()$pval[2]), influyente())),
          if (k) tags$li(sprintf(L("%s: %s por separado.", "%s: %s on its own."), cita(catg()), fp(m_cat()$QMp))),
          if (is.null(no5c())) tags$li(sprintf(L("Juntos en el mismo modelo: %s y %s, respectivamente.", "Together in the same model: %s and %s, respectively."), fp(m_dos()$pval[2]), fp(pcat_dos()))))),
      if (m$QEp < .05) p(HTML(L("<b>Implicación práctica.</b> El alfa cambia de una muestra a otra, así que no conviene dar por buena la fiabilidad publicada en otros estudios: hay que calcularla e informarla en cada muestra.", "<b>Practical implication.</b> Alpha changes from one sample to another, so the reliability published in other studies should not be taken for granted: it must be calculated and reported for each sample."))))
  })
}

shinyApp(ui, server)
