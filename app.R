# =============================================================================
# Metaanálisis paso a paso con metafor: aplicación Shiny didáctica
#
# Acompaña al Anexo I. DATOS SIMULADOS CON FINES DIDÁCTICOS: no son resultados
# de la literatura y no deben citarse como tales.
#
# Instalación (una sola vez):  install.packages(c("shiny", "bslib", "metafor"))
# Ejecución: abrir este archivo en RStudio y pulsar "Run App".
# =============================================================================

library(shiny)
library(bslib)
library(metafor)

# Datos -----------------------------------------------------------------------
datos_base <- data.frame(
  muestra    = sprintf("S%02d", 1:15),
  estudio    = c("E01","E01","E02","E03","E04","E04","E05","E06","E07",
                 "E08","E09","E10","E11","E12","E13"),
  pais       = c("Brasil","Brasil","Serbia","Malasia","Canadá","Canadá",
                 "España","Portugal","Portugal","República Checa","China",
                 "España","Grecia","Argentina","Paraguay"),
  n          = c(590, 173, 365, 436, 412, 290, 766, 1148, 239, 243, 526,
                 150, 134, 669, 120),
  edad_media = c(14.9, 13.0, 13.8, 16.4, 40.4, 17.4, 13.7, 18.5, 14.4,
                 21.5, 19.8, 26.5, 24.0, 15.2, 16.8),
  formato    = c("papel","papel","papel","papel","online","online","papel",
                 "online","papel","online","papel","online","papel",
                 "online","papel"),
  alfa       = c(.58, .72, .60, .58, .74, .69, .59, .65, .71, .74, .64,
                 .78, .79, .59, .78),
  items      = 3
)
datos_base$formato  <- factor(datos_base$formato, levels = c("papel", "online"))
datos_base$etiqueta <- paste0(datos_base$muestra, " (", datos_base$pais, ", ",
                              datos_base$formato, ")")

# Funciones auxiliares ----------------------------------------------------------
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) ifelse(p < .001, "p < 0.001", paste("p =", f3(p)))
ic <- function(a, b) paste0("de ", f2(a), " a ", f2(b))
alfa_de <- function(m, ...) predict(m, transf = transf.iabt, ...)

# Etiquetas sin espacios añadidos, para que la puntuación quede pegada
strong <- function(...) tags$strong(..., .noWS = "outside")
em     <- function(...) tags$em(..., .noWS = "outside")
code   <- function(...) tags$code(..., .noWS = "outside")

# Bloques de texto de cada paso
bloque <- function(titulo, ..., clase = "") {
  div(class = paste("bloque", clase), h3(titulo), ...)
}
codigo <- function(id) bloque("Código", verbatimTextOutput(id))
cabecera <- function(num, titulo, pregunta) {
  div(class = "cabecera", div(class = "num", paste("Paso", num)),
      h2(titulo), p(class = "pregunta", pregunta))
}
tabla <- function(id) div(class = "tabla-scroll", tableOutput(id))
salida_r <- function(id) {
  tags$details(tags$summary("Ver la salida completa de R"), verbatimTextOutput(id))
}

pasos <- c(inicio = "Inicio", p1 = "1. Datos", p2 = "2. Tamaño del efecto",
           p3 = "3. Modelo global", p4 = "4. Heterogeneidad",
           p5a = "5a. Moderador: edad", p5b = "5b. Moderador: formato",
           p5c = "5c. Edad y formato juntos", p6 = "6. Gráfico de bosque",
           p7 = "7. Sesgo de publicación", p8 = "8. Sensibilidad",
           p9 = "9. Dependencia", fin = "Resumen")

css <- "
.pasos a{display:block;padding:.34rem .7rem;border-left:3px solid #d5dde0;color:#33454d;text-decoration:none;font-size:.94rem}
.pasos a:hover{background:#eaf1f2}
.pasos a.activo{border-left-color:#0b6470;background:#e0edef;color:#084a53;font-weight:600}
.contenido{max-width:900px;margin:0 auto;padding-bottom:1rem}
.cabecera{margin-bottom:1.4rem}
.cabecera .num{color:#0b6470;font-weight:600}
.cabecera h2{font-size:1.75rem;margin:.1rem 0 .3rem}
.pregunta{font-size:1.12rem;color:#4a5b62;margin:0}
.bloque{margin-bottom:1.6rem}
.bloque h3{font-size:1.12rem;font-weight:600;margin-bottom:.5rem}
.interpreta{background:#e8f2f3;border-radius:8px;padding:1rem 1.2rem .5rem}
.cuidado{background:#fdf3e1;border-radius:8px;padding:1rem 1.2rem .5rem}
.contenido pre{background:#f4f6f7;border:1px solid #dde3e5;border-radius:6px;padding:.8rem 1rem;font-size:.84rem;white-space:pre;overflow-x:auto}
.tabla-scroll{overflow-x:auto}
.tabla-scroll table{font-size:.92rem;font-variant-numeric:tabular-nums}
.formula{font-family:Georgia,serif;font-size:1.12rem;margin:.5rem 0 .8rem}
details{margin-bottom:1.6rem} summary{cursor:pointer;color:#0b6470;margin-bottom:.5rem}
.navega{display:flex;justify-content:space-between;border-top:1px solid #dde3e5;padding-top:1rem;max-width:900px;margin:0 auto 2rem}
.aviso{font-size:.85rem;color:#5b6a70}
"

# Interfaz ----------------------------------------------------------------------
ui <- page_sidebar(
  title = "Metaanálisis paso a paso con metafor (Hernández-Mendo, Morales-Sánchez, Reigal y Rodríguez Medina, 2026)",
  window_title = "Metaanálisis paso a paso",
  lang = "es",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = "#0b6470",
                   base_font = "system-ui, -apple-system, 'Segoe UI', sans-serif",
                   code_font = "Menlo, Consolas, monospace"),
  tags$head(tags$style(HTML(css)), tags$script(HTML("
    Shiny.addCustomMessageHandler('paso', function(id){
      document.querySelectorAll('.pasos a').forEach(function(a){
        a.classList.toggle('activo', a.id === 'ir_' + id);});
      document.getElementById('ant').disabled = (id === 'inicio');
      document.getElementById('sig').disabled = (id === 'fin');
      window.scrollTo(0,0);
      var m = document.querySelector('.main'); if (m) m.scrollTop = 0;
    });"))),
  sidebar = sidebar(
    width = 290,
    div(class = "pasos", lapply(names(pasos), function(i)
      actionLink(paste0("ir_", i), pasos[[i]], class = if (i == "inicio") "activo"))),
    hr(style = "margin:.4rem 0"),
    strong("Experimenta"),
    p(class = "aviso", style = "margin:0",
      "Estos cambios se aplican a todos los pasos."),
    selectizeInput("excluir", "Excluir muestras", choices = setNames(
      datos_base$muestra, datos_base$etiqueta), multiple = TRUE,
      options = list(placeholder = "Ninguna", plugins = list("remove_button"))),
    selectInput("metodo", "Estimador de tau²",
                c("REML (recomendado)" = "REML", "DerSimonian-Laird" = "DL",
                  "Paule-Mandel" = "PM", "Máxima verosimilitud" = "ML")),
    checkboxInput("knha", "Corrección de Knapp-Hartung", TRUE),
    actionButton("reset", "Volver al análisis original", class = "btn-sm btn-outline-primary")
  ),
  div(class = "contenido", navset_hidden(
    id = "paso",

    nav_panel_hidden("inicio",
      div(class = "cabecera", h2("¿Qué fiabilidad tiene una escala cuando se usa en muchos estudios?"),
          p(class = "pregunta", "Un metaanálisis combina los resultados de varios estudios para responder a una misma pregunta.")),
      bloque("El ejemplo",
        p("La subescala de regulación introyectada de la Sport Motivation Scale-II tiene 3 ítems. Cada vez que un estudio la aplica, obtiene un alfa de Cronbach distinto. El alfa va normalmente de 0 a 1 e indica hasta qué punto los ítems son consistentes entre sí; por convención, 0.70 suele tomarse como mínimo aceptable."),
        p("Aquí se combinan 15 muestras para responder a tres preguntas:"),
        tags$ol(tags$li("¿Cuál es el alfa medio?"),
                tags$li("¿Cuánto varía de una muestra a otra?"),
                tags$li("¿Qué características de las muestras explican esa variación?")),
        p("Este tipo de metaanálisis se llama ", em("generalización de la fiabilidad"), ".")),
      bloque("Cómo usar la aplicación",
        tags$ul(tags$li("Avanza por los pasos con la lista de la izquierda o los botones del final de cada página."),
                tags$li("Cada paso explica qué se hace y por qué, y muestra el código, el resultado y su interpretación."),
                tags$li("En ", strong("Experimenta"), " puedes excluir muestras o cambiar el método. El código, los resultados y las interpretaciones se actualizan."))),
      bloque("Datos simulados", clase = "cuidado",
        p("Los valores se han creado con fines didácticos. No son resultados de la literatura y no deben citarse como tales."))),

    nav_panel_hidden("p1",
      cabecera(1, "Datos", "¿Qué información hace falta de cada estudio?"),
      bloque("Qué se hace", p("Se prepara una tabla con una fila por muestra. Para combinar alfas hacen falta tres datos: el ", strong("alfa"), ", el ", strong("tamaño muestral (n)"), " y el ", strong("número de ítems"), ". La edad media y el formato se recogen porque podrían explicar las diferencias; son los ", strong("moderadores"), ".")),
      bloque("Por qué una fila por muestra", p("Un estudio puede aportar más de una muestra. E01 y E04 aportan dos cada uno. Por eso se guardan por separado la muestra y el estudio; en el paso 9 se comprueba si esto afecta al resultado.")),
      codigo("c1"), bloque("Resultado", tabla("t1")),
      bloque("Cómo se interpreta", uiOutput("i1"), clase = "interpreta")),

    nav_panel_hidden("p2",
      cabecera(2, "Tamaño del efecto", "¿Cómo se ponen los alfas en una escala que permita combinarlos?"),
      bloque("Qué se hace", p("Se transforma cada alfa con la fórmula de Bonett (2002) y se calcula su varianza:"),
        div(class = "formula", HTML("y = &minus;ln(1 &minus; &alpha;) &emsp;&emsp; v = 2k / [(k &minus; 1)(n &minus; 2)]")),
        p("donde k es el número de ítems y n, el tamaño muestral.")),
      bloque("Por qué", p("El alfa no puede pasar de 1, así que su distribución es asimétrica, sobre todo con valores altos. La transformación la acerca a la normal, que es lo que supone el modelo. La varianza mide la imprecisión: cuanto mayor es la muestra, menor es la varianza y más peso tendrá en el metaanálisis.")),
      codigo("c2"),
      bloque("Resultado", tabla("t2")),
      bloque("Pruébalo", p("Cambia los valores y observa cómo responden la transformación y el intervalo de confianza."),
        layout_columns(col_widths = c(4, 4, 4),
          sliderInput("s_alfa", "Alfa", .30, .95, .70, .01, ticks = FALSE),
          sliderInput("s_n", "Tamaño muestral", 30, 1200, 200, 10, ticks = FALSE, sep = ""),
          sliderInput("s_k", "Número de ítems", 2, 20, 3, 1, ticks = FALSE)), uiOutput("calc")),
      bloque("Cómo se interpreta", clase = "interpreta",
        p("Un valor transformado mayor corresponde a un alfa mayor. Estos valores solo se usan para calcular; al final los resultados se devuelven a la escala del alfa con ", code("transf.iabt"), "."))),

    nav_panel_hidden("p3",
      cabecera(3, "Modelo de efectos aleatorios", "¿Cuál es el alfa medio?"),
      bloque("Qué se hace", p("Se calcula una media ponderada de los alfas transformados. El peso de cada muestra es 1 / (v + tau²): depende de su imprecisión (v) y de cuánto difieren las muestras entre sí (tau²).")),
      bloque("Por qué efectos aleatorios", p("Las muestras vienen de países, edades y formatos distintos, así que no es razonable suponer que todas comparten un mismo alfa verdadero. El modelo de efectos aleatorios supone que los alfas verdaderos varían y estima su media.")),
      bloque("Las dos opciones del código", tags$ul(
        tags$li(strong("method"), ": cómo se estima tau². REML es una opción muy recomendada."),
        tags$li(strong('test = "knha"'), ": corrección de Knapp-Hartung. Tiene en cuenta que tau² es una estimación y suele dar intervalos más realistas con pocos estudios."))),
      codigo("c3"), bloque("Resultado", tabla("t3")), salida_r("r3"),
      bloque("Cómo se interpreta", uiOutput("i3"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Confundir los dos intervalos. El de confianza (IC) dice con qué precisión se conoce la ", strong("media"), ". El de predicción (IP) dice dónde cabría esperar el alfa verdadero de una ", strong("nueva muestra"), ", y es casi siempre más ancho."))),

    nav_panel_hidden("p4",
      cabecera(4, "Heterogeneidad", "¿Varían los alfas más de lo que se esperaría por azar?"),
      bloque("Qué se hace", p("Se obtienen tres medidas complementarias:"), tags$ul(
        tags$li(strong("Q"), ": contrasta si todas las muestras comparten el mismo alfa verdadero."),
        tags$li(strong("I²"), ": porcentaje de la variabilidad total que se atribuye a diferencias reales y no al error de muestreo."),
        tags$li(strong("tau²"), ": varianza de los alfas verdaderos, en la escala transformada."))),
      bloque("Por qué", p("Si la heterogeneidad es alta, el alfa medio describe mal a cada muestra concreta, y conviene buscar qué explica las diferencias.")),
      codigo("c4"), bloque("Resultado", tabla("t4")),
      bloque("Cómo se interpreta", uiOutput("i4"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Leer I² como la magnitud de las diferencias. Es una proporción: con muestras muy grandes puede ser alta aunque los alfas se parezcan. Para saber cuánto varían, mira el intervalo de predicción."))),

    nav_panel_hidden("p5a",
      cabecera("5a", "Moderador continuo: la edad", "¿Es mayor el alfa en las muestras de más edad?"),
      bloque("Qué se hace", p("Una metarregresión: una regresión en la que cada caso es una muestra, ponderada por su precisión. El R² indica qué proporción de tau² explica la edad.")),
      codigo("c5a"),
      bloque("Resultado", plotOutput("g5a", height = "430px"), p(class = "aviso", "Cada círculo es una muestra; los mayores tienen más peso. La línea es el alfa estimado y la banda, su IC del 95%."), tabla("t5a")),
      bloque("Calcula el alfa estimado para una edad", sliderInput("edad", "Edad media (años)", 13, 40, 25, 1), uiOutput("pred_edad")),
      salida_r("r5a"),
      bloque("Diagnóstico: ¿depende de una sola muestra?", p("La distancia de Cook mide cuánto cambiaría el modelo al quitar cada muestra. Aquí se repite el análisis sin la más influyente."), tabla("t5inf")),
      bloque("Cómo se interpreta", uiOutput("i5a"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Aplicar el resultado a personas. La relación es entre medias de muestras: no demuestra que una persona mayor responda de forma más consistente, ni que la edad sea la causa."))),

    nav_panel_hidden("p5b",
      cabecera("5b", "Moderador categórico: el formato", "¿Cambia la fiabilidad entre papel y online?"),
      bloque("Qué se hace", p("La misma metarregresión, con una variable de dos categorías. R toma «papel» como referencia (0) y «online» como 1. El coeficiente es la diferencia entre ambos formatos.")),
      codigo("c5b"), bloque("Resultado", tabla("t5b")), salida_r("r5b"),
      bloque("Cómo se interpreta", uiOutput("i5b"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Concluir que dos grupos son iguales porque p > 0.05. Con pocas muestras, el análisis puede no detectar una diferencia que existe."))),

    nav_panel_hidden("p5c",
      cabecera("5c", "Edad y formato juntos", "¿Se mantiene el efecto de la edad al tener en cuenta el formato?"),
      bloque("Qué se hace", p("Se incluyen los dos moderadores en el mismo modelo. Cada coeficiente indica el efecto de uno manteniendo constante el otro.")),
      bloque("Por qué", uiOutput("porque5c")),
      codigo("c5c"), bloque("Resultado", tabla("t5c")), salida_r("r5c"),
      bloque("Cómo se interpreta", uiOutput("i5c"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Incluir demasiados moderadores. Una regla orientativa pide unas 10 muestras por moderador, así que este modelo es solo exploratorio."))),

    nav_panel_hidden("p6",
      cabecera(6, "Gráfico de bosque", "¿Cómo se ve todo el metaanálisis de un vistazo?"),
      bloque("Qué se hace", p("Se representa cada muestra con su alfa y su IC, y debajo el resultado global.")),
      bloque("Resultado", plotOutput("g6", height = "620px"), downloadButton("d6", "Descargar PNG", class = "btn-sm btn-outline-primary")),
      bloque("Cómo se lee", clase = "interpreta", tags$ul(
        tags$li(strong("Cuadrado"), ": alfa de la muestra. Cuanto mayor, más peso."),
        tags$li(strong("Línea horizontal"), ": su IC del 95%. Cuanto más corta, más precisión."),
        tags$li(strong("Rombo"), ": alfa medio; su anchura es el IC."),
        tags$li(strong("Línea discontinua del rombo"), ": intervalo de predicción."),
        tags$li(strong("Línea vertical"), ": criterio convencional de 0.70.")), uiOutput("i6")),
      codigo("c6")),

    nav_panel_hidden("p7",
      cabecera(7, "Sesgo de publicación", "¿Faltan estudios que no se llegaron a publicar?"),
      bloque("Qué se hace", tags$ul(
        tags$li(strong("Gráfico de embudo"), ": enfrenta el resultado con su error típico. Sin sesgo ni heterogeneidad, los puntos forman un embudo simétrico."),
        tags$li(strong("Prueba de Egger"), ": contrasta si hay asimetría."),
        tags$li(strong("Trim-and-fill"), ": estima cuántas muestras faltarían para lograr la simetría, las añade y recalcula el resultado."))),
      bloque("Por qué", p("Los estudios con malos resultados se publican menos. Si faltan muestras con alfas bajos, el alfa medio estará inflado.")),
      codigo("c7"),
      bloque("Resultado", selectInput("est_tf", "Estimador de trim-and-fill", c("L0 (por defecto)" = "L0", "R0" = "R0", "Q0" = "Q0")),
        plotOutput("g7", height = "470px"), p(class = "aviso", "Puntos negros: muestras observadas. Círculos blancos: muestras imputadas."),
        downloadButton("d7", "Descargar PNG", class = "btn-sm btn-outline-primary"), br(), br(), tabla("t7")),
      bloque("Cómo se interpreta", uiOutput("i7"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Equiparar asimetría con sesgo de publicación. También aparece si las muestras pequeñas difieren de verdad de las grandes. Con heterogeneidad alta, trim-and-fill es inestable: cambia el estimador y observa cuántas muestras añade."))),

    nav_panel_hidden("p8",
      cabecera(8, "Análisis de sensibilidad", "¿Depende el resultado de alguna muestra concreta?"),
      bloque("Qué se hace", p("Se repite el metaanálisis quitando una muestra cada vez (", em("leave-one-out"), ") y se calculan índices de influencia.")),
      bloque("Por qué", p("Un resultado es sólido si no cambia al quitar cualquiera de las muestras.")),
      codigo("c8"), bloque("Resultado", tabla("t8")),
      bloque("Cómo se interpreta", uiOutput("i8"), clase = "interpreta"),
      bloque("Error frecuente", clase = "cuidado", p("Eliminar una muestra solo por ser influyente. Primero hay que revisar si hay un error o una razón metodológica, y después informar del resultado con y sin ella."))),

    nav_panel_hidden("p9",
      cabecera(9, "Dependencia entre muestras", "¿Importa que un estudio aporte dos muestras?"),
      bloque("Qué se hace", p("Se ajusta un modelo multinivel, con muestras dentro de estudios. Separa la variación en dos partes: entre estudios y entre muestras de un mismo estudio.")),
      bloque("Por qué", p("El modelo del paso 3 supone que las muestras son independientes. Las de un mismo estudio comparten equipo, procedimiento y a menudo país, así que podrían parecerse más entre sí.")),
      codigo("c9"), bloque("Resultado", tabla("t9")), salida_r("r9"),
      bloque("Cómo se interpreta", uiOutput("i9"), clase = "interpreta")),

    nav_panel_hidden("fin",
      div(class = "cabecera", h2("Resumen"), p(class = "pregunta", "Las respuestas a las preguntas del principio, con las opciones que tienes seleccionadas.")),
      bloque("Conclusiones", uiOutput("resumen"), clase = "interpreta"),
      bloque("Qué conviene informar en un metaanálisis", tags$ul(
        tags$li("El modelo, el estimador de tau² y la corrección utilizada."),
        tags$li("El efecto medio con su IC y su intervalo de predicción."),
        tags$li("Q, I² y tau²."),
        tags$li("Los moderadores, incluidos los que no resultaron significativos."),
        tags$li("Los análisis de sesgo y de sensibilidad, con sus límites."),
        tags$li("La versión de R y de metafor."))),
      bloque("Referencias", tags$ul(
        tags$li("Bonett, D. G. (2002). Sample size requirements for testing and estimating coefficient alpha. ", em("Journal of Educational and Behavioral Statistics, 27"), "(4), 335-340."),
        tags$li("Duval, S. y Tweedie, R. (2000). Trim and fill: A simple funnel-plot-based method of testing and adjusting for publication bias in meta-analysis. ", em("Biometrics, 56"), "(2), 455-463."),
        tags$li("Egger, M., Davey Smith, G., Schneider, M. y Minder, C. (1997). Bias in meta-analysis detected by a simple, graphical test. ", em("BMJ, 315"), "(7109), 629-634."),
        tags$li("Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. ", em("Journal of Statistical Software, 36"), "(3), 1-48."))),
      p(class = "aviso", paste0("R ", getRversion(), "; metafor ", packageVersion("metafor"))))
  )),
  div(class = "navega", actionButton("ant", "Anterior", class = "btn-outline-primary", disabled = NA),
      actionButton("sig", "Siguiente", class = "btn-primary"))
)

# Servidor ----------------------------------------------------------------------
server <- function(input, output, session) {

  # Navegación
  actual <- reactiveVal("inicio")
  ir <- function(i) {
    actual(i)
    nav_select("paso", i)
    session$sendCustomMessage("paso", i)
  }
  lapply(names(pasos), function(i) observeEvent(input[[paste0("ir_", i)]], ir(i)))
  mover <- function(d) {
    j <- match(actual(), names(pasos)) + d
    if (j >= 1 && j <= length(pasos)) ir(names(pasos)[j])
  }
  observeEvent(input$ant, mover(-1))
  observeEvent(input$sig, mover(1))
  observeEvent(input$reset, {
    updateSelectizeInput(session, "excluir", selected = character(0))
    updateSelectInput(session, "metodo", selected = "REML")
    updateCheckboxInput(session, "knha", value = TRUE)
    updateSelectInput(session, "est_tf", selected = "L0")
  })

  # Modelos
  prueba <- reactive(if (input$knha) "knha" else "z")
  datos <- reactive({
    d <- datos_base[!datos_base$muestra %in% input$excluir, ]
    validate(need(nrow(d) >= 6 && min(table(d$formato)) >= 2,
      "Quedan muy pocas muestras. Deja al menos 6, con 2 o más de cada formato."))
    escalc(measure = "ABT", ai = alfa, mi = items, ni = n, data = d)
  })
  ajusta <- function(d, mods = NULL) {
    args <- list(yi = d$yi, vi = d$vi, slab = d$muestra, method = input$metodo, test = prueba())
    if (!is.null(mods)) args <- c(args, list(mods = mods, data = d))
    do.call(rma, args)
  }
  modelo   <- reactive(ajusta(datos()))
  m_edad   <- reactive(ajusta(datos(), ~ edad_media))
  m_form   <- reactive(ajusta(datos(), ~ formato))
  m_ambos  <- reactive(ajusta(datos(), ~ edad_media + formato))
  inf_edad <- reactive(influence(m_edad()))
  influyente <- reactive(datos()$muestra[which.max(inf_edad()$inf$cook.d)])
  m_edad2  <- reactive({
    d <- datos()
    ajusta(d[d$muestra != influyente(), ], ~ edad_media)
  })
  tf <- reactive({
    r <- tryCatch(trimfill(modelo(), estimator = input$est_tf), error = function(e) NULL)
    validate(need(r, "Este estimador no converge con las muestras seleccionadas. Prueba con otro."))
    r
  })
  m_tf  <- reactive(rma(tf()$yi, tf()$vi, method = input$metodo, test = prueba()))
  egger <- reactive(regtest(modelo()))
  multi <- reactive({
    a <- list(yi = quote(yi), V = quote(vi), random = ~ 1 | estudio/muestra, data = datos(),
              method = if (input$metodo == "ML") "ML" else "REML")
    if (input$knha) a <- c(a, list(test = "t", dfs = "contain"))
    do.call(rma.mv, a)
  })

  # Código mostrado
  opc <- reactive(sprintf('method = "%s", test = "%s"', input$metodo, prueba()))
  output$c1 <- renderText({
    ex <- input$excluir
    paste0('library(metafor)\n\n# "datos" es la tabla del apartado 1 del Anexo I\n',
      'datos[, c("muestra", "estudio", "pais", "n", "edad_media", "formato", "alfa", "items")]',
      if (length(ex)) paste0('\n\n# Muestras excluidas\ndatos <- subset(datos, !muestra %in% c(',
        paste0('"', ex, '"', collapse = ", "), '))'))
  })
  output$c2 <- renderText('# "ABT" = transformación de Bonett; ai = alfa, mi = ítems, ni = tamaño muestral
datos <- escalc(measure = "ABT", ai = alfa, mi = items, ni = n, data = datos)
print(datos[, c("muestra", "n", "alfa", "yi", "vi")])')
  output$c3 <- renderText(paste0('modelo <- rma(yi, vi, data = datos,\n              ', opc(), ')
print(summary(modelo))

# Resultado en la escala del alfa, con IC e IP
print(predict(modelo, transf = transf.iabt, digits = 3))'))
  output$c4 <- renderText('modelo$QE; modelo$QEp   # Q y su valor p
modelo$I2               # I2 (%)
modelo$tau2             # tau2
print(confint(modelo))  # intervalos de confianza de tau2 e I2')
  output$c5a <- renderText(paste0('mr_edad <- rma(yi, vi, mods = ~ edad_media, data = datos,\n               ', opc(), ')
print(summary(mr_edad))
print(predict(mr_edad, newmods = ', input$edad, ', transf = transf.iabt, digits = 3))
regplot(mr_edad, transf = transf.iabt)

# Diagnóstico y repetición sin la muestra más influyente
print(influence(mr_edad))
mr_edad_sin <- rma(yi, vi, mods = ~ edad_media, data = datos,
                   subset = muestra != "', influyente(), '",\n                   ', opc(), ')
print(summary(mr_edad_sin))'))
  output$c5b <- renderText(paste0('mr_formato <- rma(yi, vi, mods = ~ formato, data = datos,\n                  ', opc(), ')
print(summary(mr_formato))

# Alfa estimado para cada formato (0 = papel, 1 = online)
print(predict(mr_formato, newmods = c(0, 1), transf = transf.iabt, digits = 3))'))
  output$c5c <- renderText(paste0('print(aggregate(edad_media ~ formato, data = datos, FUN = mean))

mr_ambos <- rma(yi, vi, mods = ~ edad_media + formato, data = datos,\n                ', opc(), ')
print(summary(mr_ambos))'))
  output$c6 <- renderText('forest(modelo, transf = transf.iabt, slab = datos$etiqueta,
       xlab = "Alfa de Cronbach (regulación introyectada)",
       header = c("Muestra (país, formato)", "Alfa [IC 95%]"),
       refline = .70, digits = 2, order = "obs",
       alim = c(.4, .9), steps = 6,
       addpred = TRUE, mlab = "Efectos aleatorios (IC e IP 95%)")')
  output$c7 <- renderText(paste0('print(regtest(modelo))   # prueba de Egger

tf <- trimfill(modelo, estimator = "', input$est_tf, '")
print(tf)

# Reajuste con las muestras imputadas y las mismas opciones del modelo principal
modelo_tf <- rma(tf$yi, tf$vi, ', opc(), ')
print(predict(modelo_tf, transf = transf.iabt, digits = 3))

funnel(tf, xlab = "Alfa transformado (Bonett)", ylab = "Error típico", legend = FALSE)'))
  output$c8 <- renderText('print(leave1out(modelo, transf = transf.iabt, digits = 3))
print(influence(modelo))   # las muestras influyentes llevan un asterisco')
  output$c9 <- renderText(paste0('mm <- rma.mv(yi, vi, random = ~ 1 | estudio/muestra, data = datos,\n             method = "',
    if (input$metodo == "ML") "ML" else "REML", '"', if (input$knha) ', test = "t", dfs = "contain"', ')
print(mm)
print(predict(mm, transf = transf.iabt, digits = 3))',
    if (input$metodo %in% c("DL", "PM")) "\n\n# rma.mv() no admite DL ni PM, así que aquí se usa REML"))

  # Salidas completas de R
  output$r3  <- renderPrint({ m <- modelo(); print(summary(m)) })
  output$r5a <- renderPrint({ m <- m_edad(); print(summary(m)) })
  output$r5b <- renderPrint({ m <- m_form(); print(summary(m)) })
  output$r5c <- renderPrint({ m <- m_ambos(); print(summary(m)) })
  output$r9  <- renderPrint({ m <- multi(); print(m) })

  # Paso 1
  output$t1 <- renderTable({
    d <- as.data.frame(datos())
    data.frame(Muestra = d$muestra, Estudio = d$estudio, País = d$pais, n = as.integer(d$n),
               `Edad media` = formatC(d$edad_media, format = "f", digits = 1),
               Formato = as.character(d$formato), Alfa = f2(d$alfa), Ítems = as.integer(d$items),
               check.names = FALSE)
  }, striped = TRUE, align = "lllrrlrr")
  output$i1 <- renderUI({
    d <- datos()
    tagList(p(sprintf("Hay %d muestras de %d estudios, con %s participantes en total. Los alfas van de %s a %s, y %d de las %d muestras no llegan a 0.70.",
      nrow(d), length(unique(d$estudio)), format(sum(d$n), big.mark = " "), f2(min(d$alfa)), f2(max(d$alfa)), sum(d$alfa < .70), nrow(d))),
      p("Que varios alfas sean bajos no sorprende: con solo 3 ítems, el alfa tiende a ser menor que en escalas más largas."))
  })

  # Paso 2
  output$t2 <- renderTable({
    d <- datos()
    data.frame(Muestra = d$muestra, n = as.integer(d$n), Alfa = f2(d$alfa),
               `Alfa transformado (yi)` = f3(d$yi), `Varianza (vi)` = formatC(as.numeric(d$vi), format = "f", digits = 4),
               check.names = FALSE)
  }, striped = TRUE, align = "lrrrr")
  output$calc <- renderUI({
    y <- -log(1 - input$s_alfa)
    v <- 2 * input$s_k / ((input$s_k - 1) * (input$s_n - 2))
    b <- 1 - exp(-(y + c(-1, 1) * qnorm(.975) * sqrt(v)))
    p(HTML(sprintf("y = <b>%s</b>; v = <b>%s</b>. El IC del 95%% del alfa va <b>%s</b>.",
                   f3(y), formatC(v, format = "f", digits = 4), ic(b[1], b[2]))))
  })

  # Paso 3
  output$t3 <- renderTable({
    q <- alfa_de(modelo())
    data.frame(Resultado = c("Alfa medio", "Intervalo de confianza (95%)", "Intervalo de predicción (95%)"),
               Valor = c(f3(q$pred), paste(f3(q$ci.lb), "a", f3(q$ci.ub)), paste(f3(q$pi.lb), "a", f3(q$pi.ub))))
  }, align = "lr")
  output$i3 <- renderUI({
    q <- alfa_de(modelo())
    pos <- if (q$ci.ub < .70) "Todo el intervalo queda por debajo de 0.70: la fiabilidad media no alcanza el criterio convencional."
      else if (q$ci.lb >= .70) "Todo el intervalo está en 0.70 o por encima: la fiabilidad media alcanza el criterio convencional."
      else "El intervalo incluye 0.70, así que no se puede afirmar si la fiabilidad media está por encima o por debajo del criterio convencional."
    tagList(p(HTML(sprintf("El alfa medio estimado es <b>%s</b>, con un IC del 95%% %s. %s", f2(q$pred), ic(q$ci.lb, q$ci.ub), pos))),
      p(HTML(sprintf("En una nueva muestra parecida a estas, el alfa verdadero podría estar en un rango mucho más amplio: <b>%s</b>.", ic(q$pi.lb, q$pi.ub)))),
      if (!input$knha) p("Has desactivado Knapp-Hartung. Compara el IC con y sin la corrección."))
  })

  # Paso 4
  output$t4 <- renderTable({
    m <- modelo(); ci <- confint(m)$random
    data.frame(Medida = c("Q", "I²", "tau²"),
      Valor = c(sprintf("%s (gl = %d)", f2(m$QE), m$k - 1L), paste0(f2(m$I2), "%"), f3(m$tau2)),
      `IC 95% o valor p` = c(fp(m$QEp), paste0(f2(ci["I^2(%)", "ci.lb"]), "% a ", f2(ci["I^2(%)", "ci.ub"]), "%"),
        paste(f3(ci["tau^2", "ci.lb"]), "a", f3(ci["tau^2", "ci.ub"]))), check.names = FALSE)
  }, align = "lrr")
  output$i4 <- renderUI({
    m <- modelo(); q <- alfa_de(m)
    tagList(p(if (m$QEp < .05) sprintf("La prueba Q es significativa (%s): los alfas varían más de lo esperable solo por error de muestreo.", fp(m$QEp))
        else sprintf("La prueba Q no es significativa (%s). Con pocas muestras tiene poca potencia, así que no demuestra que los alfas sean iguales.", fp(m$QEp))),
      p(HTML(sprintf("Cerca del <b>%.0f%%</b> de la variabilidad se atribuye a diferencias reales entre muestras.", m$I2))),
      p(sprintf("En la práctica, eso se traduce en alfas verdaderos que podrían ir %s. Los siguientes pasos buscan qué lo explica.", ic(q$pi.lb, q$pi.ub))))
  })

  # Tabla de coeficientes común
  coefs <- function(m, nombres) data.frame(Término = nombres, Coeficiente = f3(as.numeric(m$beta)),
    `IC 95%` = paste(f3(m$ci.lb), "a", f3(m$ci.ub)), p = ifelse(m$pval < .001, "< 0.001", f3(m$pval)), check.names = FALSE)
  signif <- function(m, j = 2) m$pval[j] < .05

  # Paso 5a
  output$g5a <- renderPlot({
    par(mar = c(4.5, 4.5, 1, 1))
    regplot(m_edad(), mod = "edad_media", transf = transf.iabt, xlab = "Edad media (años)", ylab = "Alfa de Cronbach",
            bg = "#0b647088", col = "#0b6470", lcol = c("#084a53", "#9bbfc4"), shade = "#e0edef",
            label = datos()$muestra == influyente(), labsize = 1, offset = c(1.6, 2.5), bty = "l", las = 1)
  }, res = 96, alt = "Relación entre la edad media y el alfa de cada muestra")
  output$t5a <- renderTable(coefs(m_edad(), c("Constante", "Edad media (por año)")), align = "lrrr")
  output$pred_edad <- renderUI({
    q <- alfa_de(m_edad(), newmods = input$edad)
    ed <- datos()$edad_media; ed2 <- ed[datos()$muestra != influyente()]
    tagList(p(HTML(sprintf("Alfa estimado: <b>%s</b> (IC del 95%% %s).", f2(q$pred), ic(q$ci.lb, q$ci.ub)))),
      if (input$edad > max(ed)) p(class = "aviso", "No hay muestras de esa edad: es una extrapolación.")
      else if (input$edad > max(ed2)) p(class = "aviso", sprintf("A partir de %s años solo hay una muestra (%s), así que esta estimación es muy poco fiable.",
        formatC(max(ed2), format = "f", digits = 1), influyente())))
  })
  output$t5inf <- renderTable({
    a <- m_edad(); b <- m_edad2(); co <- inf_edad()$inf$cook.d
    data.frame(Modelo = c("Con todas las muestras", paste("Sin", influyente())),
      `Pendiente de la edad` = f3(c(a$beta[2], b$beta[2])), p = ifelse(c(a$pval[2], b$pval[2]) < .001, "< 0.001", f3(c(a$pval[2], b$pval[2]))),
      `R²` = paste0(formatC(c(a$R2, b$R2), format = "f", digits = 0), "%"),
      `Alfa a los 25 años` = f2(c(alfa_de(a, newmods = 25)$pred, alfa_de(b, newmods = 25)$pred)), check.names = FALSE)
  }, align = "lrrrr")
  output$i5a <- renderUI({
    m <- m_edad(); b <- m_edad2(); d <- datos(); co <- sort(inf_edad()$inf$cook.d, decreasing = TRUE)
    ed <- d$edad_media[d$muestra == influyente()]
    tagList(p(if (signif(m)) sprintf("Las muestras de más edad tienden a tener alfas más %s (%s). La edad explica en torno al %.0f%% de la heterogeneidad.",
          if (m$beta[2] > 0) "altos" else "bajos", fp(m$pval[2]), m$R2)
        else sprintf("No se detecta una relación clara entre la edad y el alfa (%s).", fp(m$pval[2]))),
      p(HTML(sprintf("La muestra más influyente es <b>%s</b> (%s años), con una distancia de Cook de %s; la siguiente tiene %s. Sin ella, la pendiente pasa de %s a %s (%s).",
        influyente(), formatC(ed, format = "f", digits = 1), f2(co[1]), f2(co[2]), f3(m$beta[2]), f3(b$beta[2]), fp(b$pval[2])))),
      if (co[1] > 1) p("Una distancia tan alta indica que la pendiente depende mucho de esa muestra. Hay que informar de ambos resultados."),
      p("El R² es muy impreciso con tan pocas muestras: tómalo como orientativo."))
  })

  # Paso 5b
  output$t5b <- renderTable({
    q <- alfa_de(m_form(), newmods = c(0, 1))
    data.frame(Formato = c("Papel", "Online"), Muestras = as.integer(table(datos()$formato)), `Alfa estimado` = f2(q$pred),
               `IC 95%` = paste(f2(q$ci.lb), "a", f2(q$ci.ub)), check.names = FALSE)
  }, align = "lrrr")
  output$i5b <- renderUI({
    m <- m_form(); q <- alfa_de(m, newmods = c(0, 1))
    tagList(p(sprintf("El alfa estimado es %s en papel y %s online. %s", f2(q$pred[1]), f2(q$pred[2]),
      if (signif(m)) sprintf("La diferencia es significativa (%s).", fp(m$pval[2]))
      else sprintf("La diferencia no es significativa (%s): los datos no permiten afirmar que el formato influya.", fp(m$pval[2])))),
      p(sprintf("El formato explica el %.0f%% de la heterogeneidad según el R².", m$R2)))
  })

  # Paso 5c
  output$porque5c <- renderUI({
    e <- tapply(datos()$edad_media, datos()$formato, mean)
    p(sprintf("La edad media es de %.2f años en las muestras de papel y de %.2f en las online. Cuando dos moderadores van unidos, sus efectos se confunden y no se sabe a cuál atribuir las diferencias si se analizan por separado.", e["papel"], e["online"]))
  })
  output$t5c <- renderTable(coefs(m_ambos(), c("Constante", "Edad media (por año)", "Formato online")), align = "lrrr")
  output$i5c <- renderUI({
    a <- m_edad(); m <- m_ambos()
    tagList(p(sprintf("Sola, la edad daba %s. Teniendo en cuenta el formato, da %s, y la pendiente pasa de %s a %s.",
        fp(a$pval[2]), fp(m$pval[2]), f3(a$beta[2]), f3(m$beta[2]))),
      p(if (signif(a) && !signif(m)) "La edad deja de ser significativa. Si la pendiente apenas cambia, lo que ha aumentado es sobre todo la incertidumbre: se estima un coeficiente más con las mismas muestras."
        else if (signif(m)) "La edad sigue siendo significativa al controlar el formato."
        else "La edad no es significativa en ninguno de los dos modelos."),
      p(sprintf("El formato %s (%s).", if (signif(m, 3)) "también muestra un efecto propio" else "no muestra un efecto propio claro", fp(m$pval[3]))))
  })

  # Paso 6
  dibuja_bosque <- function() {
    par(mar = c(4, 1, 0, 1))
    forest(modelo(), transf = transf.iabt, slab = datos()$etiqueta,
           xlab = "Alfa de Cronbach (regulación introyectada)",
           header = c("Muestra (país, formato)", "Alfa [IC 95%]"),
           refline = .70, digits = 2, order = "obs", alim = c(.4, .9), steps = 6,
           addpred = TRUE, mlab = "Efectos aleatorios (IC e IP 95%)")
  }
  output$g6 <- renderPlot(dibuja_bosque(), res = 96, alt = "Gráfico de bosque del metaanálisis")
  output$i6 <- renderUI({
    d <- datos(); hi <- 1 - exp(-(d$yi + qnorm(.975) * sqrt(d$vi))); lo <- 1 - exp(-(d$yi - qnorm(.975) * sqrt(d$vi)))
    p(sprintf("En %d de las %d muestras, el IC queda entero por debajo de 0.70, y en %d, entero por encima. Fíjate también en que las muestras con alfas más altos suelen tener cuadrados pequeños: esa pista reaparece en el paso 7.",
              sum(hi < .70), nrow(d), sum(lo > .70)))
  })
  output$d6 <- downloadHandler("forest_plot.png", function(file) {
    png(file, width = 2200, height = 1500, res = 220); on.exit(dev.off()); dibuja_bosque()
  })

  # Paso 7
  dibuja_embudo <- function() {
    par(mar = c(4.5, 4.5, 1, 1))
    funnel(tf(), xlab = "Alfa transformado (Bonett)", ylab = "Error típico", legend = FALSE)
  }
  output$g7 <- renderPlot(dibuja_embudo(), res = 96, alt = "Gráfico de embudo con las muestras imputadas")
  output$d7 <- downloadHandler("funnel_plot.png", function(file) {
    png(file, width = 1800, height = 1500, res = 220); on.exit(dev.off()); dibuja_embudo()
  })
  output$t7 <- renderTable({
    a <- alfa_de(modelo()); b <- alfa_de(m_tf())
    data.frame(Modelo = c("Original", "Con trim-and-fill"), Muestras = c(modelo()$k, m_tf()$k), Alfa = f3(c(a$pred, b$pred)),
      `IC 95%` = paste(f3(c(a$ci.lb, b$ci.lb)), "a", f3(c(a$ci.ub, b$ci.ub))), check.names = FALSE)
  }, align = "lrrr")
  output$i7 <- renderUI({
    e <- egger(); d <- datos(); a <- alfa_de(modelo())$pred; b <- alfa_de(m_tf())$pred
    r <- cor(sqrt(d$vi), d$yi)
    tagList(p(if (e$pval < .05) paste0("La prueba de Egger detecta asimetría (", fp(e$pval), "). ",
          if (r > 0) "Las muestras pequeñas tienden a tener alfas más altos." else "Las muestras pequeñas tienden a tener alfas más bajos.")
        else paste0("La prueba de Egger no detecta asimetría (", fp(e$pval), "), aunque con pocas muestras tiene poca potencia.")),
      p(if (tf()$k0 == 0) "Trim-and-fill no añade ninguna muestra."
        else sprintf("Trim-and-fill añade %d %s, y el alfa medio pasa de %s a %s.", tf()$k0,
          if (tf()$k0 == 1) "muestra" else "muestras", f3(a), f3(b))),
      p("Presenta este ajuste como un análisis de sensibilidad, no como el valor corregido."))
  })

  # Paso 8
  l1o <- reactive(leave1out(modelo(), transf = transf.iabt))
  output$t8 <- renderTable({
    l <- l1o(); i <- influence(modelo())
    data.frame(`Muestra excluida` = datos()$etiqueta, `Alfa medio` = f3(l$estimate),
      `IC 95%` = paste(f3(l$ci.lb), "a", f3(l$ci.ub)), `I²` = paste0(formatC(l$I2, format = "f", digits = 1), "%"),
      `Distancia de Cook` = f3(i$inf$cook.d), Influyente = ifelse(i$is.infl, "Sí", "No"), check.names = FALSE)
  }, striped = TRUE, align = "lrrrrl")
  output$i8 <- renderUI({
    l <- l1o(); n <- datos()$muestra[which(influence(modelo())$is.infl)]
    tagList(p(sprintf("Al quitar una muestra cada vez, el alfa medio va de %s a %s: una diferencia máxima de %s.",
        f3(min(l$estimate)), f3(max(l$estimate)), f3(diff(range(l$estimate))))),
      p(if (length(n)) paste0("Metafor marca como influyentes: ", paste(n, collapse = ", "), ".") else "Metafor no marca ninguna muestra como influyente en el modelo global."),
      p("Ojo: esto se refiere solo al alfa medio. Una muestra puede influir poco aquí y mucho en una metarregresión, como se ve en el paso 5a."))
  })

  # Paso 9
  output$t9 <- renderTable({
    a <- alfa_de(modelo()); b <- alfa_de(multi())
    data.frame(Modelo = c("Efectos aleatorios (paso 3)", "Multinivel"), Alfa = f3(c(a$pred, b$pred)),
      `IC 95%` = paste(f3(c(a$ci.lb, b$ci.lb)), "a", f3(c(a$ci.ub, b$ci.ub))),
      `IP 95%` = paste(f3(c(a$pi.lb, b$pi.lb)), "a", f3(c(a$pi.ub, b$pi.ub))), check.names = FALSE)
  }, align = "lrrr")
  output$i9 <- renderUI({
    m <- multi(); a <- alfa_de(modelo())$pred; b <- alfa_de(m)$pred; r <- sum(table(datos()$estudio) > 1)
    tagList(p(sprintf("El alfa medio es %s con el modelo multinivel y %s con el del paso 3. %s", f3(b), f3(a),
        if (abs(a - b) < .01) "La conclusión no cambia." else "Conviene informar de ambos.")),
      p(sprintf("La varianza estimada es %s entre estudios y %s entre muestras de un mismo estudio.", f3(m$sigma2[1]), f3(m$sigma2[2]))),
      p(if (r == 0) "Con las muestras seleccionadas, ningún estudio aporta más de una, así que los dos niveles no se pueden separar."
        else sprintf("Solo %s más de una muestra, así que hay muy poca información para separar los dos niveles. No se puede concluir que no haya dependencia.",
          if (r == 1) "un estudio aporta" else paste(r, "estudios aportan"))))
  })

  # Resumen
  output$resumen <- renderUI({
    m <- modelo(); q <- alfa_de(m); e <- m_edad(); fo <- m_form(); a <- m_ambos()
    tagList(
      p(HTML(sprintf("<b>¿Cuál es el alfa medio?</b> %s, con un IC del 95%% %s (%d muestras).", f2(q$pred), ic(q$ci.lb, q$ci.ub), m$k))),
      p(HTML(sprintf("<b>¿Cuánto varía?</b> I² = %.0f%%. En una nueva muestra, el alfa verdadero podría ir %s.", m$I2, ic(q$pi.lb, q$pi.ub)))),
      p(HTML(sprintf("<b>¿Qué lo explica?</b> Edad: %s por separado y %s al controlar el formato. Formato: %s por separado. En el efecto de la edad, la muestra más influyente es %s.",
        fp(e$pval[2]), fp(a$pval[2]), fp(fo$pval[2]), influyente()))),
      p(HTML("<b>Implicación práctica.</b> No conviene dar por buena la fiabilidad publicada en otros estudios: hay que calcularla e informarla en cada muestra.")))
  })
}

shinyApp(ui, server)
