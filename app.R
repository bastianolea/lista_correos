library(shiny)
library(bslib)
library(dplyr)
library(stringr)
library(shinydisconnect)
library(shinycssloaders)
library(DBI)
library(RPostgres)
library(shinyjs)
library(pool)
library(lubridate)

# modo <- "prueba"
# modo <- "suscribir"

# conectarse a la base
db_con <- pool::dbPool(
  RPostgres::Postgres(),
  dbname = "postgres",
  host = Sys.getenv("db_host"),
  port = Sys.getenv("db_port"),
  user = Sys.getenv("db_user"),
  password = Sys.getenv("db_pass")
)

# cerrar el pool al detener la app
onStop(function() pool::poolClose(db_con))

ui <- page_fluid(
  style = "max-width: 700px; padding: 24px;",
  title = "Bastián Olea: Lista de correos",
  lang = "es",
  useShinyjs(),

  # tema
  theme = bs_theme(
    fg = "#553A74",
    bg = "#EAD1FA",
    primary = "#6E3A98",
    secondary = "#6E3A98",
    font_scale = 1.1,
    base_font = "Atkinson Hyperlegible",
    heading_font = "EB Garamond"
  ),

  # tipografía para html, instalada con gfonts::setup_font()
  tags$link(rel = "stylesheet", href = "fonts/css/atkinson-hyperlegible.css"),
  tags$link(rel = "stylesheet", href = "fonts/css/eb-garamond.css"),

  # estilos
  includeCSS("styles.css"),

  # mensaje en caso de desconexión
  disconnectMessage(
    refresh = "Volver a cargar",
    background = "#916FC3",
    colour = "#EAD1FA",
    refreshColour = "#CBACE2",
    overlayColour = "#EAD1FA",
    size = 14,
    text = "La aplicación se desconectó. Vuelve a cargar la página."
  ),

  h2("Lista de correos"),

  div(
    style = "margin-bottom: 32px;",
    htmlOutput("texto")
  ),

  ## input ----
  layout_columns(
    col_widths = breakpoints(sm = c(12, 12), md = c(8, 4)),
    fill = FALSE,

    # correo
    textInput(
      "correo",
      label = "Correo electrónico",
      placeholder = "nombre@ejemplo.com",
      width = "100%"
    ),

    # captcha
    textInput(
      "captcha",
      label = tagList(
        "Verificación: ",
        textOutput("captcha_pregunta", inline = TRUE)
      ),
      placeholder = "Resultado",
      width = "100%"
    )
  ),

  # honeypot
  div(
    style = "position: absolute; left: -9999px; height: 0; overflow: hidden;",
    `aria-hidden` = "true",
    tags$label(`for` = "sitio_web", "No llenar este campo"),
    tags$input(
      id = "sitio_web",
      type = "text",
      class = "shiny-input-text",
      name = "sitio_web",
      tabindex = "-1",
      autocomplete = "off"
    )
  ),

  # puede ser "suscribirse" o "desuscribirse" dependiendo del modo
  actionButton(
    "guardar",
    label = "Suscribirse",
    class = "btn-primary"
  ),

  # enter aprieta el botón
  tags$script(HTML(
    "$(document).on('keypress', '#correo, #captcha', function(e) {
    if (e.which === 13) {
      $('#guardar').click();
    }
  });"
  )),

  div(
    style = "font-size: 80%; margin-top: 24px;",
    markdown(
      "Esta página también es una [aplicación Shiny](https://bastianolea.rbind.io/blog/shiny/) desarrollada en R!"
    )
  )
)

server <- function(input, output, session) {
  # validación mínima de input
  observe({
    # un valor nulo (cliente manipulado) se trata como vacío en vez de fallar
    largo_correo <- nchar(input$correo %||% "")

    if (length(largo_correo) != 1 || is.na(largo_correo) || largo_correo < 5 || largo_correo > 50) {
      disable("guardar")
    } else {
      enable("guardar")
    }
  })

  # modo ----
  # obtiene el parámetro desde la url
  parametros <- reactive({
    parseQueryString(session$clientData$url_search)
  })
  # ?modo=desuscribir

  # por defecto la app corre en modo "suscribir"
  # si se pone el parámetro "desuscribir", cambia el texto de la app y el botón,
  # y el registro en la base de datos indica la desuscripción
  modo <- reactive({
    parametro <- parametros()$modo

    if (is.null(parametro) || parametro == "") {
      modo <- "suscribir"
    } else if (parametro == "prueba") {
      modo <- "prueba"
    } else if (parametro == "desuscribir") {
      modo <- "desuscribir"
    } else {
      modo <- "suscribir"
    }
    message("modo: ", modo)
    return(modo)
  })

  # cambiar el botón para desuscribir
  observe({
    if (modo() == "desuscribir") {
      updateActionButton(
        session,
        "guardar",
        label = "Desuscribirse",
        icon = icon("square-xmark", lib = "font-awesome")
      )
    }
  })

  # texto de la app dependiendo de si se quiere desuscribir o suscribir (normal)
  output$texto <- renderUI({
    if (modo() == "desuscribir") {
      markdown(
        "Ingresa tu correo para **dejar de recibir correos electrónicos** de la lista. Puedes volver a suscribirte cuando quieras!"
      )
    } else {
      markdown(
        "Ingresa tu correo electrónico para recibir correos mensuales sobre R y el contenido de mi [blog de análisis de datos con R](https://bastianolea.rbind.io/blog/)."
      )
    }
  })

  # captcha ----
  # suma aleatoria para probar bots
  nueva_suma <- function() sample(1:9, 2)
  suma <- reactiveVal(nueva_suma())

  output$captcha_pregunta <- renderText({
    paste(suma()[1], "+", suma()[2], "=")
  })

  # verificación anti-bots, sólo al apretar el botón
  verificacion <- reactive({
    respuesta <- suppressWarnings(as.integer(str_squish(input$captcha)))

    if (isTruthy(input$sitio_web)) {
      "bot"
    } else if (!isTRUE(respuesta == sum(suma()))) {
      "captcha"
    } else {
      "ok"
    }
  }) |>
    bindEvent(input$guardar)

  # revisar si erró en el captcha o si se activó el honeypot
  observe({
    req(validar())

    if (verificacion() == "captcha") {
      showNotification(
        "La suma es incorrecta, inténtalo de nuevo",
        type = "warning"
      )
      suma(nueva_suma())
      updateTextInput(session, "captcha", value = "")
    } else if (verificacion() == "bot") {
      # simula éxito sin guardar nada
      message("honeypot activado, no se guarda")
      showNotification("Correo guardado en la lista")
      disable("guardar")
      updateActionButton(session, "guardar", label = "Listo!")
    }
  })

  # correo ----
  # limpiar input de correo
  correo <- reactive({
    req(input$correo)
    message("limpiando correo")
    input$correo |>
      str_to_lower() |>
      str_squish() |>
      str_trim()
  }) |>
    bindEvent(input$guardar)

  # validar ----
  # validar si es un correo válido
  # sólo cuando se aprieta el botón
  validar <- reactive({
    req(input$correo)
    message("validando correo")

    direccion_valida <- stringr::str_detect(
      correo(),
      "^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z0-9-]+$"
    )

    largo_valido <- nchar(correo()) >= 5 & nchar(correo()) <= 50

    # todas deben pasar
    all(c(direccion_valida, largo_valido))
  }) |>
    bindEvent(input$guardar)

  # mensaje si no es válido
  observe({
    if (!validar()) {
      disable("guardar")
      showNotification("El correo electrónico no es válido", type = "warning")
    } else {
      enable("guardar")
    }
  })

  # escribir ----
  # generar datos de registro
  datos <- reactive({
    req(validar())
    req(verificacion() == "ok")

    tibble(
      correo = correo(),
      fecha = now(), # fecha y hora reales
      accion = modo() # depende del parámetro de url, pero por defecto es "suscribir"
    )
  })

  # guardar en base de datos
  observe({
    req(correo())
    req(validar())
    req(datos())
    req(nrow(datos()) == 1)

    # browser()
    message("escribiendo datos…")

    # escribir
    resultado <- tryCatch(
      dbAppendTable(db_con, "lista_correos_blog", datos()),
      error = function(e) {
        # se registra el error, no el correo (dato personal)
        message("error al escribir en la base: ", conditionMessage(e))
        NA_integer_
      }
    )

    # si se confirmó la escritura en la base
    if (isTRUE(resultado == 1)) {
      message("datos escritos!")
      # mensaje dependiendo de si se suscribe o desuscribe
      if (modo() == "desuscribir") {
        showNotification("Correo eliminado de la lista")
        disable("guardar")
        updateActionButton(session, "guardar", label = "Chaito!")
      } else {
        showNotification("Correo guardado en la lista")
        disable("guardar")
        updateActionButton(session, "guardar", label = "Listo!")
      }
    } else {
      warning("no se escribieron datos")
      showNotification("Error al guardar correo en la lista!", type = "warning")
    }
  })
}


shinyApp(ui, server)
