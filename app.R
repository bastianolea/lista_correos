{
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
} |>
  suppressPackageStartupMessages()

# modo <- "prueba"
modo <- "suscribir"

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


# interfaz ----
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
  # gfonts::setup_font("eb-garamond", "fonts")
  # gfonts::setup_font("atkinson-hyperlegible", "fonts")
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
    HTML(
      "Ingresa tu correo electrónico para recibir correos mensuales sobre R y el contenido de mi <a href='https://bastianolea.rbind.io/blog/' target='_blank'>blog de análisis de datos con R.</a>"
    )
  ),

  ## input ----
  # correo y captcha (suma simple, generada en el servidor) en una misma fila
  div(
    style = "display: flex; flex-wrap: wrap; align-items: baseline; gap: 12px;",
    div(
      style = "flex: 1 1 250px;",
      textInput(
        "correo",
        label = NULL,
        value = NULL,
        placeholder = "Correo electrónico",
        width = "100%"
      )
    ),
    div(
      style = "display: flex; align-items: baseline; gap: 8px;",
      div(
        style = "white-space: nowrap; font-size: 110%;",
        textOutput("captcha_pregunta", inline = TRUE)
      ),
      textInput(
        "captcha",
        label = NULL,
        placeholder = "Resultado",
        width = "110px"
      )
    )
  ),

  # honeypot: campo oculto para humanos, que los bots suelen rellenar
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

  actionButton(
    "guardar",
    label = "Suscribirse"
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
  observe(
    if (nchar(input$correo) < 5 | nchar(input$correo) > 50) {
      disable("guardar")
    } else {
      enable("guardar")
    }
  )

  # captcha ----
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
      "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$"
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
  datos <- reactive({
    req(validar())
    req(verificacion() == "ok")

    tibble(
      correo = correo(),
      fecha = now(),
      accion = modo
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

    resultado <- tryCatch(
      dbAppendTable(db_con, "lista_correos_blog", datos()),
      error = function(e) {
        # se registra el error, no el correo (dato personal)
        message("error al escribir en la base: ", conditionMessage(e))
        NA_integer_
      }
    )

    if (isTRUE(resultado == 1)) {
      message("datos escritos!")
      showNotification("Correo guardado en la lista")
      disable("guardar")
      updateActionButton(session, "guardar", label = "Listo!")
    } else {
      warning("no se escribieron datos")
      showNotification("Error al guardar correo en la lista!", type = "warning")
    }
  })
}


shinyApp(ui, server)
