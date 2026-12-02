{
  library(shiny)
  library(bslib)
  library(dplyr)
  library(stringr)
  library(shinydisconnect)
  library(shinycssloaders)
  library(DBI)
  library(RPostgres)
} |>
  suppressPackageStartupMessages()

# conectarse a la base
db_con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = "postgres",
  host = Sys.getenv("db_host"),
  port = Sys.getenv("db_port"),
  user = Sys.getenv("db_user"),
  password = Sys.getenv("db_pass")
)


# interfaz ----
ui <- page_fluid(
  style = "max-width: 700px; padding: 24px;",
  title = "Bastián Olea: Buscador",
  lang = "es",

  # tema
  theme = bs_theme(
    fg = "#553A74",
    bg = "#EAD1FA",
    primary = "#6E3A98",
    secondary = "#6E3A98",
    font_scale = 1.1,
    # base_font = font_google("Atkinson Hyperlegible"),
    # heading_font = font_google("EB Garamond"),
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

  # # iframeResizer: permite que la página padre ajuste el alto del iframe al contenido
  # tags$script(src = "iframeResizer.contentWindow.min.js"),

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
  textInput(
    "correo",
    NULL,
    value = NULL,
    placeholder = "Correo electrónico",
    width = "100%"
  ),

  actionButton(
    "guardar",
    label = "Suscribirse"
  ),

  helpText("bastianolea@gmail.com"),

  # salida en html de resultados
  htmlOutput("resultado") |>
    withSpinner(proxy.height = "128px", color = "#8F6AC0", type = 7)
)

server <- function(input, output, session) {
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
  validar <- reactive({
    req(input$correo)
    req(nchar(input$correo) > 4)

    message("validando correo")
    stringr::str_detect(correo(), "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$")
  }) |>
    bindEvent(input$guardar)

  # # mensaje ----
  # output$resultado <- renderUI({
  #   req(input$guardar)
  #
  #   if (validar()) {
  #     message("correo válido: ", correo())
  #     tags$p(
  #       "Correo válido. ¡Te has suscrito exitosamente!",
  #       style = "color: green;"
  #     )
  #   } else {
  #     message("correo no válido: ", correo())
  #     tags$p(
  #       "Por favor ingresa un correo electrónico válido.",
  #       style = "color: red;"
  #     )
  #   }
  # }) |>
  #   bindEvent(input$guardar)

  # escribir ----
  datos <- reactive({
    tibble(
      correo = correo(),
      fecha = now()
    )
  })

  # guardar en base de datos
  observe({
    req(correo())
    req(input$guardar)
    req(validar() == TRUE)
    req(nrow(datos()) == 1)

    # browser()
    message("escribiendo datos…")

    resultado <- dbAppendTable(db_con, "lista_correos_blog", datos())

    if (resultado == 1) {
      message("datos escritos!")
      showNotification("Correo guardado en la lista")
    } else {
      warning("no se escribieron datos")
      showNotification("Error al guardar correo en la lista", type = "warning")
    }
  })
}


shinyApp(ui, server)
