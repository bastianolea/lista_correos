library(blastula)
library(glue)
library(shiny)
library(purrr)
library(stringr)

# colores y tipografías del tema de la app
color <- list(
  fondo = "#EAD1FA",
  texto = "#553A74",
  primario = "#6E3A98",
  secundario = "#9069C0"
)

# sin comillas internas para no romper los atributos style
tipografia_titulos <- "EB Garamond, Garamond, Georgia, serif"
tipografia_texto <- "Atkinson Hyperlegible, Helvetica, Arial, sans-serif"

tipografia <- glue("font-family: {tipografia_texto};")
titulos <- glue("font-family: {tipografia_titulos};")



# blastula fija los fondos en su plantilla (gris externo, blanco interno),
# por lo que se reemplazan en el html ya generado
aplicar_fondo <- function(
    correo, 
    color_tabla = color$fondo, 
    color_externo = color$fondo
    ) {
  reemplazar_fondos <- function(html) {
    html |>
      str_replace_all("background-color:\\s*#f6f6f6", glue("background-color:{color_externo}")) |>
      str_replace_all("background-color:\\s*white", glue("background-color:{color_tabla}"))
  }
  
  # el objeto guarda el html en dos campos y ambos deben coincidir
  correo$html_str <- reemplazar_fondos(correo$html_str)
  correo$html_html <- correo$html_html |> as.character() |> reemplazar_fondos() |> HTML()
  correo
}

# blastula no permite estilizar los articles, así que se agrega padding
# a cada celda <td class="article"> en el html ya generado
aplicar_espaciado <- function(correo, padding = "18px") {
  agregar_padding <- function(html) {
    html |>
      str_replace_all(
        '<td class="article"([^>]*)>',
        glue('<td class="article"\\1 style="padding:{padding};box-sizing:border-box;">')
      )
  }
  
  correo$html_str <- agregar_padding(correo$html_str)
  correo$html_html <- correo$html_html |> as.character() |> agregar_padding() |> HTML()
  correo
}

# fondo y bordes redondeados para cada cuadro de artículo; se agrega al style
# de la celda <td class="article">, o se crea si la celda no tiene style
aplicar_cuadros <- function(correo, color_cuadro = "#E1C7F4", radio_borde = "6px") {
  estilo_cuadro <- glue("background-color:{color_cuadro};border-radius:{radio_borde};")
  
  agregar_estilo_cuadro <- function(html) {
    html |>
      # celdas que ya tienen style
      str_replace_all(
        '(<td class="article"[^>]*? style=")',
        glue('\\1{estilo_cuadro}')
      ) |>
      # celdas sin style
      str_replace_all(
        '<td class="article"((?:(?! style=)[^>])*)>',
        glue('<td class="article"\\1 style="{estilo_cuadro}">')
      ) |>
      # imágenes de los artículos (las externas; los espaciadores son cid:)
      str_replace_all(
        '(<img src="http[^"]*"[^>]*? style=")',
        glue('\\1border-radius:{radio_borde};')
      )
  }
  
  correo$html_str <- agregar_estilo_cuadro(correo$html_str)
  correo$html_html <- correo$html_html |> as.character() |> agregar_estilo_cuadro() |> HTML()
  correo
}

# contenido ----
# posts recientes del blog
posts_blog <- list(
  list(
    titulo = "Plantilla de app Shiny con selector de regiones y comunas de Chile",
    descripcion = "Plantilla de app Shiny con selector de regiones y comunas de Chile, basada en el paquete territorial.",
    imagen = "https://bastianolea.rbind.io/blog/2026-11-19/shiny-plantilla-featured.png",
    url = "https://bastianolea.rbind.io/blog/2026-11-19/"
  ),
  list(
    titulo = "Entornos reproducibles para análisis de datos con renv",
    descripcion = "Mejora la reproducibilidad de tus análisis fijando las versiones de los paquetes que usas.",
    imagen = "https://bastianolea.rbind.io/blog/renv/renv_featured.png",
    url = "https://bastianolea.rbind.io/blog/renv/"
  ),
  list(
    titulo = "poblador: datos de población de Chile",
    descripcion = "Paquete con datos oficiales de población de Chile y funciones para agregarlos a tablas de comunas o regiones.",
    imagen = "https://bastianolea.rbind.io/blog/poblador/hex-featured.png",
    url = "https://bastianolea.rbind.io/blog/poblador/"
  )
)

# generar artículos ----
# un artículo por post; block_articles() los recibe como argumentos separados
articulos_blog <- map(
  posts_blog,
  \(post) {
    article(
      image = post$imagen,
      title = h2(
        post$titulo,
        style = glue("color: {color$texto}; {titulos}")
      ),
      content = div(
        style = glue('color: {color$texto}; {tipografia}'),
        p(post$descripcion),
        p(
          tags$a(
            href = post$url,
            style = glue('color: {color$secundario}; font-weight: bold;'),
            "Leer publicación →"
          )
        )
      )
    )
  }
)

# generar email ----
email <- compose_email(
  body = blocks(
    block_title(
      h1(
        "Noticias y tutoriales sobre R",
        style = glue("color: {color$texto}; {titulos}")
      )
    ),
    # bajada del correo
    block_text(
      p(
        style = glue('color: {color$texto}; {tipografia}'),
        "Estos son algunos de los posts más recientes del",
        tags$a(
          href = 'https://bastianolea.rbind.io/blog/',
          style = glue('color: {color$secundario};'),
          "blog de análisis y visualización de datos con R"
        ),
        "de",
        tags$a(
          href = 'https://bastimapache.cl',
          style = glue('color: {color$secundario};'),
          "Bastián Olea Herrera,"
        ),
        "sociólogx y analista de datos."
      )
    ),
    # cuadritos de artículos
    do.call(block_articles, articulos_blog)
  ),
  footer = blocks(
    block_text(
      p(
        style = glue('color: {color$texto}; {tipografia}'),
        "Recibes estos correos porque alguna vez te suscribiste a la lista de correos de",
        tags$a(
          href = 'https://bastianolea.rbind.io/blog/',
          style = glue('color: {color$secundario};'),
          "mi blog."
        )
      )
    ),
    block_text(
      p(
        style = glue('color: {color$texto}; {tipografia}'),
        "Si deseas dejar de recibir estos correos,",
        tags$a(
          "entra aquí para desuscribirte",
          href = "https://bastianolea-lista-correos.share.connect.posit.cloud/?modo=desuscribir",
          style = glue('color: {color$secundario};')
        )
      )
    )
  )
) |>
  aplicar_fondo() |>
  aplicar_espaciado() |>
  aplicar_cuadros()

email
