library(blastula)
library(glue)
library(shiny)
library(purrr)
library(stringr)
library(dplyr)

source("funciones.R")

# estilos ----
# colores y tipografías del tema de la app
color <- list(
  fondo = "#EAD1FA",
  texto = "#553A74",
  primario = "#6E3A98",
  secundario = "#9069C0"
)

# sin comillas internas para no romper los atributos style
tipografia <- glue(
  "font-family: Atkinson Hyperlegible, Helvetica, Arial, sans-serif;"
)
tipografia_titulos <- glue(
  "font-family: EB Garamond, Garamond, Georgia, serif;"
)


# generar artículos ----
# a partir de datos YAML en carpeta `datos`
posts_blog <- yaml::read_yaml("datos/datos.yml")

# noticias
noticias_blog <- map(
  posts_blog$noticias,
  \(post) {
    article(
      title = h3(
        md(post$titulo),
        style = tipografia_titulos
      ),
      content = div(
        style = tipografia,
        md(post$descripcion),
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


# publicaciones
publicaciones_blog <- map(
  posts_blog$publicaciones,
  \(post) {
    article(
      image = post$imagen,
      title = h3(
        md(post$titulo),
        style = tipografia_titulos
      ),
      content = div(
        style = tipografia,
        md(post$descripcion),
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
        style = tipografia_titulos
      )
    ),
    # bajada del correo
    block_text(
      md(posts_blog$introduccion)
    ),
    # noticias de R
    block_title(
      h2("Noticias", style = tipografia_titulos)
    ),
    block_text(
      p(
        style = tipografia,
        "Aquí hay algunas noticias recientes sobre R que podrían interesarte:"
      )
    ),
    do.call(block_articles, noticias_blog),
    # publicaciones mías
    block_title(
      h2("Tutoriales", style = tipografia_titulos)
    ),
    block_text(
      p(
        style = tipografia,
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
    do.call(block_articles, publicaciones_blog)
  ),
  footer = blocks(
    block_text(
      p(
        style = tipografia,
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
        style = tipografia,
        "Si deseas dejar de recibir estos correos,",
        tags$a(
          "entra aquí para desuscribirte",
          href = "https://bastianolea-lista-correos.share.connect.posit.cloud/?modo=desuscribir",
          style = glue('color: {color$secundario};')
        )
      )
    )
  )
)

email

# personalizar correo
email <- email |>
  aplicar_fondo() |>
  aplicar_espaciado() |>
  aplicar_cuadros() |>
  aplicar_estilo()

email
