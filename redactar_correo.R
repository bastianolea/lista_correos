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
contenido <- yaml::read_yaml("contenido/2026-12-03.yml")

fecha <- contenido |>
  purrr::pluck("meta", 1, "fecha") |>
  lubridate::ymd()

# noticias
noticias_blog <- map(
  contenido$noticias,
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
  contenido$publicaciones,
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

# novedades
novedades_blog <- map(
  contenido$novedades,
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

# filas de artículos ----
# block_articles() admite máximo 3 artículos, todos en una sola fila,
# por lo que se crea un bloque por cada grupo de 3
# las filas incompletas se rellenan con artículos vacíos (marcados con
# `relleno-articulo`, para luego volverlos transparentes) y así todas las
# columnas tienen el mismo ancho; una sección de una sola fila no se rellena
articulo_relleno <- function() {
  article(
    title = "",
    content = div(class = "relleno-articulo", HTML("&nbsp;"))
  )
}

crear_filas_articulos <- function(lista_articulos, columnas_por_fila = 3) {
  grupos <- ceiling(seq_along(lista_articulos) / columnas_por_fila)
  hay_varias_filas <- max(grupos) > 1

  lista_articulos |>
    split(grupos) |>
    unname() |>
    map(\(grupo_articulos) {
      faltantes <- columnas_por_fila - length(grupo_articulos)

      if (hay_varias_filas && faltantes > 0) {
        grupo_articulos <- c(grupo_articulos, rerun_relleno(faltantes))
      }
      do.call(block_articles, grupo_articulos)
    })
}

rerun_relleno <- function(cantidad) {
  map(seq_len(cantidad), \(i) articulo_relleno())
}

filas_noticias <- crear_filas_articulos(noticias_blog)
filas_publicaciones <- crear_filas_articulos(publicaciones_blog)
filas_novedades <- crear_filas_articulos(novedades_blog)

# generar email ----
email <- compose_email(
  body = do.call(
    blocks,
    c(
      list(
        block_title(
          h1(
            "Noticias y tutoriales sobre R",
            style = tipografia_titulos
          )
        ),
        # bajada del correo
        block_text(
          md(contenido$introduccion)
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
        )
      ),
      filas_noticias,
      list(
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
        )
      ),
      filas_publicaciones,
      list(
        # novedades
        block_title(
          h2("Novedades", style = tipografia_titulos)
        ),
        block_text(
          p(
            style = tipografia,
            "Comparto cosas interesantes sobre R, como eventos, artículos, y más:"
          )
        )
      ),
      filas_novedades,
      list(
        # cierre
        block_text(
          md(contenido$cierre)
        )
      )
    )
  ),
  # final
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
  aplicar_estilo() |>
  ocultar_relleno()

email
