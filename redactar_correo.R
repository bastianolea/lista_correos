# library(blastula)
# library(glue)
#
# # colores y tipografías del tema de la app
# color_fondo <- "#EAD1FA"
# color_texto <- "#553A74"
# color_primario <- "#6E3A98"
# color_secundario <- "#9069C0"
# # sin comillas internas para no romper los atributos style
# tipografia_titulos <- "EB Garamond, Garamond, Georgia, serif"
# tipografia_texto <- "Atkinson Hyperlegible, Helvetica, Arial, sans-serif"
#
# # posts recientes del blog
# posts_blog <- list(
#   list(
#     titulo = "Plantilla de app Shiny con selector de regiones y comunas de Chile",
#     descripcion = "Plantilla de app Shiny con selector de regiones y comunas de Chile, basada en el paquete territorial.",
#     imagen = "https://bastianolea.rbind.io/blog/2026-11-19/shiny-plantilla-featured.png",
#     url = "https://bastianolea.rbind.io/blog/2026-11-19/"
#   ),
#   list(
#     titulo = "Entornos reproducibles para análisis de datos con renv",
#     descripcion = "Mejora la reproducibilidad de tus análisis fijando las versiones de los paquetes que usas.",
#     imagen = "https://bastianolea.rbind.io/blog/renv/renv_featured.png",
#     url = "https://bastianolea.rbind.io/blog/renv/"
#   ),
#   list(
#     titulo = "poblador: datos de población de Chile",
#     descripcion = "Paquete con datos oficiales de población de Chile y funciones para agregarlos a tablas de comunas o regiones.",
#     imagen = "https://bastianolea.rbind.io/blog/poblador/hex-featured.png",
#     url = "https://bastianolea.rbind.io/blog/poblador/"
#   )
# )
#
# # bloques de artículos, con título enlazado y botón de lectura
# articulos_blog <- posts_blog |>
#   lapply(\(post) {
#     article(
#       image = post$imagen,
#       title = post$titulo,
#       content = md(glue(
#         "{post$descripcion}\n\n",
#         "<a href='{post$url}' style='color: {color_secundario}; font-weight: bold;'>Leer post →</a>"
#       ))
#     )
#   })
#
# email <-
#   compose_email(
#     body = blocks(
#       block_text(md(glue(
#         "<div style='font-family: {tipografia_titulos}; font-size: 32px; color: {color_primario};'>",
#         "Novedades del blog</div>"
#       ))),
#       block_text(md(glue(
#         "<span style='font-family: {tipografia_texto}; color: {color_texto};'>",
#         "Estos son los posts más recientes de ",
#         "<a href='https://bastianolea.rbind.io/blog/' style='color: {color_secundario};'>bastianolea.rbind.io</a>.",
#         "</span>"
#       ))),
#       do.call(block_articles, articulos_blog)
#     ),
#     footer = md("Correo de prueba enviado desde la lista de correos.")
#   )
#
# # aplicar tema de la app al correo
# estilo_titulos <- paste0(
#   '<h3 style="margin:0; font-family: ', tipografia_titulos,
#   '; color: ', color_primario, '; font-size: 22px; font-weight: 700;">'
# )
#
# email$html_str <- email$html_str |>
#   # fondo y texto en las tablas y celdas, porque algunos visores ignoran el fondo del body
#   gsub(pattern = "<table ", replacement = paste0('<table bgcolor="', color_fondo, '" '), fixed = TRUE) |>
#   gsub(pattern = "<td ", replacement = paste0('<td bgcolor="', color_fondo, '" '), fixed = TRUE) |>
#   gsub(pattern = "<td>", replacement = paste0('<td bgcolor="', color_fondo, '">'), fixed = TRUE) |>
#   gsub(pattern = 'class="article" valign="top"',
#        replacement = paste0('class="article" valign="top" style="background-color: ', color_fondo,
#                             '; color: ', color_texto, ';"'), fixed = TRUE) |>
#   # color y tipografía del texto
#   gsub(pattern = "color:#222;", replacement = paste0("color:", color_texto, ";"), fixed = TRUE) |>
#   gsub(pattern = "<p>", replacement = paste0('<p style="color: ', color_texto,
#                                               "; font-family: ", tipografia_texto, ';">'), fixed = TRUE) |>
#   # estilo de los títulos de cada artículo
#   gsub(pattern = '<h3 style="margin:0;">', replacement = estilo_titulos, fixed = TRUE) |>
#   gsub(pattern = "background-color:\\s*#f6f6f6", replacement = paste0("background-color: ", color_fondo)) |>
#   gsub(pattern = "background-color:\\s*(white|#fff(fff)?)", replacement = paste0("background-color: ", color_fondo))
#
# email
