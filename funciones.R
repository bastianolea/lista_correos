# blastula fija los fondos en su plantilla (gris externo, blanco interno),
# por lo que se reemplazan en el html ya generado
aplicar_fondo <- function(
  correo,
  color_tabla = color$fondo,
  color_externo = color$fondo
) {
  reemplazar_fondos <- function(html) {
    html |>
      str_replace_all(
        "background-color:\\s*#f6f6f6",
        glue("background-color:{color_externo}")
      ) |>
      str_replace_all(
        "background-color:\\s*white",
        glue("background-color:{color_tabla}")
      )
  }

  # el objeto guarda el html en dos campos y ambos deben coincidir
  correo$html_str <- reemplazar_fondos(correo$html_str)
  correo$html_html <- correo$html_html |>
    as.character() |>
    reemplazar_fondos() |>
    HTML()
  correo
}

# blastula no permite estilizar los articles, así que se agrega padding
# a cada celda <td class="article"> en el html ya generado
aplicar_espaciado <- function(
  correo,
  padding = "18px",
  alto_maximo_imagen = "200px"
) {
  agregar_padding <- function(html) {
    html |>
      # blastula fija height:auto !important en las imágenes externas (las
      # espaciadoras son cid:), así que se reemplaza para limitar el alto
      # manteniendo la proporción
      str_replace_all(
        '(<img src="http[^"]*"[^>]*? style="[^"]*?)height:auto !important;?',
        glue(
          '\\1height:auto !important;max-height:{alto_maximo_imagen} !important;width:auto !important;max-width:100% !important;display:block;margin:0 auto;'
        )
      ) |>
      str_replace_all(
        '<td class="article"([^>]*)>',
        glue(
          '<td class="article"\\1 style="padding:{padding};box-sizing:border-box;">'
        )
      )
  }

  correo$html_str <- agregar_padding(correo$html_str)
  correo$html_html <- correo$html_html |>
    as.character() |>
    agregar_padding() |>
    HTML()
  correo
}

# fondo y bordes redondeados para cada cuadro de artículo; se agrega al style
# de la celda <td class="article">, o se crea si la celda no tiene style
aplicar_cuadros <- function(
  correo,
  color_cuadro = "#E1C7F4",
  radio_borde = "6px"
) {
  estilo_cuadro <- glue(
    "background-color:{color_cuadro};border-radius:{radio_borde};"
  )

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
  correo$html_html <- correo$html_html |>
    as.character() |>
    agregar_estilo_cuadro() |>
    HTML()
  correo
}

# color uniforme para textos (p, títulos, listas) y otro para los enlaces;
# se agrega al final del style de cada etiqueta para que prevalezca sobre
# colores previos, y se crea el style si la etiqueta no lo tiene
aplicar_estilo <- function(
  correo,
  color_texto = color$texto,
  color_enlace = color$secundario
) {
  agregar_color_a_etiqueta <- function(etiqueta, color_nuevo) {
    con_style <- str_detect(etiqueta, 'style="')
    if_else(
      con_style,
      str_replace(
        etiqueta,
        'style="([^"]*?);?\\s*"',
        glue('style="\\1; color:{color_nuevo};"')
      ),
      str_replace(etiqueta, ">$", glue(' style="color:{color_nuevo};">'))
    )
  }

  colorear_html <- function(html) {
    html |>
      # textos
      str_replace_all(
        "<(?:p|h[1-6]|li)(?:\\s[^>]*)?>",
        \(etiqueta) agregar_color_a_etiqueta(etiqueta, color_texto)
      ) |>
      # enlaces
      str_replace_all(
        "<a\\s[^>]*>",
        \(etiqueta) agregar_color_a_etiqueta(etiqueta, color_enlace)
      )
  }

  correo$html_str <- colorear_html(correo$html_str)
  correo$html_html <- correo$html_html |>
    as.character() |>
    colorear_html() |>
    HTML()
  correo
}

# los artículos de relleno (que solo igualan el ancho de las columnas) no
# deben verse: se les quita el fondo y el borde redondeado del cuadro
ocultar_relleno <- function(correo) {
  quitar_fondo <- function(html) {
    html |>
      str_replace_all(
        '(?s)<td class="article"[^>]*>(?:(?!</td>).)*?relleno-articulo(?:(?!</td>).)*?</td>',
        \(celda) {
          str_replace_all(
            celda,
            "background-color:[^;\"]*;",
            "background-color:transparent;"
          )
        }
      )
  }

  correo$html_str <- quitar_fondo(correo$html_str)
  correo$html_html <- correo$html_html |>
    as.character() |>
    quitar_fondo() |>
    HTML()
  correo
}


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

# blastula separa las columnas con un png transparente de 12x12 incrustado
# (cid o data URI); Mail de Apple lo muestra como "Archivo adjunto". Se reemplaza
# por una celda vacía con el mismo ancho
quitar_espaciadores <- function(correo) {
  quitar <- function(html) {
    html |>
      str_replace_all(
        '<td width="1"[^>]*>\\s*<img src="(?:cid:|data:image/png;base64,)[^"]*"[^>]*?/?>\\s*</td>',
        '<td width="12" style="width:12px;min-width:12px;font-size:0;line-height:0;">&nbsp;</td>'
      )
  }

  correo$html_str <- quitar(correo$html_str)
  # descarta imágenes incrustadas que ya no se usan, para que no se adjunten
  correo$images <- correo$images[
    map_lgl(names(correo$images), \(n) str_detect(correo$html_str, fixed(n)))
  ]
  correo$html_html <- correo$html_html |>
    as.character() |>
    quitar() |>
    HTML()
  correo
}
