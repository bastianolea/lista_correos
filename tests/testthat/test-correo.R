library(shinytest2)

# Todos los tests abren la app con ?modo=prueba, de modo que cualquier registro
# queda en la base pero separado de los usos reales.
# Los tests no válidos nunca envían un correo válido.

crear_app <- function(name) {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = name,
    height = 600,
    width = 800
  )

  # recargar la app con el parámetro de modo en la url
  app$get_chromote_session()$Page$navigate(
    paste0(app$get_url(), "?modo=prueba")
  )
  app$wait_for_js(
    "typeof Shiny !== 'undefined' && Shiny.shinyapp && Shiny.shinyapp.isConnected()"
  )

  # la recarga elimina el script de shinytest2 que detecta cuándo Shiny está inactivo
  script_tracer <- system.file("internal/js/shiny-tracer.js", package = "shinytest2")
  app$run_js(paste(readLines(script_tracer), collapse = "\n"))
  app$wait_for_idle(300)

  app
}

# lee el valor actual del input desde el navegador, ya que tras recargar la app
# shinytest2 queda asociado a la sesión anterior
valor_input <- function(app, id) {
  app$get_js(paste0("$('#", id, "').val()"))
}

test_that("la app carga con el formulario vacío", {
  app <- crear_app("inicial")
  withr::defer(app$stop())

  app$wait_for_idle(200)
  expect_equal(valor_input(app, "correo"), "")

  expect_match(app$get_text("h2"), "Lista de correos")
  expect_true(app$get_js("$('#guardar').length === 1"))
})

resolver_captcha <- function(app) {
  pregunta <- app$get_text("#captcha_pregunta")
  numeros <- as.integer(strsplit(gsub("[^0-9+]", "", pregunta), "+", fixed = TRUE)[[1]])
  sum(numeros)
}

test_that("el captcha y el honeypot existen en el formulario", {
  app <- crear_app("captcha-ui")
  withr::defer(app$stop())
  app$wait_for_idle(200)

  expect_match(app$get_text("#captcha_pregunta"), "^[1-9] \\+ [1-9] =$")
  expect_true(app$get_js("$('#captcha').length === 1"))

  # el honeypot existe, está fuera de pantalla y fuera del orden de tabulación
  expect_true(app$get_js("$('#sitio_web').length === 1"))
  expect_true(app$get_js("$('#sitio_web').offset().left < -1000"))
  expect_equal(app$get_js("$('#sitio_web').attr('tabindex')"), "-1")
})

test_that("un captcha incorrecto muestra advertencia y no guarda", {
  app <- crear_app("captcha-incorrecto")
  withr::defer(app$stop())

  # correo válido, pero la suma es incorrecta: no escribe en la base
  app$set_inputs(correo = "test-captcha@example.com")
  app$set_inputs(captcha = as.character(resolver_captcha(app) + 1))
  app$click("guardar")
  app$wait_for_idle(300)

  expect_match(app$get_text(".shiny-notification"), "suma es incorrecta")
  expect_false(grepl("Listo", app$get_text("#guardar")))
  # el campo se limpia al fallar
  expect_equal(valor_input(app, "captcha"), "")
})

test_that("el honeypot lleno simula éxito sin guardar", {
  app <- crear_app("honeypot")
  withr::defer(app$stop())

  app$run_js("$('#sitio_web').val('http://spam.com').trigger('input')")
  app$set_inputs(correo = "test-honeypot@example.com")
  app$set_inputs(captcha = as.character(resolver_captcha(app)))
  app$click("guardar")
  app$wait_for_idle(300)

  # el bot ve un éxito aparente, pero no se escribe en la base
  expect_match(app$get_text("#guardar"), "Listo!")
})

test_that("un correo inválido muestra advertencia", {
  app <- crear_app("invalido")
  withr::defer(app$stop())

  # "a@b.c" (5 caracteres) ahora es válido, por eso no está en esta lista
  for (correo in c("no-es-un-correo", "a@b@c.cl", "con espacios@dominio.cl")) {
    app$set_inputs(correo = correo)
    app$click("guardar")
    app$wait_for_idle(200)

    expect_match(
      app$get_text(".shiny-notification"),
      "no es válido",
      info = correo
    )
    # el botón no debe quedar en estado "Listo!"
    expect_false(grepl("Listo", app$get_text("#guardar")), info = correo)

    # limpiar notificaciones para la siguiente iteración
    app$run_js("$('.shiny-notification').remove()")
  }

  expect_equal(valor_input(app, "correo"), "con espacios@dominio.cl")
})

test_that("un correo válido se guarda y el botón queda en 'Listo!'", {
  app <- crear_app("valido")
  withr::defer(app$stop())

  # protección: nunca escribir datos reales si la app no está en modo prueba
  skip_if_not(
    grepl("modo=prueba", app$get_js("window.location.search")),
    "La app no está en modo 'prueba'; no se escriben datos."
  )

  app$set_inputs(correo = "test-shinytest2@example.com")
  app$set_inputs(captcha = as.character(resolver_captcha(app)))
  app$click("guardar")
  app$wait_for_idle(500)

  expect_match(app$get_text(".shiny-notification"), "Correo guardado")
  expect_match(app$get_text("#guardar"), "Listo!")
  expect_equal(valor_input(app, "correo"), "test-shinytest2@example.com")
})

test_that("el botón se deshabilita con correos demasiado cortos o largos", {
  app <- crear_app("largo")
  withr::defer(app$stop())

  deshabilitado <- function() app$get_js("$('#guardar').prop('disabled')")

  largo <- paste0(strrep("a", 45), "@dominio.cl") # 56 caracteres

  app$set_inputs(correo = "a@b")
  app$wait_for_idle(200)
  expect_true(deshabilitado())

  app$set_inputs(correo = largo)
  app$wait_for_idle(200)
  expect_true(deshabilitado())

  # con largo aceptable se vuelve a habilitar
  app$set_inputs(correo = "persona@dominio.cl")
  app$wait_for_idle(200)
  expect_false(deshabilitado())
})

test_that("el botón se habilita exactamente entre 5 y 50 caracteres", {
  app <- crear_app("limites")
  withr::defer(app$stop())

  deshabilitado <- function() app$get_js("$('#guardar').prop('disabled')")

  casos <- list(
    list(n = 4, correo = "a@bc", deshabilitado = TRUE),
    list(n = 5, correo = "a@b.c", deshabilitado = FALSE),
    list(
      n = 50,
      correo = paste0(strrep("a", 39), "@dominio.cl"),
      deshabilitado = FALSE
    ),
    list(
      n = 51,
      correo = paste0(strrep("a", 40), "@dominio.cl"),
      deshabilitado = TRUE
    )
  )

  # sólo se escribe en el input, nunca se hace clic en el botón
  for (caso in casos) {
    expect_equal(nchar(caso$correo), caso$n)
    app$set_inputs(correo = caso$correo)
    app$wait_for_idle(200)
    expect_equal(deshabilitado(), caso$deshabilitado, info = caso$n)
  }
})

test_that("el botón está deshabilitado con el campo de correo vacío al cargar", {
  app <- crear_app("boton-vacio")
  withr::defer(app$stop())
  app$wait_for_idle(300)

  expect_equal(valor_input(app, "correo"), "")
  expect_true(app$get_js("$('#guardar').prop('disabled')"))
})
