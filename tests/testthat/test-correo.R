library(shinytest2)

# Estos tests nunca envían un correo válido, para no escribir en la base real.

test_that("la app carga con el formulario vacío", {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "inicial",
    height = 600,
    width = 800
  )
  withr::defer(app$stop())

  app$wait_for_idle(200)
  app$expect_values(input = "correo")

  expect_match(app$get_text("h2"), "Lista de correos")
  expect_true(app$get_js("$('#guardar').length === 1"))
})

resolver_captcha <- function(app) {
  pregunta <- app$get_text("#captcha_pregunta")
  numeros <- as.integer(strsplit(gsub("[^0-9+]", "", pregunta), "+", fixed = TRUE)[[1]])
  sum(numeros)
}

test_that("el captcha y el honeypot existen en el formulario", {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "captcha-ui",
    height = 600,
    width = 800
  )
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
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "captcha-incorrecto",
    height = 600,
    width = 800
  )
  withr::defer(app$stop())

  # correo válido, pero la suma es incorrecta: no escribe en la base
  app$set_inputs(correo = "test-captcha@example.com")
  app$set_inputs(captcha = as.character(resolver_captcha(app) + 1))
  app$click("guardar")
  app$wait_for_idle(300)

  expect_match(app$get_text(".shiny-notification"), "suma es incorrecta")
  expect_false(grepl("Listo", app$get_text("#guardar")))
  # el campo se limpia al fallar
  expect_equal(app$get_value(input = "captcha"), "")
})

test_that("el honeypot lleno simula éxito sin guardar", {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "honeypot",
    height = 600,
    width = 800
  )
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
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "invalido",
    height = 600,
    width = 800
  )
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

  app$expect_values(input = "correo")
})

test_that("un correo válido se guarda y el botón queda en 'Listo!'", {
  # protección: nunca escribir datos reales si la app no está en modo prueba
  lineas <- readLines(file.path(test_path("../.."), "app.R"))
  skip_if_not(
    any(grepl('^modo <- "prueba"', lineas)),
    "La app no está en modo 'prueba'; no se escriben datos."
  )

  app <- AppDriver$new(
    variant = platform_variant(),
    name = "valido",
    height = 600,
    width = 800
  )
  withr::defer(app$stop())

  app$set_inputs(correo = "test-shinytest2@example.com")
  app$set_inputs(captcha = as.character(resolver_captcha(app)))
  app$click("guardar")
  app$wait_for_idle(500)

  expect_match(app$get_text(".shiny-notification"), "Correo guardado")
  expect_match(app$get_text("#guardar"), "Listo!")
  app$expect_values(input = "correo")
})

test_that("el botón se deshabilita con correos demasiado cortos o largos", {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "largo",
    height = 600,
    width = 800
  )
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
  app <- AppDriver$new(
    variant = platform_variant(),
    name = "limites",
    height = 600,
    width = 800
  )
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
