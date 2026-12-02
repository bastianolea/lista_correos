library(shinytest2)

# Pruebas de seguridad en navegador: XSS, parámetros de URL manipulados y
# validación del lado del servidor al saltarse la interfaz.
# Nunca se envía un correo válido con captcha correcto, por lo que nada se escribe.

crear_app_con_consulta <- function(name, consulta = "?modo=prueba") {
  app <- AppDriver$new(
    variant = platform_variant(),
    name = name,
    height = 600,
    width = 800
  )

  app$get_chromote_session()$Page$navigate(paste0(app$get_url(), consulta))
  app$wait_for_js(
    "typeof Shiny !== 'undefined' && Shiny.shinyapp && Shiny.shinyapp.isConnected()"
  )

  script_tracer <- system.file("internal/js/shiny-tracer.js", package = "shinytest2")
  app$run_js(paste(readLines(script_tracer), collapse = "\n"))
  app$wait_for_idle(300)

  app
}

# envía el botón por Shiny directamente, como haría un cliente que se salta la interfaz
forzar_envio <- function(app, correo, captcha = "", honeypot = "") {
  app$run_js(sprintf(
    "Shiny.setInputValue('correo', %s);
     Shiny.setInputValue('captcha', %s);
     Shiny.setInputValue('sitio_web', %s);
     Shiny.setInputValue('guardar', Math.floor(Math.random() * 1e9), {priority: 'event'});",
    jsonlite::toJSON(correo, auto_unbox = TRUE),
    jsonlite::toJSON(captcha, auto_unbox = TRUE),
    jsonlite::toJSON(honeypot, auto_unbox = TRUE)
  ))
  app$wait_for_idle(400)
}

app_sigue_conectada <- function(app) {
  isTRUE(app$get_js("Shiny.shinyapp.isConnected()"))
}

# parámetro modo manipulado ----

test_that("el parámetro modo no se refleja en la página (sin XSS reflejado)", {
  consulta <- "?modo=%3Cscript%3Ewindow.__xss%3D1%3C%2Fscript%3E%3Cimg%20src%3Dx%20onerror%3Dwindow.__xss%3D1%3E"
  app <- crear_app_con_consulta("xss-modo", consulta)
  withr::defer(app$stop())

  expect_true(app$get_js("typeof window.__xss === 'undefined'"))
  expect_equal(app$get_js("$('img[src=\"x\"]').length"), 0)
  expect_false(grepl("window.__xss", app$get_html("body"), fixed = TRUE))
})

test_that("un modo desconocido cae en suscribir", {
  for (consulta in c("?modo=admin", "?modo=", "?modo=DESUSCRIBIR", "?modo=desuscribir%00", "?modo='%20OR%201=1")) {
    app <- crear_app_con_consulta("modo-desconocido", consulta)

    expect_match(app$get_text("#guardar"), "Suscribirse", info = consulta)
    expect_false(grepl("Desuscribirse", app$get_text("#guardar")), info = consulta)

    app$stop()
  }
})

test_that("modo repetido o con parámetros extra no rompe la app", {
  for (consulta in c("?modo=a&modo=b", "?modo=desuscribir&modo=prueba", "?modo[]=x", "?x=1&y=2&modo")) {
    app <- crear_app_con_consulta("modo-extra", consulta)

    expect_true(app_sigue_conectada(app), info = consulta)
    expect_true(app$get_js("$('#guardar').length === 1"), info = consulta)

    app$stop()
  }
})

test_that("el modo desuscribir cambia el texto del botón", {
  app <- crear_app_con_consulta("modo-desuscribir", "?modo=desuscribir")
  withr::defer(app$stop())

  expect_match(app$get_text("#guardar"), "Desuscribirse")
})

# XSS por el campo de correo ----

test_that("el texto del correo nunca se inserta como HTML", {
  app <- crear_app_con_consulta("xss-correo")
  withr::defer(app$stop())

  cargas <- c(
    "<img src=x onerror=window.__xss=1>",
    "<script>window.__xss=1</script>",
    "\"><svg/onload=window.__xss=1>"
  )

  for (carga in cargas) {
    forzar_envio(app, carga)

    expect_true(app$get_js("typeof window.__xss === 'undefined'"), info = carga)
    expect_equal(app$get_js("$('.shiny-notification img[src=\"x\"], .shiny-notification svg').length"), 0, info = carga)
    expect_false(
      grepl("window.__xss", app$get_js("$('.shiny-notification-panel').html() || ''"), fixed = TRUE),
      info = carga
    )
  }
})

# validación del lado del servidor ----

test_that("el servidor rechaza un correo demasiado largo aunque se evite la interfaz", {
  app <- crear_app_con_consulta("servidor-largo")
  withr::defer(app$stop())

  # la interfaz deshabilitaría el botón; aquí se envía directamente
  forzar_envio(app, paste0(strrep("a", 200), "@dominio.cl"))

  expect_match(app$get_text(".shiny-notification"), "no es válido")
  expect_false(grepl("Listo", app$get_text("#guardar")))
})

test_that("el servidor rechaza un correo válido si el captcha no coincide", {
  app <- crear_app_con_consulta("servidor-captcha")
  withr::defer(app$stop())

  forzar_envio(app, "test-seguridad@example.com", captcha = "0")

  expect_match(app$get_text(".shiny-notification"), "suma es incorrecta")
  expect_false(grepl("Listo", app$get_text("#guardar")))
})

test_that("el servidor no guarda cuando el honeypot viene lleno", {
  app <- crear_app_con_consulta("servidor-honeypot")
  withr::defer(app$stop())

  # sin conocer la suma correcta, un bot no puede avanzar aunque llene el honeypot
  forzar_envio(app, "test-seguridad@example.com", captcha = "0", honeypot = "spam")

  expect_false(grepl("Correo eliminado", app$get_text(".shiny-notification")))
})

# estabilidad ----

test_that("enviar muchas solicitudes rápidas no desconecta la sesión", {
  app <- crear_app_con_consulta("rafaga")
  withr::defer(app$stop())

  for (i in 1:25) {
    forzar_envio(app, paste0("no-es-correo-", i))
  }

  expect_true(app_sigue_conectada(app))
  expect_match(app$get_text("h2"), "Lista de correos")
})

test_that("entradas enormes por el cliente no tumban la sesión", {
  app <- crear_app_con_consulta("entrada-enorme")
  withr::defer(app$stop())

  forzar_envio(app, strrep("a", 2e5), captcha = strrep("9", 1e5), honeypot = strrep("z", 1e5))

  expect_true(app_sigue_conectada(app))
})

test_that("valores de tipo inesperado enviados por el cliente no tumban la sesión", {
  app <- crear_app_con_consulta("tipos-inesperados")
  withr::defer(app$stop())

  app$run_js("
    Shiny.setInputValue('correo', null);
    Shiny.setInputValue('captcha', {a: 1});
    Shiny.setInputValue('sitio_web', [1, 2, 3]);
    Shiny.setInputValue('guardar', 1, {priority: 'event'});
  ")
  app$wait_for_idle(400)

  expect_true(app_sigue_conectada(app))
})
