# Pruebas de la lógica del servidor sin navegador.
# Sólo se usan correos inválidos, para que nunca se escriba en la base.

app_dir <- test_path("../..")

test_that("el correo se normaliza: minúsculas y espacios", {
  testServer(app_dir, {
    session$setInputs(correo = "  NO   Es\tCorreo  ", guardar = 1)
    expect_equal(correo(), "no es correo")
  })
})

test_that("validar rechaza formatos inválidos", {
  invalidos <- c(
    "sin-arroba.cl",
    "dos@@arrobas.cl",
    "a@b@dominio.cl",
    "sin@punto",
    "@dominio.cl",
    "persona@.cl",
    "persona@dominio."
  )

  for (i in seq_along(invalidos)) {
    testServer(app_dir, {
      session$setInputs(correo = invalidos[i], guardar = 1)
      expect_false(validar(), info = invalidos[i])
    })
  }
})

test_that("validar rechaza largos justo fuera del rango 5-50", {
  # los límites válidos (5 y 50) no se prueban aquí porque guardarían en la base
  cuatro <- "a@bc" # sin punto tras la arroba, pero igualmente fuera de rango
  cincuenta_y_uno <- paste0(strrep("a", 40), "@dominio.cl")

  expect_equal(nchar(cuatro), 4)
  expect_equal(nchar(cincuenta_y_uno), 51)

  for (x in c(cuatro, cincuenta_y_uno)) {
    testServer(app_dir, {
      session$setInputs(correo = x, guardar = 1)
      expect_false(validar(), info = x)
    })
  }
})

test_that("verificacion detecta honeypot y captcha incorrecto", {
  # correo inválido: aunque la verificación pase, nunca se escribe en la base
  testServer(app_dir, {
    session$setInputs(correo = "invalido", captcha = "", sitio_web = "", guardar = 1)
    expect_equal(verificacion(), "captcha")

    session$setInputs(captcha = as.character(sum(suma())), guardar = 2)
    expect_equal(verificacion(), "ok")

    session$setInputs(sitio_web = "http://spam.com", guardar = 3)
    expect_equal(verificacion(), "bot")
  })
})

test_that("no se arman datos para escribir si falla la verificación", {
  # correo válido: si la verificación falla, datos() debe bloquearse (nada se escribe)
  testServer(app_dir, {
    session$setInputs(
      correo = "persona@dominio.cl",
      captcha = "",
      sitio_web = "",
      guardar = 1
    )
    expect_equal(verificacion(), "captcha")
    expect_error(datos(), class = "shiny.silent.error")
  })

  testServer(app_dir, {
    session$setInputs(
      correo = "persona@dominio.cl",
      captcha = as.character(sum(suma())),
      sitio_web = "spam",
      guardar = 1
    )
    expect_equal(verificacion(), "bot")
    expect_error(datos(), class = "shiny.silent.error")
  })
})

test_that("un captcha incorrecto regenera la suma y limpia el campo", {
  testServer(app_dir, {
    session$setInputs(correo = "persona@dominio.cl", captcha = "999", sitio_web = "", guardar = 1)
    expect_equal(verificacion(), "captcha")
    expect_true(all(suma() %in% 1:9))
    expect_length(suma(), 2)
  })
})

test_that("una respuesta no numérica del captcha es incorrecta", {
  testServer(app_dir, {
    session$setInputs(correo = "invalido", captcha = "abc", sitio_web = "", guardar = 1)
    expect_equal(verificacion(), "captcha")
  })
})
