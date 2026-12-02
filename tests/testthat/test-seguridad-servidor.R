# Pruebas de seguridad y estabilidad de la lógica del servidor, sin navegador.
#
# Regla de seguridad de estos tests: nunca se llega a escribir en la base de datos.
# Para lograrlo, cada test usa un captcha incorrecto o el honeypot lleno, de modo
# que datos() queda bloqueado aunque el correo sea válido.

app_dir <- test_path("../..")

# ejecuta el flujo de guardado con un correo y un captcha incorrecto (no escribe),
# y devuelve lo que dicen correo() y validar()
evaluar_correo <- function(texto_correo) {
  resultado <- list()

  testServer(app_dir, {
    session$setInputs(
      correo = texto_correo,
      captcha = "",
      sitio_web = "",
      guardar = 1
    )
    resultado$correo <<- correo()
    resultado$valido <<- validar()
    resultado$verificacion <<- verificacion()
  })

  resultado
}

# inyección de cabeceras y saltos de línea ----

test_that("saltos de línea en el correo no permiten inyectar cabeceras de email", {
  intentos <- c(
    "victima@dominio.cl\nBcc: otro@dominio.cl",
    "victima@dominio.cl\r\nBcc: otro@dominio.cl",
    "victima@dominio.cl%0ABcc:otro@dominio.cl",
    "victima@dominio.cl\rCc: otro@dominio.cl"
  )

  for (intento in intentos) {
    resultado <- evaluar_correo(intento)

    expect_false(resultado$valido, info = intento)
    expect_false(grepl("[\r\n]", resultado$correo), info = intento)
  }
})

test_that("saltos de línea sobrantes al borde se eliminan y no quedan en el correo", {
  resultado <- evaluar_correo("\n\r  persona@dominio.cl \n")

  expect_equal(resultado$correo, "persona@dominio.cl")
  expect_true(resultado$valido)
})

test_that("tabuladores y espacios internos invalidan el correo", {
  for (intento in c("per\tsona@dominio.cl", "per sona@dominio.cl", "persona@domi nio.cl")) {
    expect_false(evaluar_correo(intento)$valido, info = intento)
  }
})

# normalización ----

test_that("distintas capitalizaciones del mismo correo se normalizan igual", {
  # importante para que desuscribir calce con la suscripción original
  variantes <- c(
    "persona@dominio.cl",
    "PERSONA@DOMINIO.CL",
    "Persona@Dominio.cl",
    "  persona@dominio.cl  "
  )

  normalizados <- vapply(variantes, \(x) evaluar_correo(x)$correo, character(1))

  expect_length(unique(unname(normalizados)), 1)
})

# listas de destinatarios y caracteres peligrosos ----

test_that("no se aceptan varios destinatarios en un solo campo", {
  # evita que una sola suscripción registre o dispare envíos a varias direcciones
  multiples <- c(
    "uno@dominio.cl,dos@dominio.cl",
    "uno@dominio.cl;dos@dominio.cl"
  )

  for (intento in multiples) {
    expect_false(evaluar_correo(intento)$valido, info = intento)
  }
})

test_that("no se aceptan caracteres de marcado HTML ni comillas en el correo", {
  # el correo se guarda y luego se usa para enviar emails: no debe traer marcado
  peligrosos <- c(
    "<script>alert(1)</script>@dominio.cl",
    "persona@dominio.cl<b>",
    "\"persona\"@dominio.cl"
  )

  for (intento in peligrosos) {
    expect_false(evaluar_correo(intento)$valido, info = intento)
  }
})

test_that("intentos de inyección SQL no pasan como correo válido", {
  # la escritura usa dbAppendTable (parametrizada), pero se verifica la capa de validación
  inyecciones <- c(
    "'; DROP TABLE lista_correos_blog; --",
    "a@b.cl'; DROP TABLE lista_correos_blog;--",
    "' OR '1'='1",
    "x@y.cl' OR 1=1 --"
  )

  for (intento in inyecciones) {
    expect_false(evaluar_correo(intento)$valido, info = intento)
  }
})

test_that("direcciones con formato inválido conocido son rechazadas", {
  # los correos vacíos se prueban aparte: bloquean el flujo con un error silencioso
  invalidos <- c(
    "@",
    "@@@@@",
    "a@b",
    "....@....",
    "persona@dominio.cl@otro.cl"
  )

  for (intento in invalidos) {
    expect_false(evaluar_correo(intento)$valido, info = intento)
  }
})

# estabilidad ante entradas extremas ----

test_that("entradas extremadamente largas se rechazan sin error", {
  extremos <- c(
    strrep("a", 1e5),
    paste0(strrep("a", 1e5), "@dominio.cl"),
    paste0("persona@", strrep("a.", 5e4), "cl")
  )

  for (intento in extremos) {
    expect_no_error(resultado <- evaluar_correo(intento))
    expect_false(resultado$valido)
  }
})

test_that("caracteres unicode raros no rompen la app", {
  raros <- c(
    "persona@dominio.cl\u200b",
    "\u202epersona@dominio.cl",
    "persona@d\u00f3minio.cl",
    "\U0001F600@\U0001F600.cl",
    "pers\u0301ona@dominio.cl",
    "\uFF20\uFF20\uFF20\uFF20\uFF20"
  )

  for (intento in raros) {
    expect_no_error(evaluar_correo(intento))
  }
})

test_that("un correo vacío bloquea el flujo en silencio y no escribe", {
  testServer(app_dir, {
    session$setInputs(correo = "", captcha = "", sitio_web = "", guardar = 1)

    expect_error(correo(), class = "shiny.silent.error")
    expect_error(validar(), class = "shiny.silent.error")
    expect_error(datos(), class = "shiny.silent.error")
  })
})

test_that("clics repetidos con datos incorrectos no rompen la sesión", {
  testServer(app_dir, {
    for (i in 1:30) {
      session$setInputs(
        correo = "persona@dominio.cl",
        captcha = as.character(i + 100),
        sitio_web = "",
        guardar = i
      )
      expect_equal(verificacion(), "captcha")
      expect_error(datos(), class = "shiny.silent.error")
    }
  })
})

# captcha ----

test_that("respuestas del captcha manipuladas no pasan, salvo la suma exacta", {
  testServer(app_dir, {
    contador <- 0
    verificar <- function(respuesta) {
      contador <<- contador + 1
      session$setInputs(
        correo = "invalido",
        captcha = respuesta,
        sitio_web = "",
        guardar = contador
      )
      verificacion()
    }

    incorrectas <- c(
      "",
      " ",
      "NA",
      "NULL",
      "Inf",
      "-Inf",
      "NaN",
      "-1",
      "0",
      "99999999999999",
      "1; DROP TABLE x",
      "<script>",
      "diez",
      as.character(sum(suma()) + 1),
      as.character(sum(suma()) - 1),
      paste0(sum(suma()), "abc"),
      paste(sum(suma()), sum(suma()))
    )

    for (respuesta in incorrectas) {
      expect_equal(verificar(respuesta), "captcha", info = respuesta)
    }

    # espacios alrededor de la respuesta correcta sí se toleran
    expect_equal(verificar(paste0("  ", sum(suma()), "  ")), "ok")
  })
})

test_that("la suma del captcha siempre está dentro del rango esperado", {
  testServer(app_dir, {
    expect_length(suma(), 2)
    expect_true(all(suma() >= 1 & suma() <= 9))
    expect_true(sum(suma()) >= 2 & sum(suma()) <= 18)
  })
})

# honeypot ----

test_that("el honeypot tiene prioridad sobre un captcha correcto", {
  testServer(app_dir, {
    session$setInputs(
      correo = "persona@dominio.cl",
      captcha = as.character(sum(suma())),
      sitio_web = "http://spam.com",
      guardar = 1
    )

    expect_equal(verificacion(), "bot")
    expect_error(datos(), class = "shiny.silent.error")
  })
})

test_that("cualquier contenido visible en el honeypot se considera bot", {
  testServer(app_dir, {
    contador <- 0

    for (contenido in c("x", "0", "FALSE", "  ", "http://spam.com", "<script>")) {
      contador <- contador + 1
      session$setInputs(
        correo = "persona@dominio.cl",
        captcha = as.character(sum(suma())),
        sitio_web = contenido,
        guardar = contador
      )

      expect_equal(verificacion(), "bot", info = contenido)
      expect_error(datos(), class = "shiny.silent.error", info = contenido)
    }
  })
})

# bloqueo de escritura ----

test_that("con un correo inválido no se arman datos aunque el captcha sea correcto", {
  testServer(app_dir, {
    session$setInputs(
      correo = "no-es-correo",
      captcha = as.character(sum(suma())),
      sitio_web = "",
      guardar = 1
    )

    expect_equal(verificacion(), "ok")
    expect_false(validar())
    expect_error(datos(), class = "shiny.silent.error")
  })
})
