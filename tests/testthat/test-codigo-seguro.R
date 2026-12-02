# Pruebas estáticas sobre el código de la app: revisan malas prácticas de seguridad
# leyendo el texto de app.R, sin ejecutar nada ni tocar la base de datos.

lineas_app <- readLines(test_path("../../app.R"), warn = FALSE)

# se descartan comentarios para no dar falsos positivos
codigo_app <- lineas_app[!grepl("^\\s*#", lineas_app)]

test_that("las credenciales de la base vienen de variables de entorno", {
  expect_true(any(grepl('Sys.getenv\\("db_pass"\\)', codigo_app)))
  expect_true(any(grepl('Sys.getenv\\("db_user"\\)', codigo_app)))
  expect_true(any(grepl('Sys.getenv\\("db_host"\\)', codigo_app)))

  # no hay contraseñas ni URIs con credenciales escritas en el código
  expect_false(any(grepl("password\\s*=\\s*[\"'][^\"']+[\"']", codigo_app)))
  expect_false(any(grepl("postgres(ql)?://[^\\s\"']+:[^\\s\"']+@", codigo_app)))
})

test_that(".Renviron está excluido del control de versiones", {
  gitignore <- readLines(test_path("../../.gitignore"), warn = FALSE)

  expect_true(".Renviron" %in% trimws(gitignore))
})

test_that("las consultas a la base son parametrizadas, sin SQL armado a mano", {
  # funciones que ejecutan SQL como texto
  expect_false(any(grepl("dbGetQuery|dbSendQuery|dbExecute|dbSendStatement", codigo_app)))
  expect_false(any(grepl("glue_sql|glue::glue|sqlInterpolate|sprintf\\(.*(SELECT|INSERT|DELETE|UPDATE)", codigo_app, ignore.case = TRUE)))

  # la única escritura es dbAppendTable
  expect_true(any(grepl("dbAppendTable", codigo_app)))
})

test_that("no hay código de depuración activo ni ejecución de código arbitrario", {
  expect_false(any(grepl("\\bbrowser\\(\\)", codigo_app)))
  expect_false(any(grepl("\\beval\\(|\\bparse\\(text|system\\(|system2\\(|shell\\(", codigo_app)))
  expect_false(any(grepl("options\\(shiny\\.(trace|reactlog|testmode)", codigo_app)))
})

test_that("los mensajes de log no imprimen el correo (dato personal)", {
  mensajes <- codigo_app[grepl("message\\(|warning\\(|print\\(|cat\\(", codigo_app)]

  expect_false(any(grepl("correo\\(\\)|input\\$correo|datos\\(\\)", mensajes)))
})

test_that("el correo no se renderiza como HTML sin escapar", {
  # reflejar texto del usuario en la interfaz habilitaría XSS
  expect_false(any(grepl("HTML\\(.*(input\\$|correo\\(\\))", codigo_app)))
  expect_false(any(grepl("sanitize\\s*=\\s*FALSE|escape\\s*=\\s*FALSE", codigo_app)))
})

test_that("el parámetro de modo se resuelve con una lista cerrada de valores", {
  # lo que se guarda en la columna accion proviene de modo(): debe ser una lista blanca
  expect_true(any(grepl('parametro == "prueba"', codigo_app, fixed = TRUE)))
  expect_true(any(grepl('parametro == "desuscribir"', codigo_app, fixed = TRUE)))
  # cualquier otro valor cae en "suscribir"
  expect_true(any(grepl('modo <- "suscribir"', codigo_app, fixed = TRUE)))
})

test_that("la validación de correo también ocurre en el servidor, no sólo en la interfaz", {
  expect_true(any(grepl("str_detect", codigo_app)))
  expect_true(any(grepl("nchar\\(correo\\(\\)\\)", codigo_app)))
})

test_that("la escritura exige validación y verificación anti-bots", {
  texto <- paste(codigo_app, collapse = "\n")

  # el reactivo datos() depende de validar() y de verificacion() == "ok"
  expect_match(texto, "datos <- reactive\\(\\{\\s*req\\(validar\\(\\)\\)\\s*req\\(verificacion\\(\\) == \"ok\"\\)")
  # el observador que escribe requiere datos() y exactamente una fila
  expect_match(texto, "req\\(datos\\(\\)\\)\\s*req\\(nrow\\(datos\\(\\)\\) == 1\\)")
})

test_that("errores de la base se capturan con tryCatch y no llegan al usuario", {
  texto <- paste(codigo_app, collapse = "\n")

  expect_match(texto, "tryCatch\\(\\s*dbAppendTable")
  # la notificación al usuario es genérica, no incluye conditionMessage()
  expect_false(any(grepl("showNotification\\(.*conditionMessage", codigo_app)))
})

test_that("el pool de conexiones se cierra al detener la app", {
  expect_true(any(grepl("onStop\\(.*poolClose", codigo_app)))
})

test_that("recursos externos se cargan localmente y no desde terceros desconocidos", {
  ui_scripts <- codigo_app[grepl("tags\\$script|tags\\$link|src\\s*=|href\\s*=", codigo_app)]
  externos <- ui_scripts[grepl("src\\s*=\\s*\"https?://|href\\s*=\\s*\"https?://(?!bastianolea)", ui_scripts, perl = TRUE)]

  # los enlaces externos permitidos son sólo texto markdown; ningún script remoto
  expect_false(any(grepl("<script[^>]+src\\s*=\\s*[\"']https?://", codigo_app)))
  expect_length(externos[grepl("script", externos)], 0)
})
