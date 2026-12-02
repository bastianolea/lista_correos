library(DBI)
library(dplyr)
library(lubridate)

db_con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = "postgres",
  host = Sys.getenv("db_host"),
  port = Sys.getenv("db_port"),
  user = Sys.getenv("db_user"),
  password = Sys.getenv("db_pass")
)

dbListTables(db_con)
#
# # dbRemoveTable(db_con, "lista_correos_blog")
#
# datos <- tibble(
#   correo = "prueba@gmail.com",
#   fecha = now(),
#   accion = "prueba"
# )
#
# # crear tabla
# dbWriteTable(
#   conn = db_con, # conexión a la base
#   name = "lista_correos_blog", # nombre de la tabla a crear
#   datos
# )

# leer tabla
dbReadTable(
  db_con, # conexión a la base
  "lista_correos_blog" # nombre de la tabla a leer
)

# datos nuevos
datos <- tibble(
  correo = "prueba2@gmail.com",
  fecha = now()
)

# escribir fila nueva
dbAppendTable(db_con, "lista_correos_blog", datos)


head(datos_db)
