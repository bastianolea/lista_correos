library(DBI)
library(dplyr)

db_con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = "postgres",
  host = Sys.getenv("db_host"),
  port = Sys.getenv("db_port"),
  user = Sys.getenv("db_user"),
  password = Sys.getenv("db_pass")
)

# leer tabla
correos <- dbReadTable(
  db_con,
  "lista_correos_blog"
) |>
  filter(accion == "suscribir")

correos
