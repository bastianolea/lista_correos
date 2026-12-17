library(DBI)
library(dplyr)
library(cli)

# conectar
db_con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = "postgres",
  host = Sys.getenv("db_host"),
  port = Sys.getenv("db_port"),
  user = Sys.getenv("db_user"),
  password = Sys.getenv("db_pass")
)

# leer tabla
registros <- dbReadTable(db_con, "lista_correos_blog") |>
  tibble() |>
  arrange(desc(fecha)) # nuevos arriba

registros

# dejar solamente correos que no se han desuscrito
correos <- registros |>
  filter(accion != "prueba") |>
  # última decisión
  group_by(correo) |>
  slice_max(fecha) |>
  # dejar sólo suscritos
  filter(accion == "suscribir")

cli_alert_success("direcciones de correo suscritas: {nrow(correos)}")
