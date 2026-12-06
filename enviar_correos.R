# cambiar para enviar correos
prueba <- TRUE

if (prueba) {
  lista_correos <- "bastianolea@gmail.com"
} else {
  source("correos_suscritos.R")
  lista_correos <- correos$correo
}

library(blastula)

source("redactar_correo.R")

Sys.setlocale("LC_TIME", "es_ES.UTF-8")
asunto <- glue("Noticias y novedades de R: {format(fecha, '%B')}")

# preguntar
respuesta <- menu(
  choices = c("Sí", "No"),
  title = cli::pluralize("¿Enviar {length(lista_correos)} correo{?s}?")
)

# enviar
if (respuesta == 1) {
  email |>
    smtp_send(
      from = "bastianolea@gmail.com",
      to = "bastianolea@gmail.com",
      bcc = lista_correos,
      subject = asunto,
      credentials = creds_envvar(
        user = "bastianolea@gmail.com",
        pass_envvar = "smtp_pass",
        provider = "gmail"
      )
    )
}
