library(blastula)

source("redactar_correo.R")

source("correos_suscritos.R")

Sys.setlocale("LC_TIME", "es_ES.UTF-8")
# asunto <- glue("Noticias y novedades de R: {format(fecha, '%B')}")

asunto <- glue("Noticias y novedades de R: octubre")

email |>
  smtp_send(
    from = "bastianolea@gmail.com",
    to = "bastianolea@gmail.com",
    bcc = correos$correo,
    subject = asunto,
    credentials = creds_envvar(
      user = "bastianolea@gmail.com",
      pass_envvar = "smtp_pass",
      provider = "gmail"
    )
  )
