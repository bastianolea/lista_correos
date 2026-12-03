library(blastula)

source("redactar_correo.R")

source("correos_suscritos.R")

email |>
  smtp_send(
    from = "bastianolea@gmail.com",
    to = "bastianolea@gmail.com",
    bcc = correos$correo,
    subject = "Prueba de correos `blastula` 3",
    # credentials = creds_file(file = "credenciales")
    credentials = creds_envvar(
      user = "bastianolea@gmail.com",
      pass_envvar = "smtp_pass",
      provider = "gmail"
    )
  )
