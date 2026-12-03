
# Lista de correos hecha con R

Esta es una [aplicación web](https://bastianolea-lista-correos.share.connect.posit.cloud/) hecha con R y [Shiny](https://bastianolea.rbind.io/blog/shiny/) que permite suscribir correos a una base de datos, la cual es usada para enviar correos masivos.

[Enlace a la app para suscribir o desuscribir direcciones de correo](https://bastianolea-lista-correos.share.connect.posit.cloud/)

Este proyecto:

- Crea la app que permite suscribir y desuscribir correos
- Lee la base de datos de los correos y obtiene direcciones suscritas
- Genera correos HTML a partir de datos YAML
- Envía los correos a todas las direcciones

## Aplicación

Al escribir un correo, la app revisa que éste sea válido, y sólo entonces permite enviarlo y guardarlo en la base de datos. También incluye un _captcha_ y un _honeypot_ para detener usos maliciosos de la app.

Cuándo se registra un correo válido, se emite un mensaje de confirmación, y se escribe [en la base de datos conectada](https://bastianolea.rbind.io/blog/db_supabase/).

Para **desuscribirse** de la lista de correos, agregar el parámetro `?modo=desuscribir` a la dirección de la app. La interfaz se adaptará para la desuscripción, y el registro del correo en la base indicará que desea desuscribirse.

Plataforma incluye tests con `testthat` y `shinytest2` para validar que su funcionamiento es correcto y seguro.

## Correos

1. En `redactar_correo.R` se puede diseñar el correo a enviar. Los datos provienen de archivos en formato YAML en la carpeta `datos/`, pero la lógica es que sea una lista donde cada elemento es un _artículo_ en el correo.
2. Con `correos_suscritos.R` se lee la base de datos con las direcciones de correo, y se eliminan las que se han desuscrito.
3. Para configurar las credenciales SMTP para enviar los correos, hay que [seguir estas instrucciones](https://support.google.com/mail/answer/185833?hl=en) en el caso de Gmail, y guardar la contraseña de app, sin espacios, en `.Renviron` como `smtp_pass`.
4. Finalmente, en `enviar_correos.R` se ejecutan los pasos anteriores para generar el correo, obtener las direcciones, y enviar todos los correos.

