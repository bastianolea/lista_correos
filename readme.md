
# Lista de correos hecha con R

Esta es una [aplicación web](https://bastianolea-lista-correos.share.connect.posit.cloud/) hecha con R y [Shiny](https://bastianolea.rbind.io/blog/shiny/) que permite suscribir correos a una base de datos, la cual puede ser usada después para enviar correos masivos.

[Enlace a la app](https://bastianolea-lista-correos.share.connect.posit.cloud/)

Al escribir un correo, la app revisa que éste sea válido, y sólo entonces permite enviarlo y guardarlo en la base de datos. También incluye un _captcha_ y un _honeypot_ para detener usos maliciosos de la app.

Cuándo se registra un correo válido, se emite un mensaje de confirmación, y se escribe [en la base de datos conectada](https://bastianolea.rbind.io/blog/db_supabase/).

Para **desuscribirse** de la lista de correos, agregar el parámetro `?modo=desuscribir` a la dirección de la app. La interfaz se adaptará para la desuscripción, y el registro del correo en la base indicará que desea desuscribirse.

Plataforma incluye tests con `testthat` y `shinytest2` para validar que su funcionamiento es correcto y seguro.

