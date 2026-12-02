
# Lista de correos hecha con R

Esta es una aplicación web hecha con R y Shiny que permite escribir correos a una base de datos, la cual puede ser usada después para enviar correos masivos.

Al escribir un correo, la app revisa que éste sea válido, y sólo entonces permite enviarlo y escribirlo a la base de datos. También incluye un _captcha_ y un _honeypot_ para detener usos maliciosos de la app.

Cuándo se registra un correo válido, se emite un mensaje de confirmación.

Plataforma incluye tests con `testthat` y `shinytest2` para validar que su funcionamiento es correcto y seguro.

