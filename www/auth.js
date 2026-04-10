$(document).ready(function () {
    // Wait until Shiny is fully initialized
    $(document).on('shiny:connected', function(event) {
        $.get("https://pruebausuario-dhd3ctbvfsf8gae9.eastus-01.azurewebsites.net/.auth/me")
    .done(function(response) {
      // Extraemos el email u otra información del objeto `response`
      var email = response[0].user_id; // Cambia esto si el email está en otro campo
      console.log(email)
      // Enviamos el email al servidor Shiny
      Shiny.setInputValue("user_email", email);
    })
    .fail(function(error) {
      console.error("Error:", error);
    });
    });
});