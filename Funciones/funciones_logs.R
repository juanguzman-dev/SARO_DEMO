# =============================================
# Funciones de Logging para Módulo LogsSARO
# =============================================
# Descripción: Funciones para registrar auditoría de acciones en Riesgos, Controles y Eventos
# Autor: Equipo Pronus
# Fecha: 2025-01-10
# =============================================

# Función principal: Registrar acción en LogsSARO ----
log_action <- function(conn,
                       caso,
                       id_referencia,
                       accion,
                       detalle_accion = NULL,
                       usuario,
                       usuario_nombre = NULL,
                       metadata = NULL) {

  # Validación de parámetros obligatorios
  if (missing(conn) || is.null(conn)) {
    warning("log_action: Conexión a BD no proporcionada. Log no registrado.")
    return(FALSE)
  }

  if (missing(caso) || is.null(caso) || caso == "") {
    warning("log_action: Parámetro 'caso' es obligatorio. Log no registrado.")
    return(FALSE)
  }

  if (missing(id_referencia) || is.null(id_referencia) || id_referencia == "") {
    warning("log_action: Parámetro 'id_referencia' es obligatorio. Log no registrado.")
    return(FALSE)
  }

  if (missing(accion) || is.null(accion) || accion == "") {
    warning("log_action: Parámetro 'accion' es obligatorio. Log no registrado.")
    return(FALSE)
  }

  if (missing(usuario) || is.null(usuario) || usuario == "") {
    warning("log_action: Parámetro 'usuario' es obligatorio. Log no registrado.")
    return(FALSE)
  }

  # Validar que 'caso' sea uno de los valores permitidos
  casos_validos <- c("Riesgo", "Control", "Evento")
  if (!caso %in% casos_validos) {
    warning(sprintf("log_action: Caso '%s' no es válido. Valores permitidos: %s",
                    caso, paste(casos_validos, collapse = ", ")))
    return(FALSE)
  }

  # Validar que 'accion' sea uno de los valores permitidos
  acciones_validas <- c(
    "creación", "modificación", "inactivación", "eliminación",
    "asociación", "desasociación", "activación", "aprobación",
    "asignación de contabilidad", "asignación de plan de acción"
  )
  if (!accion %in% acciones_validas) {
    warning(sprintf("log_action: Acción '%s' no es válida. Valores permitidos: %s",
                    accion, paste(acciones_validas, collapse = ", ")))
    return(FALSE)
  }

  # Convertir ID a string si es numérico
  id_referencia <- as.character(id_referencia)

  # Obtener fecha/hora actual en zona horaria de Colombia (America/Bogota = UTC-5)
  # Usar with_tz de lubridate para conversión correcta
  fecha_hora_colombia <- lubridate::with_tz(Sys.time(), tzone = "America/Bogota")

  # Crear data frame con el registro del log
  log_registro <- data.frame(
    Fecha_Hora = fecha_hora_colombia,
    Caso = caso,
    ID_Referencia = id_referencia,
    Accion = accion,
    Detalle_Accion = ifelse(is.null(detalle_accion), NA, as.character(detalle_accion)),
    Usuario = as.character(usuario),
    Usuario_Nombre = ifelse(is.null(usuario_nombre), NA, as.character(usuario_nombre)),
    Metadata = ifelse(is.null(metadata), NA, as.character(metadata)),
    stringsAsFactors = FALSE
  )

  # Intentar escribir en la base de datos
  tryCatch({
    DBI::dbWriteTable(conn, "LogsSARO", log_registro, append = TRUE, encoding = 'latin1')
    return(TRUE)
  }, error = function(e) {
    warning(sprintf("log_action: Error al escribir en LogsSARO: %s", e$message))
    return(FALSE)
  })
}


# Función auxiliar: Generar detalle de modificación ----
generar_detalle_modificacion <- function(old_values, new_values, campos_ignorar = NULL) {

  # Validar que ambos vectores tengan nombres
  if (is.null(names(old_values)) || is.null(names(new_values))) {
    warning("generar_detalle_modificacion: Los valores deben tener nombres (campos).")
    return("Modificación realizada")
  }

  # Obtener campos comunes
  campos_comunes <- intersect(names(old_values), names(new_values))

  # Remover campos a ignorar
  if (!is.null(campos_ignorar)) {
    campos_comunes <- setdiff(campos_comunes, campos_ignorar)
  }

  # Vector para almacenar cambios
  cambios <- c()

  # Comparar cada campo
  for (campo in campos_comunes) {
    old_val <- old_values[[campo]]
    new_val <- new_values[[campo]]

    # Convertir a string para comparación
    old_str <- ifelse(is.null(old_val) || is.na(old_val), "", as.character(old_val))
    new_str <- ifelse(is.null(new_val) || is.na(new_val), "", as.character(new_val))

    # Si son diferentes, agregar al detalle
    if (old_str != new_str) {
      cambios <- c(cambios, sprintf("%s de '%s' a '%s'", campo, old_str, new_str))
    }
  }

  # Generar detalle final
  if (length(cambios) == 0) {
    return("No se detectaron cambios")
  } else {
    detalle <- paste("Se modificaron los siguientes campos:", paste(cambios, collapse = ", "))
    return(detalle)
  }
}


# Función auxiliar: Formatear ID de referencia ----
formatear_id_referencia <- function(caso, id) {

  if (is.null(id) || is.na(id)) {
    return("")
  }

  id_str <- as.character(id)

  # Si ya tiene formato correcto, retornar tal cual
  if (grepl("^[RCE]", id_str) || grepl("^CE-", id_str)) {
    return(id_str)
  }

  # Formatear según el caso
  if (caso == "Riesgo") {
    return(paste0("R", id_str))
  } else if (caso == "Control") {
    return(paste0("C", id_str))
  } else {
    # Para eventos, retornar tal cual
    return(id_str)
  }
}


# Función auxiliar: Log simplificado para acciones estándar ----
log_accion_simple <- function(conn, caso, id_referencia, accion, usuario, usuario_nombre = NULL) {

  # Para acciones simples, el detalle es igual a la acción
  detalle <- paste0(stringr::str_to_sentence(accion), " de ", tolower(caso))

  return(log_action(
    conn = conn,
    caso = caso,
    id_referencia = id_referencia,
    accion = accion,
    detalle_accion = detalle,
    usuario = usuario,
    usuario_nombre = usuario_nombre
  ))
}
