
# Ocultar campos ----------------------------------------------------------

observeEvent(input$cont_t_perdida,{
  if(input$cont_t_perdida == "A"){
    shinyjs::show(id="campos_recuperacion_cont")
  } else{
    shinyjs::hide(id="campos_recuperacion_cont")
    shinyjs::hide(id = "recovery_cont")
  }
})

observeEvent(input$recovery,{
  if (input$recovery == "Sí"){
    shinyjs::show(id = "recovery_cont")
  } else{
    shinyjs::hide(id = "recovery_cont")
  }
})

observeEvent(input$contabilidad_id_caso, {

  contabilidad <- eros_pendientes_todo() %>%
    filter(ID_Caso == input$contabilidad_id_caso) %>%
    filter(!is.na(TipoPerdida))
    
  
  if (substr(input$contabilidad_id_caso,start = 1, stop = 2) == "CE") {
    shinyjs::show(id = "datos_cont")
    #shinyjs::show(id = "informe_contable")
  }
  else{
    shinyjs::hide(id = "datos_cont")
   #shinyjs::hide(id = "informe_contable")
  }
  
})


# Limitar fechas de recuperación -----------------------------------------

observe({
  req(input$contabilidad_id_caso)
  req(input$cont_t_perdida)

  tipo_perdida <- input$cont_t_perdida

  # Las restricciones de fecha solo aplican para Tipo A
  if (tipo_perdida == "A") {
    dataset_actual <- eros_pendientes_todo()

    # Para el mínimo: ÚLTIMA fecha de registro de pérdida (la recuperación debe ser igual o superior)
    ultima_perdida <- get_last_register_date(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)
    registro_actual <- isolate(normalize_input_date(input$register_date))

    # El límite base es la última pérdida registrada, o el registro actual si no hay histórico
    limite_min <- if (!is.na(ultima_perdida)) {
      ultima_perdida
    } else {
      registro_actual
    }

    # Para registros sucesivos de recuperación: obtener la última fecha de CUALQUIER tipo de recuperación
    ultima_recup_seguros <- get_last_recovery_date_seguros(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)
    ultima_recup_otros <- get_last_recovery_date_otros(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)

    # Obtener la fecha más reciente de CUALQUIER recuperación (seguros u otros)
    ultima_recup_global <- as.Date(NA)
    if (!is.na(ultima_recup_seguros) && !is.na(ultima_recup_otros)) {
      ultima_recup_global <- max(ultima_recup_seguros, ultima_recup_otros)
    } else if (!is.na(ultima_recup_seguros)) {
      ultima_recup_global <- ultima_recup_seguros
    } else if (!is.na(ultima_recup_otros)) {
      ultima_recup_global <- ultima_recup_otros
    }

    # Mínimo para AMBOS tipos de recuperación: la mayor entre (última pérdida) y (última recuperación global) - permite igual
    min_recuperacion <- if (!is.na(limite_min)) {
      if (!is.na(ultima_recup_global)) {
        max(limite_min, ultima_recup_global)  # Permite la misma fecha
      } else {
        limite_min  # Permite igual a la última pérdida
      }
    } else {
      ultima_recup_global
    }

    # El mínimo es el mismo para seguros y otros
    min_seguros <- min_recuperacion
    min_otros <- min_recuperacion

    # Actualizar opciones de fecha; presetear hora actual Colombia si está vacío o es medianoche
    # Usar Sys.time() en maxDate (no Sys.Date()) para que el timepicker no quede clampeado a 00:00
    update_recovery_date_with_default_time(session, "recovery_date_seguros",
                                           list(minDate = min_seguros, maxDate = Sys.time()))
    update_recovery_date_with_default_time(session, "recovery_date_otros",
                                           list(minDate = min_otros, maxDate = Sys.time()))
  } else {
    # Para Tipo B: sin restricciones de fecha
    update_recovery_date_with_default_time(session, "recovery_date_seguros",
                                           list(minDate = FALSE, maxDate = FALSE))
    update_recovery_date_with_default_time(session, "recovery_date_otros",
                                           list(minDate = FALSE, maxDate = FALSE))
  }
})


# Limitar selector de Fecha de Registro -----------------------------------

observe({
  req(input$contabilidad_id_caso)
  req(input$cont_t_perdida)

  tipo_perdida <- input$cont_t_perdida

  # Las restricciones de fecha solo aplican para Tipo A
  if (tipo_perdida == "A") {
    dataset_actual <- eros_pendientes_todo()
    limites_evento <- get_event_limits(dataset_actual, input$contabilidad_id_caso)
    fecha_descubrimiento <- limites_evento$descubrimiento

    # Obtener la ÚLTIMA fecha de registro existente (máxima)
    ultima_fecha_registro <- get_last_register_date(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)

    # Si hay registro existente, el mínimo es la misma fecha (permite igual, no anterior); si no, es la fecha de descubrimiento
    min_registro <- if (!is.na(ultima_fecha_registro)) {
      ultima_fecha_registro  # Permite la misma fecha que el último registro
    } else if (!is.na(fecha_descubrimiento)) {
      fecha_descubrimiento
    } else {
      NA
    }

    valor_actual <- isolate(normalize_input_date(input$register_date))
    nuevo_valor <- valor_actual
    if (!is.na(min_registro) && (is.na(valor_actual) || valor_actual < min_registro)) {
      nuevo_valor <- min_registro
    }
    # Asegurar que no sea posterior a hoy
    if (!is.na(nuevo_valor) && as.Date(nuevo_valor) > Sys.Date()) {
      nuevo_valor <- Sys.Date()
    }

    updateAirDateInput(session, "register_date",
                       value = if (is.na(nuevo_valor)) min_registro else nuevo_valor,
                       options = list(minDate = min_registro, maxDate = Sys.Date()))
  } else {
    # Para Tipo B: sin fecha
    updateAirDateInput(session, "register_date",
                       clear = TRUE,
                       options = list(minDate = FALSE, maxDate = FALSE))
  }
})


# Hora actual por defecto al seleccionar fecha ----------------------------

# Convierte POSIXct UTC (enviado por el browser) a hora Colombia para
# almacenar en la BD (que no maneja zona horaria).
fix_tz_colombia <- function(val) {
  if (is.null(val) || length(val) == 0 || !inherits(val, c("POSIXct", "POSIXt"))) return(val)
  if (is.na(val)) return(val)
  lubridate::force_tz(lubridate::with_tz(val, "America/Bogota"), "UTC")
}

# Actualiza las opciones de un picker de recuperación.
# Si el picker está vacío, inicializa con la fecha de hoy (Sys.Date) para que
# set_current_time_if_midnight detecte medianoche y corrija la hora.
# Si ya tiene un valor, solo actualiza las opciones sin tocar el valor.
update_recovery_date_with_default_time <- function(session, inputId, options_list) {
  val <- isolate(input[[inputId]])
  if (!inherits(val, c("POSIXct", "POSIXt")) || is.null(val) || is.na(val)) {
    updateAirDateInput(session, inputId, value = Sys.time(), options = options_list)
  } else {
    updateAirDateInput(session, inputId, options = options_list)
  }
}

set_current_time_if_midnight <- function(val, session, inputId) {
  if (!inherits(val, c("POSIXct", "POSIXt"))) return()
  # Detectar medianoche en UTC (registros viejos guardados como 00:00 UTC)
  # O medianoche en Colombia (selección del picker: 00:00 COT = 05:00 UTC)
  lt_utc <- as.POSIXlt(val, tz = "UTC")
  lt_col <- as.POSIXlt(lubridate::with_tz(val, "America/Bogota"))
  es_medianoche <- (lt_utc$hour == 0 && lt_utc$min == 0) ||
                   (lt_col$hour == 0 && lt_col$min == 0)
  if (es_medianoche) {
    now_col <- lubridate::with_tz(Sys.time(), "America/Bogota")
    now_lt  <- as.POSIXlt(now_col)
    lt_col$hour <- now_lt$hour
    lt_col$min  <- now_lt$min
    lt_col$sec  <- 0
    updateAirDateInput(session, inputId, value = as.POSIXct(lt_col))
  }
}

observeEvent(input$register_date, {
  set_current_time_if_midnight(input$register_date, session, "register_date")
}, ignoreInit = TRUE, ignoreNULL = TRUE)

observeEvent(input$recovery_date_seguros, {
  set_current_time_if_midnight(input$recovery_date_seguros, session, "recovery_date_seguros")
}, ignoreInit = TRUE, ignoreNULL = TRUE)

observeEvent(input$recovery_date_otros, {
  set_current_time_if_midnight(input$recovery_date_otros, session, "recovery_date_otros")
}, ignoreInit = TRUE, ignoreNULL = TRUE)


# Utilidades de validación ------------------------------------------------

coerce_to_date <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(as.Date(NA))
  }
  suppressWarnings(as.Date(value))
}

normalize_input_date <- function(value, sentinel = as.Date("2000-01-01")) {
  if (is.null(value) || length(value) == 0) return(as.POSIXct(NA))
  if (inherits(value, c("POSIXct", "POSIXt"))) {
    date_part <- suppressWarnings(as.Date(value))
    if (!is.na(date_part) && !is.na(sentinel) && date_part == as.Date(sentinel)) {
      return(as.POSIXct(NA))
    }
    return(value)
  }
  fecha <- coerce_to_date(value)
  if (!is.na(fecha) && !is.na(sentinel) && fecha == as.Date(sentinel)) {
    return(as.Date(NA))
  }
  fecha
}

first_valid_date <- function(values) {
  fechas <- coerce_to_date(values)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  fechas[1]
}

get_event_limits <- function(dataset, id_caso) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (nrow(df) == 0) {
    return(list(inicio = as.Date(NA), descubrimiento = as.Date(NA)))
  }
  if ("Iteracion" %in% names(df)) {
    df <- df %>% arrange(desc(Iteracion))
  }
  list(
    inicio = first_valid_date(df$FechaI),
    descubrimiento = first_valid_date(df$FechaD)
  )
}

sql_escape <- function(value) {
  if (is.null(value)) return("")
  gsub("'", "''", value)
}

parse_case_id <- function(id_caso) {
  if (is.null(id_caso) || is.na(id_caso)) {
    return(list(numero = NA, tipo = NA))
  }
  matches <- stringr::str_match(id_caso, "^CE-([0-9]+)-(.*)$")
  if (is.na(matches[1, 1])) {
    return(list(numero = NA, tipo = NA))
  }
  list(
    numero = suppressWarnings(as.numeric(matches[1, 2])),
    tipo = matches[1, 3]
  )
}

fetch_first_register_date_db <- function(id_caso, exclude_iter = NULL) {
  fecha_casos <- tryCatch({
    if (!is.null(exclude_iter)) {
      query <- sprintf("SELECT MIN(FechaRegistro) AS fecha FROM CasosEROS WHERE ID_Caso = '%s' AND Iteracion != %s",
                       sql_escape(id_caso), exclude_iter)
    } else {
      query <- sprintf("SELECT MIN(FechaRegistro) AS fecha FROM CasosEROS WHERE ID_Caso = '%s'", sql_escape(id_caso))
    }
    res <- dbGetQuery(con_pronus_dg, query)
    coerce_to_date(res$fecha)
  }, error = function(e) as.Date(NA))

  comp <- parse_case_id(id_caso)
  fecha_eros <- as.Date(NA)
  if (!is.na(comp$numero) && !is.na(comp$tipo)) {
    fecha_eros <- tryCatch({
      query <- sprintf("SELECT MIN(FechaRegistro) AS fecha FROM EROS WHERE ID_Ero = %s AND Tipo = '%s'",
                       comp$numero,
                       sql_escape(comp$tipo))
      res <- dbGetQuery(con_pronus_dg, query)
      coerce_to_date(res$fecha)
    }, error = function(e) as.Date(NA))
  }

  fechas_validas <- c(fecha_casos, fecha_eros)
  fechas_validas <- fechas_validas[!is.na(fechas_validas)]
  if (!length(fechas_validas)) {
    return(as.Date(NA))
  }
  min(fechas_validas)
}

get_first_register_date <- function(dataset, id_caso, extra_dates = NULL, exclude_iter = NULL, include_db = FALSE) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (!is.null(exclude_iter) && "Iteracion" %in% names(df)) {
    df <- df %>% filter(Iteracion != exclude_iter)
  }
  fechas <- c(df$FechaRegistro, extra_dates)
  if (include_db) {
    fechas <- c(fechas, fetch_first_register_date_db(id_caso, exclude_iter))
  }
  fechas <- coerce_to_date(fechas)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  min(fechas)
}

# Obtiene la ÚLTIMA (máxima) fecha de registro para validar nuevos registros
get_last_register_date <- function(dataset, id_caso, exclude_iter = NULL, include_db = FALSE) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (!is.null(exclude_iter) && "Iteracion" %in% names(df)) {
    df <- df %>% filter(Iteracion != exclude_iter)
  }
  fechas <- df$FechaRegistro
  if (include_db) {
    # Consultar la fecha máxima de la DB
    fecha_db <- tryCatch({
      query <- if (!is.null(exclude_iter)) {
        sprintf("SELECT MAX(FechaRegistro) AS fecha FROM CasosEROS WHERE ID_Caso = '%s' AND Iteracion != %s",
                sql_escape(id_caso), exclude_iter)
      } else {
        sprintf("SELECT MAX(FechaRegistro) AS fecha FROM CasosEROS WHERE ID_Caso = '%s'", sql_escape(id_caso))
      }
      res <- dbGetQuery(con_pronus_dg, query)
      coerce_to_date(res$fecha)
    }, error = function(e) as.Date(NA))
    fechas <- c(fechas, fecha_db)
  }
  fechas <- coerce_to_date(fechas)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  max(fechas)
}

get_min_recovery_date <- function(dataset, id_caso, exclude_iter = NULL, extra_dates = NULL) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (!is.null(exclude_iter) && "Iteracion" %in% names(df)) {
    df <- df %>% filter(Iteracion != exclude_iter)
  }
  fechas <- c(df$FechaRecuperacion, df$FechaRecuperacionOtros, extra_dates)
  fechas <- coerce_to_date(fechas)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  min(fechas)
}

# Obtiene la ÚLTIMA (máxima) fecha de recuperación por seguros para validar nuevos registros
get_last_recovery_date_seguros <- function(dataset, id_caso, exclude_iter = NULL, include_db = FALSE) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (!is.null(exclude_iter) && "Iteracion" %in% names(df)) {
    df <- df %>% filter(Iteracion != exclude_iter)
  }
  fechas <- df$FechaRecuperacion
  if (include_db) {
    fecha_db <- tryCatch({
      query <- if (!is.null(exclude_iter)) {
        sprintf("SELECT MAX(FechaRecuperacion) AS fecha FROM CasosEROS WHERE ID_Caso = '%s' AND Iteracion != %s",
                sql_escape(id_caso), exclude_iter)
      } else {
        sprintf("SELECT MAX(FechaRecuperacion) AS fecha FROM CasosEROS WHERE ID_Caso = '%s'", sql_escape(id_caso))
      }
      res <- dbGetQuery(con_pronus_dg, query)
      coerce_to_date(res$fecha)
    }, error = function(e) as.Date(NA))
    fechas <- c(fechas, fecha_db)
  }
  fechas <- coerce_to_date(fechas)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  max(fechas)
}

# Obtiene la ÚLTIMA (máxima) fecha de recuperación por otros para validar nuevos registros
get_last_recovery_date_otros <- function(dataset, id_caso, exclude_iter = NULL, include_db = FALSE) {
  df <- dataset %>% filter(ID_Caso == id_caso)
  if (!is.null(exclude_iter) && "Iteracion" %in% names(df)) {
    df <- df %>% filter(Iteracion != exclude_iter)
  }
  fechas <- df$FechaRecuperacionOtros
  if (include_db) {
    fecha_db <- tryCatch({
      query <- if (!is.null(exclude_iter)) {
        sprintf("SELECT MAX(FechaRecuperacionOtros) AS fecha FROM CasosEROS WHERE ID_Caso = '%s' AND Iteracion != %s",
                sql_escape(id_caso), exclude_iter)
      } else {
        sprintf("SELECT MAX(FechaRecuperacionOtros) AS fecha FROM CasosEROS WHERE ID_Caso = '%s'", sql_escape(id_caso))
      }
      res <- dbGetQuery(con_pronus_dg, query)
      coerce_to_date(res$fecha)
    }, error = function(e) as.Date(NA))
    fechas <- c(fechas, fecha_db)
  }
  fechas <- coerce_to_date(fechas)
  fechas <- fechas[!is.na(fechas)]
  if (!length(fechas)) {
    return(as.Date(NA))
  }
  max(fechas)
}

validate_register_bounds <- function(fecha_registro, limits) {
  if (is.na(fecha_registro)) {
    return(NULL)
  }
  if (!is.na(limits$inicio) && fecha_registro < limits$inicio) {
    return(paste0("La Fecha de Registro no puede ser anterior a la Fecha de Inicio (", limits$inicio, ")."))
  }
  if (!is.na(limits$descubrimiento) && fecha_registro < limits$descubrimiento) {
    return(paste0("La Fecha de Registro no puede ser anterior a la Fecha de Descubrimiento (", limits$descubrimiento, ")."))
  }
  NULL
}

validate_recovery_bounds <- function(fecha_recuperacion, ultima_perdida, label) {
  if (is.na(fecha_recuperacion)) {
    return(NULL)
  }
  if (is.na(ultima_perdida)) {
    return("Debes registrar una Fecha de Registro antes de ingresar recuperaciones.")
  }
  # La fecha de recuperación debe ser igual o superior a la última pérdida (permite igual)
  if (fecha_recuperacion < ultima_perdida) {
    return(paste0(label, " debe ser igual o posterior a la última contabilización de pérdida (", ultima_perdida, ")."))
  }
  NULL
}

min_date_for_field <- function(field_name, dataset, id_caso, exclude_iter = NULL) {
  if (is.null(id_caso) || is.na(id_caso)) {
    return(as.Date(NA))
  }
  if (field_name == "Fecha registro contable de Perdida") {
    limites <- get_event_limits(dataset, id_caso)
    # Obtener la última fecha de registro existente (excluyendo la fila actual si aplica)
    ultima_fecha <- get_last_register_date(dataset, id_caso, exclude_iter = exclude_iter, include_db = TRUE)

    # El mínimo es la mayor entre: la última fecha de registro (permite igual) y la fecha de descubrimiento
    if (!is.na(ultima_fecha)) {
      return(ultima_fecha)  # Permite la misma fecha
    } else if (!is.na(limites$descubrimiento)) {
      return(limites$descubrimiento)
    }
  }
  if (field_name %in% c("Fecha Recuperación por Seguros", "Fecha registro contable de Otras Recuperaciones")) {
    # Usar la ÚLTIMA fecha de pérdida (la recuperación debe ser igual o superior)
    ultima_perdida <- get_last_register_date(dataset, id_caso, include_db = TRUE)

    # Obtener la fecha más reciente de CUALQUIER tipo de recuperación (excluyendo la fila actual)
    ultima_recup_seguros <- get_last_recovery_date_seguros(dataset, id_caso, exclude_iter = exclude_iter, include_db = TRUE)
    ultima_recup_otros <- get_last_recovery_date_otros(dataset, id_caso, exclude_iter = exclude_iter, include_db = TRUE)

    ultima_recup_global <- as.Date(NA)
    if (!is.na(ultima_recup_seguros) && !is.na(ultima_recup_otros)) {
      ultima_recup_global <- max(ultima_recup_seguros, ultima_recup_otros)
    } else if (!is.na(ultima_recup_seguros)) {
      ultima_recup_global <- ultima_recup_seguros
    } else if (!is.na(ultima_recup_otros)) {
      ultima_recup_global <- ultima_recup_otros
    }

    # El mínimo es la mayor entre: (última pérdida) y (última recuperación global) - permite igual
    min_base <- ultima_perdida

    if (!is.na(min_base) && !is.na(ultima_recup_global)) {
      return(max(min_base, ultima_recup_global))  # Permite igual a ambas
    } else if (!is.na(ultima_recup_global)) {
      return(ultima_recup_global)
    } else if (!is.na(min_base)) {
      return(min_base)
    }
    return(as.Date(NA))
  }
  as.Date(NA)
}



# Seleccion de casos ------------------------------------------------------


observeEvent(input$tabsetgestor,{
  selecciones = casos_por_persona_contabilidad(persona(), organigramaSARO,casos_activos())
  updateSelectInput(session, 'contabilidad_id_caso', choices = unique(selecciones))
})

# observeEvent(input$enviar_contabilidad, {
#   shinyjs::show(id = "informe_contable")
# })

# Calculo de recuperación y/o Perdida -------------------------------------------------

output$recovery_q = renderText({
  
  currency_recovery_s = input$currency_recovery_s
  insurance_q = input$insurance_q
  
  currency_recovery_other = input$currency_recovery_other
  other_q = input$other_q
  
  if (input$currency_recovery_s != "Pesos" && input$currency_recovery_s != '-') {
    currency_recovery_s = "Pesos"
    insurance_q = as.numeric(input$insurance_q) * as.numeric(input$tasa_cambio_conta_q_seguros)
  }
  
  if (input$currency_recovery_other != "Pesos" && input$currency_recovery_other != '-') {
    currency_recovery_other = "Pesos"
    other_q = as.numeric(input$other_q) * as.numeric(input$tasa_cambio_conta_q_otros)
  }
  
  sprintf("$%s", format(other_q + insurance_q, big.mark = ",", decimal.mark = ".", scientific = FALSE))
  })

output$total_loss = renderText({
  currency = input$currency
  brute_q = input$brute_q
  
  currency_recovery_s = input$currency_recovery_s
  insurance_q = input$insurance_q
  
  currency_recovery_other = input$currency_recovery_other
  other_q = input$other_q
  
  
  if (input$currency != "Pesos" && input$currency != '-') {
    currency = "Pesos"
    brute_q = as.numeric(input$brute_q) * as.numeric(input$tasa_cambio_conta_q_bruta)
  }
  
  if (input$currency_recovery_s != "Pesos" && input$currency_recovery_s != '-') {
    currency_recovery_s = "Pesos"
    insurance_q = as.numeric(input$insurance_q) * as.numeric(input$tasa_cambio_conta_q_seguros)
  }
  
  if (input$currency_recovery_other != "Pesos" && input$currency_recovery_other != '-') {
    currency_recovery_other = "Pesos"
    other_q = as.numeric(input$other_q) * as.numeric(input$tasa_cambio_conta_q_otros)
  }
  
  sprintf("$%s", format(brute_q - (other_q + insurance_q), big.mark = ",", decimal.mark = ".", scientific = FALSE))
  })



# Mostrar tasa divisa -----------------------------------------------------

observeEvent(input$currency, {
  if (input$currency != "Pesos" && input$currency != '-') {
    shinyjs::show(id = "tasa_cambio_conta_q_bruta")
  }
  else {
    shinyjs::hide(id = "tasa_cambio_conta_q_bruta")
  }
})

observeEvent(input$currency_recovery_s, {
  if (input$currency_recovery_s != "Pesos" && input$currency_recovery_s != '-') {
    shinyjs::show(id = "tasa_cambio_conta_q_seguros")
  }
  else {
    shinyjs::hide(id = "tasa_cambio_conta_q_seguros")
  }
})

observeEvent(input$currency_recovery_other, {
  if (input$currency_recovery_other != "Pesos" && input$currency_recovery_other != '-') {
    shinyjs::show(id = "tasa_cambio_conta_q_otros")
  }
  else {
    shinyjs::hide(id = "tasa_cambio_conta_q_otros")
  }
})



# Seleccion cuenta PUC o ID -----------------------------------------------


is_updating <- reactiveVal(FALSE)

observeEvent(input$nombre_perdida_puc, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(`Nombre cuenta` == input$nombre_perdida_puc) %>% 
      pull(Subcuenta)
    updateSelectInput(session, 'monto_perdida_puc', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

observeEvent(input$monto_perdida_puc, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(Subcuenta == input$monto_perdida_puc) %>% 
      pull(`Nombre cuenta`)
    updateSelectInput(session, 'nombre_perdida_puc', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

# RECUPERACIONESSSSSSSS
observeEvent(input$nombre_puc_recuperado, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(`Nombre cuenta` == input$nombre_puc_recuperado) %>% 
      pull(Subcuenta)
    updateSelectInput(session, 'monto_puc_recuperado', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

observeEvent(input$monto_puc_recuperado, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(Subcuenta == input$monto_puc_recuperado) %>% 
      pull(`Nombre cuenta`)
    updateSelectInput(session, 'nombre_puc_recuperado', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

# OTROSSSSS
observeEvent(input$nombre_puc_otros, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(`Nombre cuenta` == input$nombre_puc_otros) %>% 
      pull(Subcuenta)
    updateSelectInput(session, 'puc_recup_otros', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

observeEvent(input$puc_recup_otros, {
  if (!is_updating()) {
    is_updating(TRUE)  # Activa la bandera
    seleccion = cuentas_contables %>% 
      filter(Subcuenta == input$puc_recup_otros) %>% 
      pull(`Nombre cuenta`)
    updateSelectInput(session, 'nombre_puc_otros', selected = seleccion)
    is_updating(FALSE)  # Desactiva la bandera
  }
})

# Subir gestion -----------------------------

observeEvent(input$enviar_contabilidad, {
  shinyjs::disable("enviar_contabilidad")

  # ultimo_caso_ero_cont <- eros_pendientes() %>% 
  #   filter(ID_Caso == input$contabilidad_id_caso) %>% 
  #   filter(!is.na(TipoPerdida)) %>% 
  #   filter(Iteracion == max(Iteracion)) %>% 
  #   arrange(Iteracion)
  
  ultimo_caso_ero <- eros_pendientes() %>%
    filter(ID_Caso == input$contabilidad_id_caso) %>%
    filter(Iteracion == max(Iteracion)) %>%
    distinct(ID_Caso, .keep_all = TRUE)
  

  shinyalert(size = "s",
             paste0("Contabilidad del caso: ", input$contabilidad_id_caso, " aprobada por  "," ", persona(), sep = ""),
             type='info',
             showCancelButton = TRUE,
             cancelButtonText = "Cancelar",
             confirmButtonText = "Envíar",
             confirmButtonCol = "#FE4902",
             closeOnClickOutside = TRUE,
             callbackR = function(x) {
             if (x == TRUE) {
                 
                 dataset_actual <- eros_pendientes_todo()
                 register_date <- normalize_input_date(input$register_date)
                 # Usar get_last_register_date para obtener la fecha más reciente
                 register_existente <- get_last_register_date(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)

                 # Obtener fechas de recuperación (necesarias para el data.frame)
                 recovery_date_seguros <- normalize_input_date(input$recovery_date_seguros)
                 recovery_date_otros <- normalize_input_date(input$recovery_date_otros)

                 # Las validaciones de fechas solo aplican a Tipo de Perdida "A"
                 tipo_perdida_actual <- input$cont_t_perdida

                 if (tipo_perdida_actual == "A") {

                 # Validar que la fecha de registro no sea posterior a hoy
                 if (!is.na(register_date) && as.Date(register_date) > Sys.Date()) {
                   showNotification("La Fecha de Registro no puede ser posterior a la fecha actual.", type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 # Validar que las fechas de recuperación no sean posteriores a hoy
                 if (!is.na(recovery_date_seguros) && as.Date(recovery_date_seguros) > Sys.Date()) {
                   showNotification("La Fecha de Recuperación por Seguros no puede ser posterior a la fecha actual.", type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 if (!is.na(recovery_date_otros) && as.Date(recovery_date_otros) > Sys.Date()) {
                   showNotification("La Fecha de Recuperación por Otros no puede ser posterior a la fecha actual.", type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 if (is.na(register_existente) && is.na(register_date)) {
                   showNotification("Debes ingresar la Fecha de Registro del evento.", type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 # Validar que la fecha de registro no sea anterior a la última (pero sí puede ser la misma)
                 if (!is.na(register_existente) && !is.na(register_date) && register_date < register_existente) {
                   showNotification(
                     paste0("La Fecha de Registro no puede ser anterior a la última contabilización registrada (", register_existente, ")."),
                     type = "error",
                     duration = 8
                   )
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 event_limits <- get_event_limits(dataset_actual, input$contabilidad_id_caso)
                 if (!is.na(register_date)) {
                   error_registro <- validate_register_bounds(register_date, event_limits)
                   if (!is.null(error_registro)) {
                     showNotification(error_registro, type = "error", duration = 8)
                     shinyjs::enable("enviar_contabilidad")
                     return()
                   }
                 }

                 # Usar la ÚLTIMA fecha de pérdida para validar recuperaciones (permite igual)
                 ultima_perdida <- get_last_register_date(
                   dataset_actual,
                   input$contabilidad_id_caso,
                   include_db = TRUE
                 )
                 # Si no hay pérdida existente pero se está registrando una, usar esa fecha
                 if (is.na(ultima_perdida) && !is.na(register_date)) {
                   ultima_perdida <- register_date
                 }

                 error_recuperacion_seg <- validate_recovery_bounds(
                   recovery_date_seguros,
                   ultima_perdida,
                   "La Fecha de Recuperación por Seguros"
                 )
                 if (!is.null(error_recuperacion_seg)) {
                   showNotification(error_recuperacion_seg, type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 # Obtener la fecha más reciente de CUALQUIER tipo de recuperación
                 ultima_recup_seguros <- get_last_recovery_date_seguros(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)
                 ultima_recup_otros <- get_last_recovery_date_otros(dataset_actual, input$contabilidad_id_caso, include_db = TRUE)

                 ultima_recup_global <- as.Date(NA)
                 if (!is.na(ultima_recup_seguros) && !is.na(ultima_recup_otros)) {
                   ultima_recup_global <- max(ultima_recup_seguros, ultima_recup_otros)
                 } else if (!is.na(ultima_recup_seguros)) {
                   ultima_recup_global <- ultima_recup_seguros
                 } else if (!is.na(ultima_recup_otros)) {
                   ultima_recup_global <- ultima_recup_otros
                 }

                 # Validar registros sucesivos de recuperación por seguros (no puede ser anterior a CUALQUIER recuperación anterior)
                 if (!is.na(recovery_date_seguros) && !is.na(ultima_recup_global) && recovery_date_seguros < ultima_recup_global) {
                   showNotification(
                     paste0("La Fecha de Recuperación por Seguros no puede ser anterior a la última recuperación registrada (", ultima_recup_global, ")."),
                     type = "error",
                     duration = 8
                   )
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 error_recuperacion_otros <- validate_recovery_bounds(
                   recovery_date_otros,
                   ultima_perdida,
                   "La Fecha de Recuperación por Otros"
                 )
                 if (!is.null(error_recuperacion_otros)) {
                   showNotification(error_recuperacion_otros, type = "error", duration = 8)
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 # Validar registros sucesivos de recuperación por otros (no puede ser anterior a CUALQUIER recuperación anterior)
                 if (!is.na(recovery_date_otros) && !is.na(ultima_recup_global) && recovery_date_otros < ultima_recup_global) {
                   showNotification(
                     paste0("La Fecha de Recuperación por Otros no puede ser anterior a la última recuperación registrada (", ultima_recup_global, ")."),
                     type = "error",
                     duration = 8
                   )
                   shinyjs::enable("enviar_contabilidad")
                   return()
                 }

                 } # Fin validaciones Tipo A

                 currency = input$currency
                 brute_q = input$brute_q
                 
                 currency_recovery_s = input$currency_recovery_s
                 insurance_q = input$insurance_q
                 
                 currency_recovery_other = input$currency_recovery_other
                 other_q = input$other_q
                 
                 monto_perdida_puc = input$monto_perdida_puc
                 monto_puc_recuperado = input$monto_puc_recuperado
                 puc_recup_otros = input$puc_recup_otros
                 
                 
                 if (input$currency != "Pesos" && input$currency != '-') {
                   currency = "Pesos"
                   brute_q = as.numeric(input$brute_q) * as.numeric(input$tasa_cambio_conta_q_bruta)
                 }
                 
                 if (input$currency_recovery_s != "Pesos" && input$currency_recovery_s != '-') {
                   currency_recovery_s = "Pesos"
                   insurance_q = as.numeric(input$insurance_q) * as.numeric(input$tasa_cambio_conta_q_seguros)
                 }
                 
                 if (input$currency_recovery_other != "Pesos" && input$currency_recovery_other != '-') {
                   currency_recovery_other = "Pesos"
                   other_q = as.numeric(input$other_q) * as.numeric(input$tasa_cambio_conta_q_otros)
                 }
                 # if (currency == '-') {
                 #   currency = NA
                 # }
                 # if (currency_recovery_s == '-') {
                 #   currency_recovery_s = NA
                 # }
                 # if (currency_recovery_other == '-') {
                 #   currency_recovery_other = NA
                 # }
                 if (monto_perdida_puc == '-') {
                   monto_perdida_puc = NA
                 }
                 if (monto_puc_recuperado == '-') {
                   monto_puc_recuperado = NA
                 }
                 if (puc_recup_otros == '-') {
                   puc_recup_otros = NA
                 }

                 # Para Tipo B no aplican fechas de recuperación: forzar NA
                 if (tipo_perdida_actual == "B") {
                   recovery_date_seguros <- as.POSIXct(NA)
                   recovery_date_otros   <- as.POSIXct(NA)
                 }

                 # Manejo de fechas vacías según tipo de registro (solo para Tipo A)
                 # Cuando se registra un gasto (pérdida), las fechas de recuperación deben quedar vacías
                 # Cuando se registra una recuperación, la fecha de gasto debe quedar vacía
                 if (tipo_perdida_actual == "A") {
                   es_registro_gasto <- !is.na(register_date) && as.numeric(brute_q) > 0
                   es_registro_recuperacion <- (!is.na(recovery_date_seguros) && as.numeric(insurance_q) > 0) ||
                                               (!is.na(recovery_date_otros) && as.numeric(other_q) > 0)

                   if (es_registro_gasto && !es_registro_recuperacion) {
                     # Es un registro de gasto: vaciar fechas de recuperación
                     recovery_date_seguros <- as.Date(NA)
                     recovery_date_otros <- as.Date(NA)
                   } else if (es_registro_recuperacion && !es_registro_gasto) {
                     # Es un registro de recuperación: vaciar fecha de registro
                     register_date <- as.Date(NA)
                   }
                   # Si es ambos (gasto y recuperación en el mismo registro), se mantienen ambas fechas
                 }

                 ultimo_caso <- data.frame(ID_Caso = ultimo_caso_ero$ID_Caso,
                                           Tipo = ultimo_caso_ero$Tipo,
                                           FechaI  = ultimo_caso_ero$FechaI,
                                           FechaF = ultimo_caso_ero$FechaF,
                                           FechaD  = ultimo_caso_ero$FechaD,
                                           RON1 = ultimo_caso_ero$RON1,
                                           RON2 = ultimo_caso_ero$RON2,
                                           RON3 = ultimo_caso_ero$RON3,
                                           Linea1  = ultimo_caso_ero$Linea1,
                                           Linea2  = ultimo_caso_ero$Linea2,
                                           Proceso  = ultimo_caso_ero$Proceso,
                                           Descripcion_Ero  = ultimo_caso_ero$Descripcion_Ero,
                                           Producto  = ultimo_caso_ero$Producto,
                                           Iteracion = as.numeric(ultimo_caso_ero$Iteracion) + 1,
                                           Departamento = ultimo_caso_ero$Departamento,
                                           Municipio = ultimo_caso_ero$Municipio,
                                           Prioridad = ultimo_caso_ero$Prioridad,
                                           Area = ultimo_caso_ero$Area,
                                           Canal = ultimo_caso_ero$Canal, 
                                           Riesgo = ultimo_caso_ero$Riesgo,
                                           GestorCaso = persona(),
                                           Usuario = persona(),
                                           Estado = 'En estudio',
                                           FechaReportado = Sys.time(),
                                           TipoPerdida = input$cont_t_perdida,
                                           FechaRegistro = register_date,
                                           Divisa = currency,
                                           QBruta = as.numeric(brute_q),
                                           CuentaPUCperdida = monto_perdida_puc,        #A
                                           Recup = input$recovery,
                                           FechaRecuperacion = recovery_date_seguros,
                                           Divisa_seguros = currency_recovery_s,        #A
                                           QSeguros = as.numeric(insurance_q),                      
                                           CuentaPUCseguros = monto_puc_recuperado,     #A
                                           FechaRecuperacionOtros = recovery_date_otros,#A
                                           Divisa_otros = currency_recovery_other,      #A
                                           QOtros = as.numeric(other_q),
                                           CuentaPUCotros = puc_recup_otros,            #A
                                           RTotal = as.numeric(insurance_q) + as.numeric(other_q),
                                           Pneta = as.numeric(brute_q) - as.numeric(insurance_q) - as.numeric(other_q))
                 
                 seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", ultimo_caso$ID_Caso),
                                               FechaReportado = Sys.time(),
                                               Estado = 'En estudio',
                                               Seguimiento = "El gestor ingreso la información contable",
                                               Notificado = NA,
                                               Usuario = str_to_title(persona()),
                                               Tipo_info = "Contabilización",
                                               Motivo_cierre = NA
                 )
                 
                 DBI::dbAppendTable(con_pronus_dg, 'CasosEros', ultimo_caso)
                 dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')

                 # Logging: Asignación de contabilidad a evento
                 tryCatch({
                   log_action(
                     conn = con_pronus_dg,
                     caso = "Evento",
                     id_referencia = ultimo_caso$ID_Caso,
                     accion = "asignación de contabilidad",
                     detalle_accion = paste0("Asignación de contabilidad al evento ", ultimo_caso$ID_Caso, " - QBruta: ", formatC(ultimo_caso$QBruta, format = "f", big.mark = ",", decimal.mark = "."), ", Pérdida neta: ", formatC(ultimo_caso$Pneta, format = "f", big.mark = ",", decimal.mark = ".")),
                     usuario = auth_output()$correo,
                     usuario_nombre = persona()
                   )
                 }, error = function(e) {
                   warning(paste("Error al registrar log de asignación de contabilidad:", e$message))
                 })

                 showNotification("El registro contable se subió exitosamente")
                 
                 updateSelectInput(session, "cont_t_perdida", selected = 'B')
                 
                 updateAirDateInput(session, "register_date", clear = TRUE)
                 updateSelectInput(session, "currency", selected = 'Pesos')
                 updateSelectInput(session, "nombre_perdida_puc", selected = '-')
                 updateSelectInput(session, "monto_perdida_puc", selected = '-')
                 updateSelectInput(session, "recovery", selected = 'No')
                 updateNumericInput(session, 'brute_q', value = "0")
                 updateNumericInput(session, 'tasa_cambio_conta_q_bruta', value = "0")
  
                 updateAirDateInput(session, "recovery_date_seguros", clear = TRUE)
                 updateSelectInput(session, "currency_recovery_s", selected = 'Pesos')
                 updateSelectInput(session, "monto_puc_recuperado", selected = '-')
                 updateSelectInput(session, "nombre_puc_recuperado", selected = '-')
                 updateNumericInput(session, 'insurance_q', value = "0")
                 updateNumericInput(session, 'tasa_cambio_conta_q_seguros', value = "0")
  
                 updateAirDateInput(session, "recovery_date_otros", clear = TRUE)
                 updateSelectInput(session, "currency_recovery_other", selected = 'Pesos')
                 updateSelectInput(session, "nombre_puc_otros", selected = '-')
                 updateSelectInput(session, "puc_recup_otros", selected = '-')
                 updateNumericInput(session, 'other_q', value = "0")
                 updateNumericInput(session, 'tasa_cambio_conta_q_otros', value = "0")
                 
                 correo_coordinacion = "CoordinacionEquipoSARO@coltefinanciera.co"
                 correo_contabilidad = "Contabilidad@coltefinanciera.com.co"
                 id = sub("^CE-([0-9]+)-.*", "\\1", input$contabilidad_id_caso)
                 correo_delegado = organigramaSARO %>% 
                   mutate(NOMBRE = toupper(NOMBRE)) %>% 
                   filter(NOMBRE == toupper(persona())) %>% 
                   pull(CORREO)
                 
                 # if (ultimo_caso$TipoPerdida == 'A') {
                 #   email <- envelope() %>%
                 #     from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                 #     #to("nikolas.santacruz@pronus.co") %>%
                 #     to(correo_coordinacion, correo_contabilidad) %>%
                 #     cc(correo_delegado) %>%
                 #     subject(paste0("Contabilización Evento ", id)) %>%
                 #     text(paste0("Se recibió una nueva solicitud de registro contable en cuentas SARO para el evento ", id,
                 #                 " por parte de ", persona(), " para su análisis y gestión. Por favor remita el soporte contable del",
                 #                 " evento de riesgo ", id, " al correo CoordinacionEquipoSARO@coltefinanciera.co o al gestor.\n\n",
                 #                 "- Tipo de perdida: ", ultimo_caso$TipoPerdida, "\n",
                 #                 "- Fecha de perdida: ", register_date, "\n",
                 #                 "- Divisa perdida: ", currency, "\n",
                 #                 "- Perdida Bruta: ", brute_q, "\n",
                 #                 "- Cuenta PUC perdida: ", monto_perdida_puc, "\n",
                 #                 "- Recuperación: ", input$recovery, "\n",
                 #                 "- Fecha recuperación seguros: ", recovery_date_seguros, "\n",
                 #                 "- Divisa seguros: ", currency_recovery_s, "\n",
                 #                 "- Recuperación seguros: ", insurance_q, "\n",
                 #                 "- Cuenta PUC seguros: ", monto_puc_recuperado, "\n",
                 #                 "- Fecha recuperación otros: ", recovery_date_otros, "\n",
                 #                 "- Divisa otros: ", currency_recovery_other, "\n",
                 #                 "- Recuperación otros: ", other_q, "\n",
                 #                 "-  PUC otros: ", puc_recup_otros, "\n"
                 #                 #"- Recuperación: ", ultimo_caso$RTotal, "\n",
                 #                 #"- Perdida neta: ", ultimo_caso$Pneta, "\n"
                 #     ))
                 #   
                 #   smtp <- emayili::server(
                 #     host = "pro.turbo-smtp.com",
                 #     port = 465,
                 #     username = "norman.ocampo@clusteritc.co",
                 #     password = "Ncmgms0574**"
                 #   )
                 #   smtp(email, verbose = F)
                 # }
               }
               shinyjs::enable("enviar_contabilidad")
             }
  )
})

# ero_filtrado <- reactive({
#   req(input$contabilidad_id_caso)
#   ero_reciente <- eros_pendientes() %>% 
#     filter(ID_Caso == input$contabilidad_id_caso) %>% 
#     filter(!is.na(TipoPerdida))
#   
#   cols <- c("ID_Caso", "TipoPerdida", "FechaRegistro", "Divisa", "QBruta",
#             "Recup", "FechaRecuperacion", "Divisa_seguros", "CuentaPUCseguros",
#             "QSeguros", "FechaRecuperacionOtros", "Divisa_otros", "CuentaPUCotros",
#             "QOtros", "RTotal", "Pneta", "Linea1")
#   
#   ero_reciente[, cols, drop = FALSE]
# })



# Tabla contabilidad ------------------------------------------------------

output$tabla_informe_contable <- renderDataTable(
  fn_tabla_conta(eros_pendientes_todo())
)

output$download_excel <- downloadHandler(
  filename = function() { "EROS_contabilidad_historico.xlsx" },
  content = function(file) {
    library(openxlsx)
    
    ero_reciente <- eros_pendientes_todo()
    ero_ahora    <- fn_conta_eros(ero_reciente)
    ero_conta    <- fn_cambiar_nombre_conta2(ero_ahora)
    
    ero_conta2 <- eros() %>% 
      # Aseguramos que las fechas son Date
      mutate(
        FechaRegistro          = as.Date(FechaRegistro),
        FechaRecuperacion      = as.Date(FechaRecuperacion),
        FechaRecuperacionOtros = as.Date(FechaRecuperacionOtros)
      ) %>% 
      # Fecha del evento = mínima no-NA entre las 3 fechas
      mutate(
        FechaEvento = pmin(FechaRegistro,
                           FechaRecuperacion,
                           FechaRecuperacionOtros,
                           na.rm = TRUE)
      ) %>% 
      # Nos quedamos solo con filas que tengan al menos una fecha válida
      filter(!is.na(FechaEvento)) %>% 
      
      # Rellenamos columnas derivadas
      mutate(
        DivisaSeguros = Divisa,
        DivisaOtros   = Divisa,
        Usuario       = Nombre,
        `ID del Caso` = paste0("CE-", ID_Ero, "-", Tipo)
      ) %>% 
      
      # Orden correcto: por caso y por fecha de evento
      arrange(`ID del Caso`, FechaEvento) %>% 
      
      # Ahora sí, iteración y acumulados por caso
      group_by(`ID del Caso`) %>% 
      mutate(
        Iteracion         = row_number(),
        QBrutaAcumulada   = cumsum(QBruta),
        QSegurosAcumulada = cumsum(QSeguros),
        QOtrosAcumulada   = cumsum(QOtros),
        RTotalAcumulada   = cumsum(RTotal),
        PnetaAcumulada    = cumsum(Pneta)
      ) %>% 
      ungroup() %>% 
      
      # Dejamos solo las columnas finales que te interesan
      select(
        Iteracion, `ID del Caso`, TipoPerdida,
        FechaRegistro,
        Divisa, QBruta, QBrutaAcumulada, CuentaPUCperdida,
        Recup, FechaRecuperacion,
        DivisaSeguros, QSeguros, QSegurosAcumulada, CuentaPUCseguros,
        FechaRecuperacionOtros, DivisaOtros, QOtros, QOtrosAcumulada, CuentaPUCotros,
        RTotal, RTotalAcumulada, Pneta, PnetaAcumulada,
        Linea1, Nombre, Usuario
      ) %>% 
      # 🔹 Aquí las volvemos character
      mutate(
        FechaRegistro          = as.character(FechaRegistro),
        FechaRecuperacion      = as.character(FechaRecuperacion),
        FechaRecuperacionOtros = as.character(FechaRecuperacionOtros)
      )
    
    mk <- names(ero_conta)
    
    # 2. Asignas esos nombres a LAS columnas de ero_conta2
    names(ero_conta2) <- mk
    
    # 2. Unir los dos dataframes
    ero_conta <- ero_conta %>% 
      bind_rows(ero_conta2)

    # Crear workbook
    wb <- createWorkbook()
    addWorksheet(wb, "EROS Contabilidad")
    writeData(wb, "EROS Contabilidad", ero_conta)
    
    cols_pesos <- c(
      "Cuantía Bruta acumulada",
      "Perdida Neta acumulada",
      "Cuantía Recuperada por Seguros acumulada",
      "Cuantía Recuperada por Seguros Individual",
      "Cuantía Otras Recuperaciones acumulada",
      "Cuantía Otras Recuperaciones Individual",
      "Cuantía Neta de Recuperaciones acumulada",
      "Cuantía Bruta Individual",
      "Cuantía Neta de Recuperaciones Individual",
      "Perdida Neta Individual"
    )
    
    # Crear estilo de pesos con símbolo $
    estilo_pesos <- createStyle(numFmt = '"$"#,##0')
    
    for (col in cols_pesos) {
      col_index <- which(names(ero_conta) == col)
      addStyle(wb, sheet = "EROS Contabilidad",
               style = estilo_pesos,
               rows = 2:(nrow(ero_conta)+1),
               cols = col_index,
               gridExpand = TRUE)
    }
    
    saveWorkbook(wb, file, overwrite = TRUE)
  }
)

observe({
  req(input$contabilidad_id_caso)
  
  result <- fn_tabla_conta_individual(
    ero_reciente = eros_pendientes_todo(),
    id = input$contabilidad_id_caso,
    session = session
  )
  
  tabla_data(result$data)
  output$tabla_informe_contable_individual <- renderDataTable({ result$table })
})

# Modal -------------------------------------------------------------------

tabla_data <- reactiveVal(NULL)
fila_seleccionada <- reactiveVal(NULL)

columnas_editables <- c(
  "Tipo de Perdida", "Fecha registro contable de Perdida", "Divisa",
  "Cuantía Bruta Individual", "Cuenta PUC Monto Perdida",
  "Recuperación", "Fecha Recuperación por Seguros", "Divisa_seguros",
  "Cuenta PUC Monto Recuperado por Seguros", "Cuantía Recuperada por Seguros Individual", 
  "Fecha registro contable de Otras Recuperaciones", "Divisa_otros", "Cuenta PUC Monto Recuperado por Otros",
  "Cuantía Otras Recuperaciones Individual"
)

# Paso 1: selección de fila y campo
observeEvent(input$tabla_informe_contable_individual_rows_selected, {
  req(tabla_data())
  
  fila_seleccionada(input$tabla_informe_contable_individual_rows_selected)
  columnas <- intersect(columnas_editables, names(tabla_data()))
  
  showModal(
    modalDialog(
      title = "Editor de Registro",
      selectInput("campo_a_editar", "Seleccione el campo a editar:", choices = columnas),
      footer = tagList(
        actionButton("continuar_edicion", "Continuar Edición", class = "btn-primary"),
        modalButton("Cancelar")
      )
    )
  )
})

# Paso 2: abrir modal con input dinámico
observeEvent(input$continuar_edicion, {
  req(input$campo_a_editar)
  
  removeModal()
  
  showModal(
    modalDialog(
      title = paste("Editar campo:", input$campo_a_editar),
      uiOutput("control_edicion"),
      footer = tagList(
        actionButton("guardar_cambio", "Guardar Cambio", class = "btn-primary"),
        modalButton("Cancelar")
      )
    )
  )
})

# Input dinámico según campo
output$control_edicion <- renderUI({
  req(input$campo_a_editar, fila_seleccionada(), tabla_data(), input$contabilidad_id_caso)
  
  data <- tabla_data()
  fila <- fila_seleccionada()
  campo <- input$campo_a_editar
  valor_actual <- data[fila, campo][[1]]
  dataset_modal <- eros_pendientes_todo()
  # Obtener la iteración de la fila seleccionada para excluirla del cálculo del mínimo
  iteracion_fila_ui <- if ("Iteracion" %in% names(data)) data[fila, "Iteracion"][[1]] else NULL
  min_permitida <- min_date_for_field(campo, dataset_modal, input$contabilidad_id_caso, exclude_iter = iteracion_fila_ui)
  min_param <- if (is.na(min_permitida)) NULL else min_permitida
  
  lista_divisas = c('Bolivar Fuerte','Chelin Austriaco',
                    'Corona Danesa', 'Corona Sueca', 'Dólar Australiano', 'Dólar Canadiense', 'Dólar Neozelandes',
                    'Dólares', 'Euro', 'Florin Holandes', 'Franco Belga', 'Franco Frances', 'Franco Suizo',
                    'Libra Esterlina', 'Lira Italiana', 'Marco Aleman', 'Moneda Cierre Pesos', 'Pesesta Española',
                    'Pesos', 'Tasa Divisa Pesos', 'Unidad de Valor Real', 'Yen Japones')
  
  selectores <- list(
    "Recuperación" = c("Sí", "No"),
    "Tipo de Perdida" = c("A", "B"),
    "Cuenta PUC Monto Perdida" = c(cuentas_contables$Subcuenta),
    "Cuenta PUC Monto Recuperado por Seguros" = c(cuentas_contables$Subcuenta),
    "Cuenta PUC Monto Recuperado por Otros" = c(cuentas_contables$Subcuenta),
    "Divisa" = lista_divisas,
    "Divisa_seguros" = lista_divisas,
    "Divisa_otros" = lista_divisas
  )
  
  if (grepl("Fecha", campo, ignore.case = TRUE)) {
    ajustar_fecha <- function(valor) {
      # Preservar POSIXct si el valor ya viene con hora desde la BD
      if (inherits(valor, c("POSIXct", "POSIXt"))) {
        if (!is.na(valor)) {
          if (!is.na(min_permitida) && as.Date(valor) < as.Date(min_permitida)) {
            return(as.POSIXct(min_permitida))
          }
          return(valor)
        }
      }
      fecha_valida <- tryCatch(as.Date(valor), error = function(e) as.Date(NA))
      if (is.na(fecha_valida)) {
        fecha_valida <- Sys.Date()
      }
      if (!is.na(min_permitida)) {
        if (is.na(fecha_valida) || fecha_valida < min_permitida) {
          return(min_permitida)
        }
      }
      if (!is.na(fecha_valida)) {
        return(fecha_valida)
      }
      Sys.Date()
    }
    valor_fecha <- ajustar_fecha(valor_actual)
    # Reemplazar hora de medianoche con hora actual Colombia
    if (!is.na(valor_fecha)) {
      posix_edit <- tryCatch(as.POSIXct(valor_fecha, tz = "UTC"), error = function(e) NULL)
      if (!is.null(posix_edit)) {
        lt_utc_e <- as.POSIXlt(posix_edit, tz = "UTC")
        lt_col_e <- as.POSIXlt(lubridate::with_tz(posix_edit, "America/Bogota"))
        es_media_edit <- (lt_utc_e$hour == 0 && lt_utc_e$min == 0) ||
                         (lt_col_e$hour == 0 && lt_col_e$min == 0)
        if (es_media_edit) {
          now_lt_e <- as.POSIXlt(lubridate::with_tz(Sys.time(), "America/Bogota"))
          lt_utc_e$hour <- now_lt_e$hour
          lt_utc_e$min  <- now_lt_e$min
          lt_utc_e$sec  <- 0
          valor_fecha <- lubridate::force_tz(as.POSIXct(lt_utc_e), "America/Bogota")
        }
      }
    }
    # Asegurar que el valor no sea posterior a hoy
    if (!is.na(valor_fecha) && as.Date(valor_fecha) > Sys.Date()) {
      valor_fecha <- Sys.Date()
    }
    return(tagList(
      checkboxInput("borrar_valor", "Eliminar valor", value = FALSE),
      airDatepickerInput(
        "valor_editado",
        label = NULL,
        value = if (is.na(valor_fecha)) NULL else valor_fecha,
        minDate = min_param,
        maxDate = Sys.Date(),
        autoClose = FALSE,
        dateFormat = "yyyy-MM-dd",
        clearButton = FALSE,
        language = "es",
        timepicker = TRUE,
        timepickerOpts = list(minutesStep = 1)
      )
    ))
  } else if (is.numeric(valor_actual)) {
    return(tagList(
      #checkboxInput("borrar_valor", "Eliminar valor", value = is.na(valor_actual)),
      numericInput("valor_editado", label = NULL, value = as.numeric(valor_actual), min = 0)
    ))
  } else if (campo %in% names(selectores)) {
    if (campo %in% c("Cuenta PUC Monto Perdida", 
                     "Cuenta PUC Monto Recuperado por Seguros", 
                     "Cuenta PUC Monto Recuperado por Otros")) {
      subcuenta <- as.character(valor_actual)
      nombre_cuenta <- cuentas_contables %>% filter(Subcuenta == subcuenta) %>% pull(`Nombre cuenta`)
      return(tagList(
        checkboxInput("borrar_valor", "Eliminar valor", value = FALSE),
        selectInput("valor_editado_nombre", "Nombre cuenta", choices = cuentas_contables$`Nombre cuenta`, selected = nombre_cuenta),
        selectInput("valor_editado", "Código Subcuenta", choices = cuentas_contables$Subcuenta, selected = subcuenta)
        
      ))
    }
    else if (campo %in% c("Tipo de Perdida")) {
      selectInput("valor_editado", NULL, choices = selectores[[campo]], selected = as.character(valor_actual))
    }
    else {
      return(tagList(
        checkboxInput("borrar_valor", "Eliminar valor", value = FALSE),
        selectInput("valor_editado", NULL, choices = selectores[[campo]], selected = as.character(valor_actual))
      ))
    }
  } else {
    return(tagList(
      checkboxInput("borrar_valor", "Eliminar valor", value = FALSE),
      textInput("valor_editado", label = NULL, value = as.character(valor_actual))
    ))
  }
})

is_updating <- reactiveVal(FALSE)

observeEvent(input$valor_editado_nombre, {
  req(!is_updating())
  is_updating(TRUE)
  seleccion <- cuentas_contables %>%
    filter(`Nombre cuenta` == input$valor_editado_nombre) %>%
    pull(Subcuenta)
  updateSelectInput(session, "valor_editado", selected = seleccion)
  is_updating(FALSE)
})

observeEvent(input$valor_editado, {
  req(!is_updating())
  is_updating(TRUE)
  seleccion <- cuentas_contables %>%
    filter(Subcuenta == input$valor_editado) %>%
    pull(`Nombre cuenta`)
  updateSelectInput(session, "valor_editado_nombre", selected = seleccion)
  is_updating(FALSE)
})


# Guardar cambio
observeEvent(input$guardar_cambio, {
  req(input$campo_a_editar, fila_seleccionada(), tabla_data(), input$valor_editado, input$contabilidad_id_caso)
  
  data <- tabla_data()
  fila <- fila_seleccionada()
  campo <- input$campo_a_editar
  
  id_caso <- input$contabilidad_id_caso        
  iteracion_fila <- data[fila, "Iteracion"][[1]]
  
  input_valor <- input$valor_editado  # Lo que el usuario editó
  print(input_valor)
  # Extraer el valor actual real de la fila y campo
  valor_actual <- data[fila, campo][[1]]  # Siempre [[1]] para evitar tibbles
  
  # Determinar el tipo de valor que debemos guardar
  nuevo_valor <- if (!is.null(input$borrar_valor) && input$borrar_valor) {
    if (grepl("Fecha", campo, ignore.case = TRUE)) {
      as.POSIXct(NA)
    }
    else {
      NA
    }
  } 
  else {
    if (grepl("Fecha", campo, ignore.case = TRUE)) {
      tryCatch({
        val <- if (inherits(input_valor, c("POSIXct", "POSIXt"))) {
          input_valor
        } else {
          as.POSIXct(as.Date(input_valor))
        }
        val
      }, error = function(e) NA)
    }
    else if (is.numeric(valor_actual)) {
      if (input_valor == "") NA else tryCatch(as.numeric(input_valor), error = function(e) NA)
    } 
    else {
      if (input_valor == "") NA else as.character(input_valor)
    } 
  }
  
  
  # # Ajuste para que fechas se guarden como texto YYYY-MM-DD en SQL
  # if (grepl("Fecha", campo, ignore.case = TRUE)) {
  #   nuevo_valor <- format(as.Date(nuevo_valor), "%Y-%m-%d")
  # }
  
  diccionario_columnas_sql <- c(
    "Tipo de Perdida" = "TipoPerdida",
    "Fecha registro contable de Perdida" = "FechaRegistro",
    "Divisa" = "Divisa",
    "Cuantía Bruta Individual" = "QBruta",
    "Cuenta PUC Monto Perdida" = "CuentaPUCperdida",
    "Recuperación" = "Recup",
    "Fecha Recuperación por Seguros" = "FechaRecuperacion",
    "Divisa_seguros" = "Divisa_seguros",
    "Cuenta PUC Monto Recuperado por Seguros" = "CuentaPUCseguros",
    "Cuantía Recuperada por Seguros Individual" = "QSeguros",
    "Fecha registro contable de Otras Recuperaciones" = "FechaRecuperacionOtros",
    "Divisa_otros" = "Divisa_otros",
    "Cuenta PUC Monto Recuperado por Otros" = "CuentaPUCotros",
    "Cuantía Otras Recuperaciones Individual" = "QOtros"
  )
  
  campo_sql <- diccionario_columnas_sql[[campo]]
  
  dataset_actual <- eros_pendientes_todo()
  event_limits_edicion <- get_event_limits(dataset_actual, id_caso)

  # Obtener el Tipo de Perdida de la fila seleccionada
  tipo_perdida_fila <- if ("Tipo de Perdida" %in% names(data)) {
    data[fila, "Tipo de Perdida"][[1]]
  } else {
    NA
  }

  # Las validaciones de fechas solo aplican a Tipo de Perdida "A"
  if (!is.na(tipo_perdida_fila) && tipo_perdida_fila == "A") {

  if (campo_sql == "FechaRegistro") {

    fecha_registro_nueva <- coerce_to_date(nuevo_valor)
    fecha_registro_actual <- coerce_to_date(valor_actual)

    # Validación: la fecha no puede ser posterior a hoy
    if (!is.na(fecha_registro_nueva) && fecha_registro_nueva > Sys.Date()) {
      showNotification("La Fecha de Registro no puede ser posterior a la fecha actual.", type = "error", duration = 8)
      return()
    }

    # Obtener otros registros excluyendo el actual
    ultima_fecha_registro <- get_last_register_date(dataset_actual, id_caso, exclude_iter = iteracion_fila, include_db = TRUE)
    min_recovery_total <- get_min_recovery_date(dataset_actual, id_caso)

    # Validación de fecha según si hay otros registros o es el único
    if (!is.na(fecha_registro_nueva)) {
      if (!is.na(ultima_fecha_registro)) {
        # Si hay otros registros, la nueva fecha no puede ser anterior a la ÚLTIMA de los otros (pero sí igual)
        if (fecha_registro_nueva < ultima_fecha_registro) {
          showNotification(
            paste0("La Fecha de Registro no puede ser anterior a la última contabilización registrada (", ultima_fecha_registro, ")."),
            type = "error",
            duration = 8
          )
          return()
        }
      } else {
        # Si es el único registro, la nueva fecha debe ser igual o posterior a la fecha de descubrimiento
        if (!is.na(event_limits_edicion$descubrimiento) && fecha_registro_nueva < event_limits_edicion$descubrimiento) {
          showNotification(
            paste0("La Fecha de Registro debe ser igual o posterior a la Fecha de Descubrimiento (", event_limits_edicion$descubrimiento, ")."),
            type = "error",
            duration = 8
          )
          return()
        }
      }
    }
    
    if (is.na(fecha_registro_nueva)) {
      # Verificar si hay otros registros de pérdida (excluyendo el actual)
      primera_perdida_otros <- get_first_register_date(dataset_actual, id_caso, exclude_iter = iteracion_fila, include_db = TRUE)
      if (is.na(primera_perdida_otros)) {
        showNotification("Cada evento debe conservar al menos una Fecha de Registro.", type = "error", duration = 8)
        return()
      }
      if (!is.na(min_recovery_total)) {
        showNotification("No puedes eliminar la Fecha de Registro mientras existan recuperaciones asociadas. Ajusta o elimina las recuperaciones primero.", type = "error", duration = 8)
        return()
      }
    } else {
      # Validar que la fecha no sea posterior a una recuperación ya contabilizada
      if (!is.na(min_recovery_total) && fecha_registro_nueva > min_recovery_total) {
        showNotification(paste0("La Fecha de Registro no puede ser posterior a una recuperación ya contabilizada (", min_recovery_total, ")."), type = "error", duration = 8)
        return()
      }
    }
    nuevo_valor <- fecha_registro_nueva
  } else if (campo_sql %in% c("FechaRecuperacion", "FechaRecuperacionOtros")) {

    fecha_recuperacion_nueva <- coerce_to_date(nuevo_valor)
    etiqueta <- if (campo_sql == "FechaRecuperacion") {
      "La Fecha de Recuperación por Seguros"
    } else {
      "La Fecha de Recuperación por Otros"
    }

    # Validación: la fecha no puede ser posterior a hoy
    if (!is.na(fecha_recuperacion_nueva) && fecha_recuperacion_nueva > Sys.Date()) {
      showNotification(paste0(etiqueta, " no puede ser posterior a la fecha actual."), type = "error", duration = 8)
      return()
    }

    # Usar la ÚLTIMA fecha de pérdida para validar recuperaciones (permite igual)
    ultima_perdida_existente <- get_last_register_date(dataset_actual, id_caso, include_db = TRUE)
    error_recuperacion <- validate_recovery_bounds(fecha_recuperacion_nueva, ultima_perdida_existente, etiqueta)
    if (!is.null(error_recuperacion)) {
      showNotification(error_recuperacion, type = "error", duration = 8)
      return()
    }

    # Validación de registros sucesivos: no puede ser anterior a CUALQUIER recuperación anterior (pero sí la misma)
    if (!is.na(fecha_recuperacion_nueva)) {
      # Obtener la fecha más reciente de CUALQUIER tipo de recuperación (excluyendo la fila actual)
      ultima_recup_seguros <- get_last_recovery_date_seguros(dataset_actual, id_caso, exclude_iter = iteracion_fila, include_db = TRUE)
      ultima_recup_otros <- get_last_recovery_date_otros(dataset_actual, id_caso, exclude_iter = iteracion_fila, include_db = TRUE)

      ultima_recup_global <- as.Date(NA)
      if (!is.na(ultima_recup_seguros) && !is.na(ultima_recup_otros)) {
        ultima_recup_global <- max(ultima_recup_seguros, ultima_recup_otros)
      } else if (!is.na(ultima_recup_seguros)) {
        ultima_recup_global <- ultima_recup_seguros
      } else if (!is.na(ultima_recup_otros)) {
        ultima_recup_global <- ultima_recup_otros
      }

      if (!is.na(ultima_recup_global) && fecha_recuperacion_nueva < ultima_recup_global) {
        showNotification(
          paste0(etiqueta, " no puede ser anterior a la última recuperación registrada (", ultima_recup_global, ")."),
          type = "error",
          duration = 8
        )
        return()
      }
    }

    nuevo_valor <- fecha_recuperacion_nueva
  }

  } # Fin validaciones Tipo A


  if (campo_sql %in% c("QBruta", "QSeguros", "QOtros")) {
    
    # Siempre obtenemos todos los valores relevantes
    query_valores <- "SELECT QBruta, QSeguros, QOtros FROM CasosEROS WHERE id_caso = ? AND Iteracion = ?"
    valores_actuales <- dbGetQuery(con_pronus_dg, query_valores, params = list(id_caso, iteracion_fila))
    
    qbruta_actual <- ifelse(length(valores_actuales$QBruta) == 0 || is.na(valores_actuales$QBruta), 0, as.numeric(valores_actuales$QBruta))
    qseguros_actual <- ifelse(length(valores_actuales$QSeguros) == 0 || is.na(valores_actuales$QSeguros), 0, as.numeric(valores_actuales$QSeguros))
    qotros_actual <- ifelse(length(valores_actuales$QOtros) == 0 || is.na(valores_actuales$QOtros), 0, as.numeric(valores_actuales$QOtros))
    
    # Actualizamos el campo correspondiente
    nuevo_valor_numeric <- as.numeric(nuevo_valor)
    
    if (campo_sql == "QBruta") {
      qbruta_actual <- nuevo_valor_numeric
    } else if (campo_sql == "QSeguros") {
      qseguros_actual <- nuevo_valor_numeric
    } else if (campo_sql == "QOtros") {
      qotros_actual <- nuevo_valor_numeric
    }
    
    # Calcular RTotal y Pneta con los nuevos valores
    nuevo_rtotal <- qseguros_actual + qotros_actual
    nuevo_pneta <- qbruta_actual - nuevo_rtotal
    
    # Hacer el UPDATE de los tres valores
    query <- sprintf("UPDATE CasosEROS SET [%s] = ?, RTotal = ?, Pneta = ?, GestorCaso = ? WHERE id_caso = ? AND Iteracion = ?", campo_sql)
    
    tryCatch({
      dbExecute(con_pronus_dg, query, params = list(nuevo_valor_numeric, nuevo_rtotal, nuevo_pneta, persona(), id_caso, iteracion_fila))
      showNotification(sprintf("Se actualizó %s, RTotal, Pneta y Gestor Caso correctamente.", campo_sql), type = "message")
    }, error = function(e) {
      showNotification(paste("Error al guardar en BD:", e$message), type = "error")
      removeModal()
      return()
    })
    
  } else {
    query <- sprintf("UPDATE CasosEROS SET [%s] = ?, GestorCaso = ? WHERE id_caso = ? AND Iteracion = ?", campo_sql)
    
    tryCatch({
      dbExecute(con_pronus_dg, query, params = list(nuevo_valor, persona(), id_caso, iteracion_fila))
      showNotification(sprintf("Se actualizó %s y Gestor Caso correctamente.", campo_sql), type = "message")
    }, error = function(e) {
      showNotification(paste("Error al guardar en BD:", e$message), type = "error")
      removeModal()
      return()
    })
  }
  
  
  # Refrescar datos desde base de datos
  nuevos_datos <- dbReadTable(con_pronus_dg, "CasosEros")  # ⚡ Trae de CasosEROS actualizado
  
  result <- fn_tabla_conta_individual(
    nuevos_datos,
    input$contabilidad_id_caso,
    session
  )
  
  tabla_data(result$data)  # Actualizar el reactivo en memoria
  output$tabla_informe_contable_individual <- renderDataTable({ result$table })
  
  removeModal()
})

# Llamar a contabilidad ---------------------------------------------------


observeEvent(input$llamar_contabilidad, {
  shinyjs::disable("llamar_contabilidad")
  
  shinyalert(size = "s",
             paste0("Va a contactar contabilidad para el caso: ", input$contabilidad_id_caso, ", enviar?", sep = ""),
             type='info',
             showCancelButton = TRUE,
             cancelButtonText = "Cancelar",
             confirmButtonText = "Envíar",
             confirmButtonCol = "#FE4902",
             closeOnClickOutside = TRUE,
             callbackR = function(x) {
               if (x == TRUE) {
                 
                 #correos = c("CarlGonz@coltefinanciera.com.co", "MariVill@coltefinanciera.com.co", "EliaBalc@coltefinanciera.com.co")
                 # Equipo SARO en cc
                     # email <- envelope() %>%
                     #   from("david.acero@pronus.co") %>%
                     #   to("nikolas.santacruz@pronus.co") %>%
                     #   subject("Solicitud de información contabe para el caso ", input$gestor_id_caso, ".") %>%
                     #   text(paste("Cordial saludo,\n\n","Se ha solicitado mayor información para el caso ", input$gestor_id_caso,
                     #              ".\n", "Muchas gracias"))
                     # smtp <- server(
                     #   host = "pro.turbo-smtp.com",
                     #   port = 465,
                     #   username = "david.acero@pronus.co",
                     #   password = "Pronus2021"
                     # 
                     # )
                     # smtp(email, verbose = TRUE)
               }
               shinyjs::enable("llamar_contabilidad")
             }
  )
})
