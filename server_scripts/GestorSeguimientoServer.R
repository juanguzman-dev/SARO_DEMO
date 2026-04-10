
# Ocultar y mostrar campos ------------------------------------------------
configurarVistaSeguimiento <- function(input_id_caso, persona, organigramaSARO, casos_activos) {
  if (is.null(input_id_caso) || input_id_caso == "") {
    # Caso vacío
    if (persona %in% organigramaSARO$NOMBRE) {
      # SARO sin caso
      shinyjs::show(id = "seguimiento_chat")
      shinyjs::hide(id = "no_seguimiento")
      shinyjs::hide(id = "gestion_plan")
      shinyjs::hide(id = "chat_plan")
      shinyjs::show(id = "seguimiento_historico")
      shinyjs::disable(id = "plan_id_caso")
    } else {
      # No SARO sin caso
      shinyjs::hide(id = "seguimiento_chat")
      shinyjs::show(id = "no_seguimiento")
    }
  } else {
    # Caso seleccionado
    shinyjs::show(id = "seguimiento_chat")
    shinyjs::hide(id = "no_seguimiento")
    shinyjs::enable(id = "plan_id_caso")
    
    if (persona %in% organigramaSARO$NOMBRE) {
      shinyjs::show(id = "gestion_plan")
      shinyjs::show(id = "chat_plan")
      shinyjs::show(id = "seguimiento_historico")
    } else {
      shinyjs::show(id = "gestion_plan")
      shinyjs::show(id = "chat_plan")
      shinyjs::hide(id = "seguimiento_historico")
    }
  }
}

observeEvent(input$plan_id_caso, {
  print(paste("Valor seleccionado:", input$plan_id_caso))
  
  configurarVistaSeguimiento(
    input_id_caso = input$plan_id_caso,
    persona = persona(),
    organigramaSARO = organigramaSARO,
    casos_activos = casos_activos()
  )
})




observeEvent(input$plan_id_caso, {
  caso = casos_activos() %>%
    filter(ID_Caso == input$plan_id_caso)
  
  if (persona() %in% organigramaSARO$NOMBRE) {
    if(persona() %in% caso$Nombre) {
      shinyjs::show(id = "responsable_plan")
      shinyjs::show(id = "seguimiento_historico")
      shinyjs::show(id = "intro_manual")
      shinyjs::show(id = "anular_pregunta_respuesta")
    }
    else {
      shinyjs::hide(id = "responsable_plan")
      shinyjs::show(id = "seguimiento_historico")
      shinyjs::hide(id = "intro_manual")
      shinyjs::hide(id = "anular_pregunta_respuesta")
    }
  }
  else {
    shinyjs::hide(id = "responsable_plan")
    shinyjs::hide(id = "seguimiento_historico")
    shinyjs::hide(id = "intro_manual")
    shinyjs::hide(id = "anular_pregunta_respuesta")
  }
})


observeEvent(input$intro_manual, {
  if (input$intro_manual == "Introducción Manual") {
    shinyjs::hide(id = "responsable_plan")
    updateSelectInput(session, "responsable_plan", selected = persona())
  }
  else {
    updateSelectInput(session, "responsable_plan", selected = unique(union(organigramaCOLTE$NOMBRE, organigramaSARO$NOMBRE))[1])
    shinyjs::show(id = "responsable_plan")
  }
})


# Anular caso -------------------------------------------------------------


observeEvent(input$anular_pregunta_respuesta, {
  showModal(modalDialog(
    title = "Confirmación Anulación Caso",
    "Vas a Anular este caso, ¿Deseas continuar?",
    footer = tagList(
      actionButton("cancelar_anulacion_mensaje", "Cancelar"),
      actionButton("confirmar_anulacion_mensaje", "Confirmar")
    )
  ))
})

observeEvent(input$cancelar_anulacion_mensaje, {
  removeModal()
})

observeEvent(input$confirmar_anulacion_mensaje, {
  
  removeModal()
  caso = casos_activos() %>% 
    filter(ID_Caso == input$plan_id_caso)
  
  nombre = caso %>% pull(Nombre)
  
    # if (persona() %in% nombre) {
    #   rece = input$responsable_plan
    # }
    # else {
    #   rece = nombre
    # }
    anulado <- data.frame(
      ID_Caso = input$plan_id_caso,
      Responsable = input$responsable_plan,
      Nombre = persona(),
      Mensaje = "El caso en este chat ha sido anulado con éxito.",
      Archivo = as.character(NA),
      Timestamp = Sys.time() ,
      Receptor = input$responsable_plan,
      Estado = "Anulada",
      stringsAsFactors = FALSE
    )
    dbWriteTable(con_pronus_dg, "MensajesEROS", anulado, append = TRUE, encoding = 'latin1')
    
    seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", input$plan_id_caso),
                                  FechaReportado = Sys.time() ,
                                  Estado = 'En estudio',
                                  Seguimiento = paste0("El chat con ", str_to_title(input$responsable_plan), " ha sido anulado."),
                                  Notificado = NA,
                                  Usuario = str_to_title(persona()),
                                  Tipo_info = "Caso Anulado",
                                  Motivo_cierre = NA
    )
    
    dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')
})


# PARA CAMBIAR DE CASO  --------------------------------------------------------


observeEvent(input$tabsetgestor,{
  selecciones = casos_por_persona_seleccionar_plan(casos_activos(),persona(), organigramaSARO,mensajes_ero())
  shinyjs::delay(300, {
    updateSelectInput(
      session, 
      'plan_id_caso', 
      choices = unique(selecciones),
      selected = if (length(selecciones) > 0) selecciones[1] else NULL
    )
  })
})


chatUpdateCounter <- reactiveVal(0)                

chatHistory <- reactive({
  invalidateLater(5000, session)
  chatUpdateCounter()
  req(input$plan_id_caso)
  loadChatHistory(input$plan_id_caso)
})

observeEvent(input$plan_id_caso, {
  caso = casos_activos() %>%
    filter(ID_Caso == input$plan_id_caso)
  
  if(!(persona() %in% caso$Nombre)) {
    updateSelectInput(session, "responsable_plan", selected = persona())
  }
})


# Subir mensaje -----------------------------------------------------------


observeEvent(input$send, {
  caso = casos_activos() %>% 
    filter(ID_Caso == input$plan_id_caso)
  
  nombre = caso %>% pull(Nombre)
  
  if (input$mensaje_plan != "") {
    if (persona() %in% nombre) {
      rece = input$responsable_plan
    }
    else {
      rece = nombre
    }
    
    nuevo_mensaje <- data.frame(
      ID_Caso = input$plan_id_caso,
      Responsable = input$responsable_plan,
      Nombre = persona(),
      Mensaje = input$mensaje_plan,
      Archivo = as.character(NA),
      Timestamp = Sys.time() ,
      Receptor = rece,
      Estado = as.character(NA),
      stringsAsFactors = FALSE
    )
      dbWriteTable(con_pronus_dg, "MensajesEROS", nuevo_mensaje, append = TRUE, encoding = 'latin1')
    
    chatUpdateCounter(chatUpdateCounter() + 1)
    updateTextInput(session, "mensaje_plan", value = "")
    
    if (nuevo_mensaje$Nombre == nuevo_mensaje$Receptor) {
      # Esto es introducción Manual
      
      seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", input$plan_id_caso),
                                    FechaReportado = Sys.time() ,
                                    Estado = 'En estudio',
                                    Seguimiento = input$mensaje_plan,
                                    Notificado = NA,
                                    Usuario = str_to_title(persona()),
                                    Tipo_info = "Introducción Manual",
                                    Motivo_cierre = NA
      )
    }
    else {
      seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", input$plan_id_caso),
                                    FechaReportado = Sys.time() ,
                                    Estado = 'En espera de más datos',
                                    Seguimiento = paste0("Mensaje enviado a ", str_to_title(nuevo_mensaje$Receptor)),
                                    Notificado = NA,
                                    Usuario = str_to_title(persona()),
                                    Tipo_info = "Más Info",
                                    Motivo_cierre = NA
      )
    }
    
    dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')
    
    # Email
    correo_rece = organigramaCOLTE %>% 
      mutate(NOMBRE = toupper(NOMBRE)) %>% 
      filter(NOMBRE == toupper(rece)) %>% 
      pull(CORREO) %>% 
      trimws()
    
    # email <- envelope() %>%
    #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
    #   #to("nikolas.santacruz@pronus.co") %>%
    #   to(correo_rece) %>%
    #   subject("Mensaje nuevo seguimiento ERO") %>%
    #   text(paste0(
    #     "Buen día.\n\n",
    #     "Se recibió un nuevo mensaje para el evento ", input$plan_id_caso, " por parte de ", persona(),":\n",
    #     input$mensaje_plan, "\n\n",
    #     "Por favor remítase al módulo de seguimiento de RCP Pronus para responderla.\n\n",
    #     "Cordialmente,\nRCP Pronus"
    #   ))
    # 
    # smtp <- emayili::server(
    #   host = "pro.turbo-smtp.com",
    #   port = 465,
    #   username = "norman.ocampo@clusteritc.co",
    #   password = "Ncmgms0574**"
    # )
    # smtp(email, verbose = F)
  }
  else {
    showNotification("No se ha escrito ningun mensaje para enviar.")
  }
})


# Subir Archivo -----------------------------------------------------------


observeEvent(input$file_seguimiento, {
  # Mostrar modal de confirmación
  showModal(modalDialog(
    title = "Confirmación de subida",
    "¿Deseas subir este archivo?",
    footer = tagList(
      actionButton("cancel_upload", "Cancelar"),
      actionButton("confirm_upload", "Confirmar")
    )
  ))
})

observeEvent(input$cancel_upload, {
  removeModal()
  reset("file_seguimiento")
})


observeEvent(input$confirm_upload, {
  
  removeModal()
  
  archivo_temporal <- paste0(tempdir(), '/', input$file_seguimiento$name)
  
  file.copy(input$file_seguimiento$datapath, archivo_temporal)
  
  path_cargue = paste0('Coltefinanciera/SARO/Archivos_EROS/',
                       input$plan_id_caso,
                       '/')
  
  storage_multiupload(cont, archivo_temporal, paste0(path_cargue, input$file_seguimiento$name))
  
  dir.create("uploads", showWarnings = FALSE)
  
  caso = casos_activos() %>% 
    filter(ID_Caso == input$plan_id_caso)
  
  nombre = caso %>% pull(Nombre)
  
  if (persona() %in% nombre) {
    rece = input$responsable_plan
  }
  else {
    rece = nombre
  }
  
  archivos <- data.frame(
    ID_Caso = input$plan_id_caso,
    Responsable = input$responsable_plan,
    Nombre = persona(),
    Mensaje = paste0("Archivo enviado ", input$file_seguimiento$name),
    Archivo = input$file_seguimiento$name,
    Timestamp = Sys.time() ,
    Receptor = rece,
    Estado = as.character(NA),
    
    stringsAsFactors = FALSE
  )
  
  # Insertamos en la base de datos
  dbWriteTable(con_pronus_dg, "MensajesEROS", archivos, append = TRUE, encoding = 'latin1')
  
  # Reseteamos el input de archivo
  reset("file_seguimiento")
  
  if (archivos$Nombre == archivos$Receptor) {
    # Esto es introducción Manual

    seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", input$plan_id_caso),
                                  FechaReportado = Sys.time() ,
                                  Estado = 'En estudio',
                                  Seguimiento = paste0("Archivo enviado: ", input$file_seguimiento$name),
                                  Notificado = NA,
                                  Usuario = str_to_title(persona()),
                                  Tipo_info = "Introducción Manual",
                                  Motivo_cierre = NA
    )
  }
  else {
    seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", input$plan_id_caso),
                                  FechaReportado = Sys.time() ,
                                  Estado = 'En espera de más datos',
                                  Seguimiento = paste0("Archivo enviado a ", archivos$Receptor),
                                  Notificado = NA,
                                  Usuario = str_to_title(persona()),
                                  Tipo_info = "Más Info",
                                  Motivo_cierre = NA
    )
  }
  
  dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')
  
  # Email
  correo_rece = organigramaCOLTE %>% 
    mutate(NOMBRE = toupper(NOMBRE)) %>% 
    filter(NOMBRE == toupper(rece)) %>% 
    pull(CORREO) %>% 
    trimws()
  
  # email <- envelope() %>%
  #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
  #   #to("nikolas.santacruz@pronus.co") %>%
  #   to(correo_rece) %>%
  #   subject("Mensaje nuevo seguimiento ERO") %>%
  #   text(paste0(
  #     "Buen día.\n\n",
  #     "Se recibió un nuevo archivo para el caso ", input$plan_id_caso, " por parte de ", persona(),":\n",
  #     input$file_seguimiento$name, "\n\n",
  #     "Cordialmente,\nRCP Pronus"
  #   ))
  # 
  # smtp <- emayili::server(
  #   host = "pro.turbo-smtp.com",
  #   port = 465,
  #   username = "norman.ocampo@clusteritc.co",
  #   password = "Ncmgms0574**"
  # )
  # smtp(email, verbose = F)
})




output$gestor_chat <- renderText({
  caso = casos_activos() %>%
    filter(ID_Caso == input$plan_id_caso)
  caso$Nombre
})


#HISTORICO MENSAJES -----------------------------------------------------
observeEvent(input$plan_id_caso, {
  caso = casos_activos() %>%
    filter(ID_Caso == input$plan_id_caso)
  
  output$chatBox <- renderUI({
    messages <- chatHistory()
    
    if (persona() %in% caso$Nombre) {
      messages = messages %>% 
        filter(messages$Responsable == input$responsable_plan)
      
      # messages = messages %>% 
      #   filter((messages$Nombre == persona() & messages$Responsable == input$responsable_plan) |   ESTO ES COMO ESTABA ANTES DE QUE TODOS EN SARO PODIAN HABLAR CON TODOS 
      #            (messages$Nombre == input$responsable_plan & messages$Responsable == persona()))
    }
    else {
      messages = messages %>% 
        filter(messages$Responsable == persona())
    }
    if (nrow(messages) == 0) {
      messages = character(0)  # Devuelve un vector vacío si no hay mensajes
    } else {
      messages = paste(messages$Nombre, ":", messages$Mensaje)
    }
    # Mostrar cada mensaje en un párrafo separado
    lapply(messages, function(msg) {
      tags$p(msg)
    })
  })
})


# Mostrar archivos subidos ------------------------------------------------



output$fileList <- renderUI({
  invalidateLater(5000, session)
  
  files <- getFilesFromDatabase(input$plan_id_caso)
  
  files = files %>% 
    filter(files$Responsable == input$responsable_plan)
  
  if (nrow(files) == 0) {
    return(tags$p("No se han subido archivos"))
  }
  
  # Crear una lista simple de los archivos
  tags$ul(
    lapply(seq_len(nrow(files)), function(i) {
      tags$li(files$Archivo[i])
    })
  )
})


# Mostrar mensajes historicos ---------------------------------------------

# Función auxiliar para cargar casos
cargar_casos_historicos <- function() {
  mensajes_ero = dbReadTable(con_pronus_dg, "MensajesEROS")
  casos_lista <- sort(unique(mensajes_ero$ID_Caso), decreasing = TRUE)
  updateSelectizeInput(session, "historico_plan_id",
                      choices = casos_lista,
                      server = TRUE)
}

# Cargar automáticamente al cambiar a la pestaña de Seguimiento
observeEvent(input$tabsetgestor, {
  if (input$tabsetgestor == "seguimiento_gestor") {
    shinyjs::delay(300, {
      cargar_casos_historicos()
    })
  }
})

# Botón refrescar manual
observeEvent(input$actualizar_mensajes, {
  cargar_casos_historicos()
})

output$download_all_plan <- downloadHandler(
  filename = function() {
    req(input$historico_plan_id)
    paste0("archivos_caso_", input$historico_plan_id, ".zip")
  },
  content = function(file) {
    req(input$historico_plan_id)
    path_descargue <- paste0('Coltefinanciera/SARO/Archivos_EROS/', input$historico_plan_id)

    # Lista de archivos en el contenedor, asumimos que es un vector de rutas/nombres de archivos
    files <- list_storage_files(container = cont, info = 'name', dir = path_descargue)

    carpeta_temp <- file.path(tempdir(), input$historico_plan_id)
    dir.create(carpeta_temp, recursive = TRUE, showWarnings = FALSE)

    unlink(list.files(carpeta_temp, full.names = TRUE), recursive = TRUE, force = TRUE)

    # Descargar cada archivo al directorio temporal
    for (i in files) {  # Acceder directamente al vector de archivos
      archivo_local <- file.path(carpeta_temp, basename(i))  # Crear la ruta de descarga local

      #print(paste("Descargando archivo:", i, "a", archivo_local))
      # Descargar el archivo desde Azure al directorio temporal
      storage_download(cont, i, archivo_local, overwrite = TRUE)
    }

    # Crear archivo zip con la carpeta completa
    if (length(list.files(carpeta_temp, recursive = TRUE, full.names = TRUE)) > 0) {
      zip::zipr(zipfile = file, files = carpeta_temp)
    }
  }
)

observeEvent(input$buscar_historico, {
  req(input$historico_plan_id)
  # casos_activos = dbReadTable(con_pronus_dg, "Gestor")
  caso = casos_activos() %>%
    filter(ID_Caso == input$historico_plan_id)

  mensajes_ero = dbReadTable(con_pronus_dg, "MensajesEROS")
  mensajes_filtrados <- mensajes_ero %>%
    filter(ID_Caso == input$historico_plan_id) %>%
    arrange(Responsable) %>%
    arrange(Timestamp) %>%
    mutate(
      Timestamp = format(
        as.POSIXct(Timestamp, tz = "UTC"),
        tz = "America/Bogota",
        usetz = FALSE,
        format = "%Y-%m-%d %H:%M"
      )
    )

  # Now, check if 'Nombre' is not in 'caso$Nombre' and replace 'Responsable'
  # mensajes_filtrados <- mensajes_filtrados %>%
  #   mutate(Responsable = ifelse(!(Nombre %in% caso$Nombre), caso$Nombre, Responsable))


  # Mostrar el botón de descarga solo después de la búsqueda
  output$download_button_ui <- renderUI({
    downloadButton("download_all_plan", "Descargar los archivos")
  })
  
  output$tabla_plan <- renderReactable({
    
    mensajes_filtrados = mensajes_filtrados %>% 
      arrange(ID_Caso, Responsable, Timestamp)
    
    reactable(
      mensajes_filtrados[, c("Nombre", "Receptor", "Mensaje", "Archivo", "Timestamp", "Estado")] %>% 
        arrange(Timestamp),
      fullWidth = TRUE,
      width = "auto",
      filterable = TRUE,
      showPageSizeOptions = TRUE,
      onClick = "expand",
      height = "auto",
      columns = list(
        Nombre = colDef(name = "Emisor", align = "center"),
        Receptor = colDef(name = "Receptor", align = "center"),
        Mensaje = colDef(name = "Mensajes", align = "center"),
        Archivo = colDef(name = "Archivos", align = "center"),
        Timestamp = colDef(name = "Fecha", align = "center")
      )
    )
  })
  
  output$download_mensajes_ui <- renderUI({
    downloadButton("download_mensajes", "Descargar los mensajes")
  })
})

output$download_mensajes <- downloadHandler(
  filename = function() {
    req(input$historico_plan_id)
    paste("mensajes_", input$historico_plan_id, ".xlsx", sep = "")
  },
  content = function(file) {
    req(input$historico_plan_id)

    mensajes_ero = dbReadTable(con_pronus_dg, "MensajesEROS")
    mensajes_filtrados <- mensajes_ero %>%
      filter(ID_Caso == input$historico_plan_id) %>%
      arrange(Responsable) %>%
      arrange(Timestamp) %>%
      mutate(
        Timestamp = format(
          as.POSIXct(Timestamp, tz = "UTC"),
          tz = "America/Bogota",
          usetz = FALSE,
          format = "%Y-%m-%d %H:%M"
        )
      )

    colnames(mensajes_filtrados)[colnames(mensajes_filtrados) == "Nombre"] <- "Emisor"
    colnames(mensajes_filtrados)[colnames(mensajes_filtrados) == "Timestamp"] <- "Fecha"

    write.xlsx(mensajes_filtrados[, c("Emisor", "Receptor", "Mensaje", "Archivo", "Fecha")], file)
  }
)


# Descargar todos los mensajes --------------------------------------------


output$descarga_todos_casos_mensajes <- downloadHandler(
  filename = function() {
    "Mensajes_Historicos.xlsx"
  },
  content = function(file) {

    # Override de as.Date.numeric (solo funciona en primera descarga, luego queda bloqueado)
    tryCatch({
      assignInNamespace("as.Date.numeric", function(x, origin = "1970-01-01", ...) {
        base::as.Date.numeric(x, origin = origin, ...)
      }, ns = "base")
    }, error = function(e) {
      # Si falla porque está bloqueado, el override ya existe en memoria - continuar
      NULL
    })

    tryCatch({

      safe_bizdays <- function(from, to, cal) {
        if (any(is.na(from), is.na(to))) {
          return(NA_integer_)
        }
        tryCatch(
          bizdays::bizdays(from, to, cal),
          error = function(e) NA_integer_
        )
      }

    mensajes_raw <- dbReadTable(con_pronus_dg, "MensajesEROS") %>%
      select(-Datapath)

    # Convertir timestamps de forma robusta
    # ODBC Driver 17 devuelve números, FreeTDS devuelve POSIXct
    if (nrow(mensajes_raw) > 0 && is.numeric(mensajes_raw$Timestamp[1])) {
      # Es numérico (ODBC Driver 17) - usar origin
      mensajes <- mensajes_raw %>%
        mutate(
          Timestamp_convertido = as.POSIXct(Timestamp, origin = "1970-01-01", tz = "UTC"),
          Timestamp_str = format(
            Timestamp_convertido,
            tz = "America/Bogota",
            usetz = FALSE,
            format = "%Y-%m-%d %H:%M:%S"
          )
        )
    } else {
      # Ya es POSIXct (FreeTDS) - conversión estándar
      mensajes <- mensajes_raw %>%
        mutate(
          Timestamp_convertido = as.POSIXct(Timestamp, tz = "UTC"),
          Timestamp_str = format(
            Timestamp_convertido,
            tz = "America/Bogota",
            usetz = FALSE,
            format = "%Y-%m-%d %H:%M:%S"
          )
        )
    }

    mensajes <- mensajes %>%
      arrange(ID_Caso, Timestamp_str)

## Calcular festivos -------------------------------------------------------

    #FestivosColombia <- as.Date(generar_festivos_colombia_completos(2016:year(Sys.Date())))
    anio_max <- lubridate::year(max(mensajes$Timestamp_convertido, na.rm = TRUE))

    FestivosColombia <- generar_festivos_colombia_completos(2016:(anio_max + 1))

    # Primero elimina el calendario si ya existe (por si acaso)
    try(bizdays::remove_calendars("Colombia"), silent = TRUE)

    # Luego crea el calendario con parámetros simplificados
    bizdays::create.calendar(
      name = "Colombia",
      weekdays = c("saturday", "sunday"),
      holidays = FestivosColombia,
      adjust.from = adjust.next,
      adjust.to = adjust.previous
    )
    
    # ESTE CODIGO COMENTADO ERA COMO ESTABA LA METODOLOGIA ANTES, (EL PRIMER MENSAJE ES 0 DIAS HABILES)FUNCION Y CODIGO
    
    # safe_bizdays <- function(from, to, cal) {
    #   if (is.na(from) | is.na(to)) {
    #     return(0)
    #   } else {
    #     return(bizdays::bizdays(from, to, cal))
    #   }
    # }

    # mensajes <- mensajes %>%
    #   mutate(fecha_calendario = as.Date(Timestamp)) %>% 
    #   arrange(ID_Caso, Responsable, Timestamp) %>%
    #   group_by(ID_Caso, Responsable) %>%
    #   mutate(
    #     lag_fecha = lag(fecha_calendario),
    #     dias_habiles = purrr::map2_int(
    #       lag_fecha,
    #       fecha_calendario,
    #       ~ safe_bizdays(.x, .y, cal = "Colombia")
    #     )
    #   ) %>%
    #   ungroup() %>% 
    #   select(-lag_fecha)
    # 
    # mensajes <- mensajes %>% 
    #   mutate(fecha_calendario = as.Date(Timestamp)) %>% 
    #   arrange(ID_Caso, Responsable, Timestamp) 
    # 
    # cols <- c("ID_Caso", "Nombre", "Receptor", "Mensaje", "Archivo", "Timestamp", "Estado", "dias_habiles")
    # 
    # mensajes = mensajes[,cols]
    # 
    # colnames(mensajes)[colnames(mensajes) == "Nombre"] <- "Emisor"
    # colnames(mensajes)[colnames(mensajes) == "Timestamp"] <- "Fecha"
    # colnames(mensajes)[colnames(mensajes) == "dias_habiles"] <- "Dias Hábiles Transcurridos"
    # colnames(mensajes)[colnames(mensajes) == "ID_Caso"] <- "ID del Caso"
    
    # 1. Identificar casos abiertos
    open_cases <- casos_activos() %>%
      filter(startsWith(ID_Caso, 'CE')) %>%
      pull(ID_Caso) %>%
      unique()

    # 2. Procesar todos los mensajes con lógica simple
    # Convertir Timestamp_convertido a Date con origin por seguridad
    mensajes <- mensajes %>%
      mutate(fecha_cal = tryCatch(
        as.Date(Timestamp_convertido),
        error = function(e) as.Date(Timestamp_convertido, origin = "1970-01-01")
      ))

    mensajes <- mensajes %>%
      arrange(ID_Caso, Responsable, Timestamp_str) %>%
      group_by(ID_Caso, Responsable) %>%
      mutate(
        fecha_siguiente = lead(fecha_cal),
        es_ultimo = is.na(fecha_siguiente),
        Dias.Habiles.Transcurridos = purrr::pmap_int(
          list(
            fecha_cal,
            fecha_siguiente,
            es_ultimo,
            ID_Caso
          ),
          function(fecha_actual, fecha_sig, es_ult, id_caso) {
            if (!es_ult) {
              safe_bizdays(fecha_actual, fecha_sig, cal = "Colombia")
            } else if (id_caso %in% open_cases) {
              # Sys.time() es POSIXct, as.Date funciona sin origin
              fecha_hoy <- as.Date(format(Sys.time(), "%Y-%m-%d"))
              safe_bizdays(fecha_actual, fecha_hoy, cal = "Colombia")
            } else {
              0L
            }
          }
        )
      ) %>%
      ungroup() %>%
      select(-fecha_siguiente, -es_ultimo, -Timestamp_convertido, -fecha_cal)

    # 3. Renombrar columnas
    mensajes <- mensajes %>%
      rename(
        `ID del Caso` = ID_Caso,
        Emisor = Nombre,
        Receptor = Receptor,
        Mensaje = Mensaje,
        Archivo = Archivo,
        Fecha = Timestamp_str,
        "Días Hábiles Transcurridos" = Dias.Habiles.Transcurridos
      ) %>%
      select(
        `ID del Caso`, Emisor, Receptor, Mensaje, Archivo, Fecha, Estado,
        "Días Hábiles Transcurridos"
      )

    write.xlsx(mensajes, file)

    }, error = function(e) {
      # Capturar el error y crear un archivo de texto con los detalles
      error_msg <- paste0(
        "ERROR EN DESCARGA\n",
        "=================\n\n",
        "Mensaje: ", e$message, "\n\n",
        "Llamada: ", paste(deparse(e$call), collapse = "\n"), "\n\n",
        "Traceback:\n",
        paste(capture.output(traceback()), collapse = "\n")
      )

      # Escribir el error en el archivo en lugar de Excel
      writeLines(error_msg, file)

      # También loguear en consola
      cat("\n", error_msg, "\n")
    })
  }
)
