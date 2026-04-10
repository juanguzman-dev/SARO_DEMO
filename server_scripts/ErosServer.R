
output$eros_responsable_proceso <- renderText({
  fn_informacion_proceso_colte(organigrama, input$cambiar_Subproceso)[[1]]
})

output$eros_correo_responsable <- renderText({
  fn_informacion_proceso_colte(organigrama, input$cambiar_Subproceso)[[2]]
})

output$ero_descripcion_proceso <- renderText({
  fn_informacion_proceso(organigrama, input$cambiar_Subproceso)[[5]]
})

output$id_macro_casos_ero <- renderText({
  fn_informacion_proceso_colte(organigrama, input$cambiar_Subproceso)[[5]]
})

output$id_proceso_casos_ero <- renderText({
  fn_informacion_proceso_colte(organigrama, input$cambiar_Subproceso)[[7]]
})

output$id_subproceso_casos_ero <- renderText({
  fn_informacion_proceso_colte(organigrama, input$cambiar_Subproceso)[[4]]
})

observeEvent(input$line_1,{
  opciones <- lineas_negocio %>% 
    filter(Lineas_negocio_1 == input$line_1) %>% 
    select(Lineas_negocio_2) %>% 
    unlist() %>% 
    as.vector()
  
  updateSelectInput(session, "line_2", choices = c(opciones,''),selected = '')
})

# CAMBIAR MACROPROCESO PROCESO Y SUBPROCESO
observeEvent(input$cambiar_Macroproceso,{
  selected_macroproceso <- input$cambiar_Macroproceso
  updated_choices <- organigrama %>% 
    filter(Macroproceso == selected_macroproceso )
  
  respuesta = unique(updated_choices$Detalle_Proceso)
  updateSelectInput(session, "cambiar_Proceso", choices = c(respuesta,''),selected = '')
  
})


observeEvent(input$cambiar_Proceso,{
  
  selected_proceso <-input$cambiar_Proceso
  update_choices <- organigrama %>%
    filter(Detalle_Proceso == selected_proceso)
  
  respuesta = unique(update_choices$Subproceso)
  updateSelectInput(session, "cambiar_Subproceso", choices = c(respuesta,''),selected = '')
  
})

observeEvent(input$cambiar_Subproceso, ignoreInit = TRUE,{
  lista_riesgo <- riesgos_colte_poll() %>% 
    filter(riesgos_colte_poll()$Subproceso == input$cambiar_Subproceso) %>% 
    dplyr::left_join(
      controles_colte_poll() %>% dplyr::select(ID_Riesgo_Subproceso, ID_Control),
      by = "ID_Riesgo_Subproceso"
    ) %>%
    dplyr::filter(!is.na(ID_Control), ID_Control != "") %>%
    dplyr::distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)
  
  
  lista_riesgo <- lista_riesgo$ID_Riesgo_Subproceso %>% 
    `names<-`(lista_riesgo$Detalle)
  
  if (length(lista_riesgo) == 0) {
    updateSelectInput(session, "riesgo_casos", choices = "")
  } else {
    updateSelectInput(session, "riesgo_casos", choices = c(lista_riesgo, ''), selected = '')
  }
  
  output$riesgo_casos_escogido = renderText({
    as.character(input$riesgo_casos)
  })
  
})

# observe({
#   Evento_de_riesgo_operacional1 = Evento_de_riesgo_operacional %>%
#     filter(Evento_de_riesgo_operacional_1 %in% input$risk_class_1)
#   
#   EDRO_2_choices=as.character(unique(
#     Evento_de_riesgo_operacional1$Evento_de_riesgo_operacional_2))
#   
#   updateSelectInput(session,"risk_class_2",choices = EDRO_2_choices)
#   
#   observe({
#     Evento_de_riesgo_operacional2 = Evento_de_riesgo_operacional1 %>%
#       filter(Evento_de_riesgo_operacional_2 %in% input$risk_class_2)
#     
#     EDRO_3_choices=as.character(unique(
#       Evento_de_riesgo_operacional2$Evento_de_riesgo_operacional_3))
#     
#     updateSelectInput(session,"risk_class_3",choices = EDRO_3_choices)
#     
#   })
# })

observeEvent(input$riesgo_casos, {
  
  risk_class_riesgo = riesgos_colte %>% 
    filter(riesgos_colte$ID_Riesgo_Subproceso == input$riesgo_casos)
  
  if (length(risk_class_riesgo) == 0){
    output$risk_class_1 = 'Escoja un riesgo'
    output$risk_class_2 = 'Escoja un riesgo'
    output$risk_class_3 = 'Escoja un riesgo'
  } else {
    output$risk_class_1 = renderText(risk_class_riesgo$N1)
    output$risk_class_2 = renderText(risk_class_riesgo$N2)
    output$risk_class_3 = renderText(risk_class_riesgo$N3)
  }

})


observeEvent(input$cambiar_departamento, {
  municipios = catalogo_sacE %>% 
    filter(Nombre.Departamento == input$cambiar_departamento)
  municipios = municipios$Nombre.Municipio
  
  updateSelectInput(session, "cambiar_municipio", choices = c(municipios,''),selected = '')
})


output$persona1 = renderText({ 
  paste("¡Bienvenid@:",persona(), "al Módulo de Eventos de Riesgo Operativo (EROS's)!", sep = " ")
})


# Subir evento ------------------------------------------------------------

# Flag para evitar doble ejecución del callbackR de shinyalert
eros_upload_en_progreso <- reactiveVal(FALSE)

observeEvent(input$eros_upload, ignoreInit = TRUE, {
  shinyjs::disable("eros_upload")
  if (!is.null(input$ero_producto) && input$ero_producto != "" && 
      !is.null(input$ero_descripcion) && input$ero_descripcion != "" && 
      !is.null(input$cambiar_Subproceso) && input$cambiar_Subproceso != "" && 
      !is.null(input$riesgo_casos) && input$riesgo_casos != "" && 
      !is.null(input$ero_tipo_riesgo) && input$ero_tipo_riesgo != "" && 
      !is.null(input$begin_date) && !is.na(input$begin_date) && 
      !is.null(input$finish_date) && !is.na(input$finish_date) && 
      !is.null(input$discovery_date) && !is.na(input$discovery_date) && 
      #!is.null(input$begin_date_time) && !is.na(input$begin_date_time) && 
      #!is.null(input$finish_date_time) && !is.na(input$finish_date_time) && 
      #!is.null(input$discovery_date_time) && !is.na(input$discovery_date_time) && 
      !is.null(input$ero_area) && input$ero_area != "" && 
      !is.null(input$ero_canal) && input$ero_canal != "" && 
      !is.null(input$cambiar_municipio) && input$cambiar_municipio != "" && 
      !is.null(input$cambiar_prioridad) && input$cambiar_prioridad != "" && 
      !is.null(input$line_2) && input$line_2 != "") {
    shinyalert(
      paste0("Esta acción subirá el evento denominado ", fn_nuevo_ero(eros(), input$ero_tipo_riesgo, eros_pendientes()), " a la base de Datos. ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) { # Se ejecutará solo si se confirma la acción

          # Guard: evita doble ejecución del callback
          if (eros_upload_en_progreso()) {
            shinyjs::enable("eros_upload")
            return()
          }
          eros_upload_en_progreso(TRUE)

          risk_class_ = riesgos_colte %>%
            filter(riesgos_colte$ID_Riesgo_Subproceso == input$riesgo_casos)

          RON1 = risk_class_$N1
          RON2 = risk_class_$N2
          RON3 = risk_class_$N3

          ID_subproceso = fn_id_sub(organigrama, input$cambiar_Subproceso)

          # Calcular el ID una sola vez para todo el bloque
          codigo = fn_nuevo_ero(eros(), input$ero_tipo_riesgo, eros_pendientes())

          # Guard a nivel de BD: evita insertar si el ID ya existe
          existe <- dbGetQuery(
            con_pronus_dg,
            glue_sql(
              "SELECT COUNT(*) AS n FROM CasosEros WHERE ID_Caso = {codigo}",
              .con = con_pronus_dg
            )
          )$n

          if (existe > 0) {
            eros_upload_en_progreso(FALSE)
            shinyjs::enable("eros_upload")
            return()
          }

          tabla_casos_pendientes <- data.frame(ID_Caso = codigo,
                                               Tipo = input$ero_tipo_riesgo,
                                               FechaI = input$begin_date,
                                               FechaF = input$finish_date,
                                               FechaD = input$discovery_date,
                                               RON1 = RON1,
                                               RON2 = RON2,
                                               RON3 = RON3,
                                               Linea1 = input$line_1,
                                               Linea2 = input$line_2,
                                               Proceso = ID_subproceso,
                                               Descripcion_Ero = input$ero_descripcion,
                                               Producto = input$ero_producto,
                                               Iteracion = 0,
                                               Departamento = input$cambiar_departamento,
                                               Municipio = input$cambiar_municipio,
                                               Prioridad = input$cambiar_prioridad,
                                               Area = input$ero_area,
                                               Canal = input$ero_canal,
                                               Riesgo = input$riesgo_casos,
                                               GestorCaso = 'NA',
                                               Usuario = persona(),
                                               Estado = 'Reportado',
                                               FechaReportado = Sys.time()
                                               )

          seguimiento_ero <- data.frame(ID_Caso = str_extract(codigo, "(?<=-)[0-9]+(?=-)"),
                                        FechaReportado = Sys.time(),
                                        Estado = 'Reportado',
                                        Seguimiento = paste0("Apertura de Nuevo Caso SARO por ", str_to_title(persona())),
                                        Notificado = NA,
                                        Usuario = str_to_title(persona()),
                                        Tipo_info = "Apertura",
                                        Motivo_cierre = NA
                                        )
          
          print(str(tabla_casos_pendientes))
          
          dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')

          # Logging: Creación de evento de riesgo operativo
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Evento",
              id_referencia = tabla_casos_pendientes$ID_Caso,
              accion = "creación",
              detalle_accion = paste0("Creación de evento de riesgo operativo ", tabla_casos_pendientes$ID_Caso, " - Tipo: ", tabla_casos_pendientes$Tipo),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de creación de evento:", e$message))
          })

          tabla_gestor <- fn_crear_tabla_gestor_eros(eros(),input$ero_tipo_riesgo,'NA',eros_pendientes())

          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')

          eros_upload_en_progreso(FALSE)

          showNotification(
            paste0("Evento ", codigo, " registrado exitosamente."),
            type = "message",
            duration = 5
          )

          updateSelectInput(session, "ero_tipo_riesgo", selected = '')
          updateSelectInput(session, "cambiar_Macroproceso", selected = '')
          updateSelectInput(session, "cambiar_Proceso", selected = '')
          updateSelectInput(session, "cambiar_Subproceso", selected = '')
          updateAirDateInput(session, "begin_date", value = '')
          updateAirDateInput(session, "finish_date", value = '')
          updateAirDateInput(session, "discovery_date", value = '')
          updateSelectInput(session, "riesgo_casos", selected = '')
          updateSelectInput(session, "line_1", selected = '')
          updateSelectInput(session, "line_2", selected = '')
          updateSelectInput(session, "cambiar_departamento", selected = '')
          updateSelectInput(session, "cambiar_municipio", selected = '')
          updateSelectInput(session, "cambiar_prioridad", selected = '')
          updateTextAreaInput(session, "ero_descripcion", value = '')
          updateSelectInput(session, "ero_producto", selected = '')
          updateSelectInput(session, "ero_area", selected = '')
          updateSelectInput(session, "ero_canal", selected = '')
        }
        shinyjs::enable("eros_upload")
        
        correo_director <- organigramaSARO %>% 
          filter(DIRECTOR == 1) %>% 
          pull(CORREO) %>% 
          trimws()
        
        correo_radicador <- organigramaCOLTE %>% 
          mutate(NOMBRE = toupper(NOMBRE)) %>% 
          filter(NOMBRE == toupper(persona())) %>% 
          pull(CORREO) %>% 
          trimws()
        
        # email <- envelope() %>%
        #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
        #   #to("nikolas.santacruz@pronus.co") %>%
        #   #cc("hugo.sabogal@pronus.co") %>%
        #   to(correo_director) %>%
        #   cc(correo_radicador) %>%
        #   subject("Creación Evento ERO") %>%
        #   text(paste0(
        #     "Buen día.\n\n",
        #     "Se confirma la creación del evento ", tabla_casos_pendientes$ID_Caso,
        #     " y está listo para su delegación y gestión, la descripción del evento es el siguiente:\n", tabla_casos_pendientes$Descripcion_Ero, "\n\n",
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
    )}
  
  else {
    shinyjs::enable("eros_upload")
    if (nchar(input$ero_descripcion) > 5000) {
      shinyalert(
        paste0("La descripción excede el numero de caracteres. Limite 5000, actual ", nchar(input$risk_descripcion)),
        type='warning')
    }
    else {
      shinyalert(
        "Hay información Incompleta. Por Favor verifique los Campos Obligatorios. ",
        type='warning')
    }
  }
})

observeEvent(input$ReinCampoEROS, ignoreInit = T, {

  updateSelectInput(session, "ero_tipo_riesgo", selected = '')
  updateSelectInput(session, "cambiar_Macroproceso", selected = '')
  updateSelectInput(session, "cambiar_Proceso", selected = '')
  updateSelectInput(session, "cambiar_Subproceso", selected = '')
  updateAirDateInput(session, "begin_date", value = '')
  updateAirDateInput(session, "finish_date", value = '')
  updateAirDateInput(session, "discovery_date", value = '')
  updateSelectInput(session, "riesgo_casos", selected = '')
  updateSelectInput(session, "line_1", selected = '')
  updateSelectInput(session, "line_2", selected = '')
  updateSelectInput(session, "cambiar_departamento", selected = '')
  updateSelectInput(session, "cambiar_municipio", selected = '')
  updateSelectInput(session, "cambiar_prioridad", selected = '')
  updateTextAreaInput(session, "ero_descripcion", value = '')
  updateSelectInput(session, "ero_producto", selected = '')
  updateSelectInput(session, "ero_area", selected = '')
  updateSelectInput(session, "ero_canal", selected = '')
  
})



# Fechas ------------------------------------------------------------------

observeEvent(input$begin_date, {
  
  # --- Validación de fecha y hora ---
  fecha_sel <- as.POSIXct(input$begin_date, tz = "America/Bogota")
  ahora <- Sys.time()
  
  if (fecha_sel > ahora) {
    showModal(modalDialog(
      title = "Fecha inválida",
      paste0(
        "La fecha seleccionada (", format(fecha_sel, "%Y-%m-%d %H:%M:%S"),
        ") no puede ser mayor al momento actual (",
        format(ahora, "%Y-%m-%d %H:%M:%S"), ")."
      ),
      easyClose = TRUE
    ))
    
    # Reinicia el valor del input a la hora actual
    updateAirDateInput(
      session,
      "begin_date",
      value = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    return() # Evita ejecutar el resto si la fecha es inválida
  }
  # ---------------------------------
  
  print(input$begin_date)
  
  # Restablecer las otras fechas dependientes
  updateAirDateInput(session, "finish_date", value = "")
  updateAirDateInput(session, "discovery_date", value = "")
  
  updateAirDateInput(
    session,
    "finish_date",
    options = list(minDate = input$begin_date)
  )
  updateAirDateInput(
    session,
    "discovery_date",
    options = list(
      minDate = input$begin_date,
      maxDate = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
  )
})

observeEvent(input$discovery_date, {
  req(input$discovery_date)
  
  fecha_sel <- as.POSIXct(input$begin_date, tz = "America/Bogota")
  ahora <- Sys.time()
  
  if (fecha_sel > ahora) {
    showModal(modalDialog(
      title = "Fecha inválida",
      paste0(
        "La fecha seleccionada (", format(fecha_sel, "%Y-%m-%d %H:%M:%S"),
        ") no puede ser mayor al momento actual (",
        format(ahora, "%Y-%m-%d %H:%M:%S"), ")."
      ),
      easyClose = TRUE
    ))
    
    # Reinicia el valor del input a la hora actual
    updateAirDateInput(
      session,
      "discovery_date",
      value = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    return() # Evita ejecutar el resto si la fecha es inválida
  }
})

