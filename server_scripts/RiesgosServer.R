

output$r_escalas <- renderUI({
  img(src = "aplicacion/www/tabla_escalas.png")
})
  
list.files("aplicacion/www/tabla_escalas.png")

output$r_impacto <- renderText({
  
  if (is.na(as.character(round(as.numeric(input$impacto), 2))) | is.na(as.character(round(as.numeric(input$probabilidad), 2)))){
    ''
  } else {
    round(as.numeric(input$impacto), 2) * round(as.numeric(input$probabilidad), 2)
  }

})

output$r_nivel <- renderUI({
  
  tryCatch({
    severidad = calculo_severidad(input$probabilidad, input$impacto)
    r_nivel = severidad[1]
    color = severidad[2]
    
    tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
    tag
  }, error = function(e) {
    return('')
  })

})

output$r_responsable_proceso <- renderText({
  responsable_proceso(organigrama, input$r_proceso_a_asociar)[[1]]
})

output$correo_responsable <- renderText({
  responsable_proceso(organigrama, input$r_proceso_a_asociar)[[2]]
})

output$nombre_proceso <- renderText({
  responsable_proceso(organigrama, input$r_proceso_a_asociar)[[4]]
})

output$r_descripcion_proceso <- renderText({
  responsable_proceso(organigrama, input$r_proceso_a_asociar)[[3]]
})

output$persona4 = renderText({ 
  paste("¡Bienvenid@:",persona(), "al Módulo de Riesgos!", sep = " ")
})

# Subir el riesgo ---------------------------------------------------------


observeEvent(input$riesgos_upload, ignoreInit = TRUE, {
  shinyjs::disable("riesgos_upload")

  if (!(is.na(input$probabilidad)) && !(is.na(input$impacto)) &&
      input$risk_descripcion != "" && input$riesgo_cambiar_riesgo_operacional1 != "" && 
      input$riesgo_cambiar_riesgo_operacional2 != "" && input$riesgo_cambiar_riesgo_operacional3 != "" &&
      input$tipo_riesgo != "" && input$riesgo_materializado != "" && 
      input$macro_proceso_asociado != "" && input$proceso_asociado != "" && 
      input$subproceso_asociado != "" && input$responsable_r_colte != "" && 
      nchar(input$risk_descripcion) <= 5000 && length(respuestas$listas) > 0)  {
    shinyalert(size = "s",
      paste0("Esta acción subirá el caso de la creación preliminar del riesgo: ", fn_nuevo_id_riesgo(riesgos_colte, casos_pendientes()),
             ' para el proceso: ', fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[4]][1]),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          
          
          listas <- sapply(respuestas$listas, function(x) x())
          textos <- sapply(respuestas$textos, function(x) x())
          
          # Filtra valores no vacíos y crea columnas separadas de listas y textos
          BaseAgentes <- data.frame(
            AgenteGeneradorLista = listas,
            AgenteGeneradorDesc = textos,
            stringsAsFactors = FALSE
          ) %>%
            filter(AgenteGeneradorLista != '' & AgenteGeneradorDesc != '')  # Filtra filas vacías
          
          
          tabla_casos_pendientes <- data.frame(ID_Caso = fn_crear_caso(riesgos_colte, input$subproceso_asociado, casos_pendientes()),
                                               ID_Riesgo = fn_nuevo_id_riesgo(riesgos_colte, casos_pendientes()),
                                               Materializado = input$riesgo_materializado,
                                               Proceso = fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[4]][1], 
                                               Subproceso = input$subproceso_asociado,
                                               Detalle = input$risk_descripcion,
                                               Responsable = input$responsable_r_colte,
                                               N1 = input$riesgo_cambiar_riesgo_operacional1,
                                               N2 = input$riesgo_cambiar_riesgo_operacional2,
                                               N3 = input$riesgo_cambiar_riesgo_operacional3,
                                               Tipo_Impacto = paste(input$tipo_impacto, collapse = ','),
                                               Generador = paste(BaseAgentes$AgenteGeneradorDesc, collapse = ','), #paste(BaseAgentes$AgenteGeneradorDesc, collapse = ','),
                                               Prob_Ocurrencia = as.numeric(input$probabilidad),
                                               Impacto = as.numeric(input$impacto),
                                               Riesgo_Inherente = as.numeric(as.numeric(input$probabilidad)*as.numeric(input$impacto)), 
                                               Severidad = calculo_severidad(input$probabilidad, input$impacto)[1],
                                               Tratamiento = determinar_tratamiento(as.numeric(input$probabilidad), as.numeric(input$impacto)),
                                               ID_Control = NA,
                                               Controln = NA,
                                               Detalle_Control = NA,
                                               Clase_Control = NA, 
                                               Tipo_Control = NA,
                                               Doc_Control = NA,
                                               Resp_Control = NA,
                                               Complejidad_Control = NA,
                                               Autoev_Control = NA,
                                               Evidencia_Aplicacion = NA,
                                               ID_Riesgo_Subproceso = NA,
                                               Mitigacion_Ocurrencia = NA,
                                               Mitigacion_Impacto = NA,
                                               Iteracion = 0,
                                               TipoAgente = paste(BaseAgentes$AgenteGeneradorLista, collapse = ','), #paste(BaseAgentes$AgenteGeneradorLista, collapse = ','),
                                               RelacionadoCon = paste(input$relacionado_con_riesgo, collapse = ','))


          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')

          # Logging: Creación de riesgo
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Riesgo",
              id_referencia = tabla_casos_pendientes$ID_Riesgo,
              accion = "creación",
              detalle_accion = paste0("Creación de riesgo preliminar ", tabla_casos_pendientes$ID_Riesgo, " para el subproceso ", input$subproceso_asociado, " - Caso: ", tabla_casos_pendientes$ID_Caso),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de creación de riesgo:", e$message))
          })

          tabla_gestor <- crear_tabla_gestor_nuevo(persona(),input$subproceso_asociado, riesgos_colte, casos_pendientes(), input$responsable_r_colte, organigramaCOLTE)
          
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')

          updateSelectInput(session, "tipo_riesgo", selected = '')
          updateSelectInput(session, "riesgo_materializado", selected = '')
          updateSelectInput(session, "macro_proceso_asociado", selected = '')
          updateSelectInput(session, "proceso_asociado", selected = '')
          updateSelectInput(session, "subproceso_asociado", selected = '')
          updateSelectInput(session, "relacionado_con_riesgo", selected = '')
          updateTextAreaInput(session, "risk_descripcion", value = '')
          updateSelectInput(session, "riesgo_cambiar_riesgo_operacional1",choices = c('', EDRO_1_choices), selected = NULL)
          updateSelectInput(session, "riesgo_cambiar_riesgo_operacional2", choices = c('', EDRO_2_choices),selected = NULL)
          updateSelectInput(session, "riesgo_cambiar_riesgo_operacional3", choices = c('', EDRO_3_choices),selected = NULL)
          updateSelectInput(session, "tipo_impacto", choices = c('',"Pérdida de capital humano","Demandas y costos legales","Disminución directa de activos financieros",
                                                                 "Ingresos dejados de percibir","Pérdida de mercado","Multas y sanciones","Pérdida o daños de activos físicos",
                                                                 "Reprocesos","Pérdida reputacional","Sobrecostos","Afectación a la confidencialidad de la información",
                                                                 "Afectación a la integridad de la información","Afectación a la disponibilidad de la información"),
                            selected = '')
          updateSelectInput(session, "responsable_r_colte", selected = '')
          updateNumericInput(session, "probabilidad", value = '')
          updateNumericInput(session, "impacto", value = '')
          
          
          # Reinicia el contador y las listas reactivas
          selector_count(0)
          respuestas$listas <- list()
          respuestas$textos <- list()
          
          # Reinicia el contenido de dynamic_selectors para que solo se vea el botón inicial
          #output$dynamic_selectors <- renderUI({ NULL })
          
        }
        shinyjs::enable("riesgos_upload")
        
        
        ## Correo --------------------------------------------------------------
        
        
        lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
        
        correo1 = lista_correos$correo1
        correo2 = lista_correos$correo2
        correo_director = lista_correos$director
        
         email <- envelope() %>%
           from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
           to("juan.guzman@pronus.co") %>%
           # to(correo1, correo2, correo_director) %>%
           subject(paste0("Creación riesgo ", tabla_casos_pendientes$ID_Caso)) %>%
           text(paste0(
             "Buen día.\n\n",
             "Se confirma la creación del riesgo ", tabla_casos_pendientes$ID_Caso,
             " la descripción del caso es el siguiente:\n", tabla_casos_pendientes$Detalle, "\n",
             "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
             " atributos y proceder a aprobarlo o emitir sus observaciones al correo",
             " CoordinacionEquipoSARO@coltefinanciera.co.\n\n",
             "Cordialmente,\nRCP Pronus"
           ))
        
         smtp <- emayili::server(
           host = "pro.turbo-smtp.com",
           port = 465,
           username = "norman.ocampo@clusteritc.co",
           password = "Ncmgms0574**"
         )
         smtp(email, verbose = F)
      }
    )
  } else {
    shinyjs::enable("riesgos_upload")
    if (nchar(input$risk_descripcion) > 5000) {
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


observeEvent(input$ReinCampo, ignoreInit = T, {
  
  updateSelectInput(session, "tipo_riesgo", selected = '')
  updateSelectInput(session, "riesgo_materializado", selected = '')
  updateSelectInput(session, "macro_proceso_asociado", selected = '')
  updateSelectInput(session, "proceso_asociado", selected = '')
  updateSelectInput(session, "subproceso_asociado", selected = '')
  updateTextAreaInput(session, "risk_descripcion", value = '')
  updateSelectInput(session, "relacionado_con_riesgo", selected = '')
  updateSelectInput(session, "riesgo_cambiar_riesgo_operacional1",choices = c('', EDRO_1_choices), selected = NULL)
  updateSelectInput(session, "riesgo_cambiar_riesgo_operacional2", choices = c('', EDRO_2_choices),selected = NULL)
  updateSelectInput(session, "riesgo_cambiar_riesgo_operacional3", choices = c('', EDRO_3_choices),selected = NULL)
  updateSelectInput(session, "tipo_impacto", choices = c('',"Pérdida de capital humano","Demandas y costos legales","Disminución directa de activos financieros",
                                                         "Ingresos dejados de percibir","Pérdida de mercado","Multas y sanciones","Pérdida o daños de activos físicos",
                                                         "Reprocesos","Pérdida reputacional","Sobrecostos","Afectación a la confidencialidad de la información",
                                                         "Afectación a la integridad de la información","Afectación a la disponibilidad de la información"),
                    selected = '')
  updateSelectInput(session, "responsable_r_colte", selected = '')
  updateNumericInput(session, "probabilidad", value = '')
  updateNumericInput(session, "impacto", value = '')
  
  # Reinicia el contador y las listas reactivas
  selector_count(0)
  respuestas$listas <- list()
  respuestas$textos <- list()
  
  # Reinicia el contenido de dynamic_selectors para que solo se vea el botón inicial
  #output$dynamic_selectors <- renderUI({ NULL })
  
})

#Validado y usado.
observeEvent(input$probabilidad, ignoreInit = TRUE,{
  if(!is.na(input$probabilidad)) {
    if(input$probabilidad > 5) {
      updateNumericInput(session, "probabilidad", value = 5)
    } 
    else if (input$probabilidad < 1) {
      updateNumericInput(session, "probabilidad", value = 1)
    }
  } 
  else {
    updateNumericInput(session, "probabilidad", value = '')
  }
})


#Validado y usado.
observeEvent(input$impacto, ignoreInit = TRUE,{
  if(!is.na(input$impacto)) {
    if(input$impacto > 5) {
      updateNumericInput(session, "impacto", value = 5)
    } 
    else if (input$impacto < 1){
      updateNumericInput(session, "impacto", value = 1)
    }
  } 
  else {
    updateNumericInput(session, "impacto", value = '')
  }
})


#Validado y usado.
output$alaga_nombre_proceso <- renderText({
  fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[4]][1]
})

output$MacroProceso <- renderText({
  
  if (input$macro_proceso_asociado == ''){
    "Seleccione un Macroproceso"
  }
  else{
    fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[5]][1]
  }
  
  
})

output$Proceso <- renderText({
  
  if (input$macro_proceso_asociado == ''){
    "Seleccione un Proceso"
  }
  else{
    fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[7]][1]
  }
  

})

output$Subproceso <- renderText({
  
  if (input$macro_proceso_asociado == ''){
    "Seleccione un Subproceso"
  }
  else{
    fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[4]][1]
  }

})


#Validado y usado.
output$alaga_nombre_responsable <- renderText({
  
  if (input$responsable_r_colte == ''){
    "Seleccione un responsable"
  }
  else{
  input$responsable_r_colte
  }
})

output$nombre_responsable_riesgo <- renderText({
  if (input$responsable_r_colte == ''){
    "Seleccione un responsable"
  }
  else{
    organigramaCOLTE %>% filter(CARGO == input$responsable_r_colte) %>% pull(NOMBRE)
  }
})

#Validado y usado.
# output$alaga_nombre_cargo <- renderText({
#   
#   if (input$responsable_r_colte == ''){
#     "Seleccione un responsable"
#   }
#   else{
#     input$responsable_r_colte
#   }
#   
# })

#Validado y usado.
output$alaga_desripcion_proceso <- renderText({
  fn_informacion_proceso_colte(organigrama, input$subproceso_asociado)[[5]][1]
})

output$tratamiento_riesgo <- renderText({
  tryCatch({
    determinar_tratamiento(as.numeric(input$probabilidad), as.numeric(input$impacto))
  }, error = function(e) {
    return('')
  })
})


#Validado y usado.

observeEvent(input$macro_proceso_asociado,{
  selected_macroproceso <- input$macro_proceso_asociado
  updated_choices <- organigrama %>% 
    filter(Macroproceso == selected_macroproceso )
  
  respuesta = unique(updated_choices$Detalle_Proceso)
  updateSelectInput(session, "proceso_asociado", choices = c(respuesta,''),selected = '')
  
})


observeEvent(input$proceso_asociado,{
  
  selected_proceso <-input$proceso_asociado
  update_choices <- organigrama %>%
    filter(Detalle_Proceso == selected_proceso)
  
  respuesta = unique(update_choices$Subproceso)
  updateSelectInput(session, "subproceso_asociado", choices = c(respuesta,''),selected = '')
  
})


observeEvent(input$riesgo_cambiar_riesgo_operacional1,{
  
  Evento_de_riesgo_operacional1 = Evento_de_riesgo_operacional %>%
    filter(Evento_de_riesgo_operacional_1 %in% input$riesgo_cambiar_riesgo_operacional1)
  
  EDRO_2_choices = as.character(unique(
    Evento_de_riesgo_operacional1$Evento_de_riesgo_operacional_2))
  
  updateSelectInput(session,"riesgo_cambiar_riesgo_operacional2",choices = c(EDRO_2_choices,''),selected = '')
  
})

observeEvent(input$riesgo_cambiar_riesgo_operacional2,{
  Evento_de_riesgo_operacional2 = Evento_de_riesgo_operacional %>%
    filter(Evento_de_riesgo_operacional_2 %in% input$riesgo_cambiar_riesgo_operacional2,
           Evento_de_riesgo_operacional_1 %in% input$riesgo_cambiar_riesgo_operacional1)
  
  EDRO_3_choices=as.character(unique(
    Evento_de_riesgo_operacional2$Evento_de_riesgo_operacional_3))
  
  updateSelectInput(session,"riesgo_cambiar_riesgo_operacional3",choices = c(EDRO_3_choices,''),selected = '')
})


# Agentes Generadores -----------------------------------------------------

`%||%` <- function(a, b) if (!is.null(a)) a else b

# Contador para rastrear cuántos selectores se han añadido
selector_count <- reactiveVal(0)
respuestas <- reactiveValues(listas = list(), textos = list())

output$dynamic_selectors <- renderUI({
  count <- selector_count()
  if (count == 0) return(NULL)

  lapply(1:count, function(i) {
    fluidRow(
      column(6, selectInput(paste0("agente_generador_list_gest", i), 
                            label = 'Agente Generador', 
                            choices = c('', 'Recurso Humano', 'Tecnología', 'Procesos', 'Infraestructura', 'Eventos Externos'),
                                        # 'Persona Maliciosa', 'Cliente', 'Producto', 'Canal', 'Jurisdicción'),
                            selected = input[[paste0("agente_generador_list_gest", i)]] %||% '',
                            selectize = FALSE)),
      column(6, textAreaInput(paste0("agente_generador_gest", i), 
                              'Descripción de la causa', value = input[[paste0("agente_generador_gest", i)]] %||% '',
                              width = '100%', rows = 2))
    )
  })
})



observeEvent(input$add_agente_btn, {
  new_count <- selector_count() + 1
  selector_count(new_count)

  respuestas$listas[[new_count]] <- reactive(input[[paste0("agente_generador_list_gest", new_count)]])
  respuestas$textos[[new_count]] <- reactive(input[[paste0("agente_generador_gest", new_count)]])
})

# Validación para evitar comas en Descripción de la causa
observe({
  count <- selector_count()
  if (count > 0) {
    lapply(1:count, function(i) {
      input_id <- paste0("agente_generador_gest", i)
      observeEvent(input[[input_id]], {
        if (!is.null(input[[input_id]]) && grepl(",", input[[input_id]])) {
          texto_limpio <- gsub(",", "", input[[input_id]])
          updateTextAreaInput(session, input_id, value = texto_limpio)
          shinyalert(
            "El caracter coma (,) no está permitido en este campo. Se ha eliminado automáticamente.",
            type = 'warning',
            size = "s"
          )
        }
      }, ignoreInit = TRUE)
    })
  }
})



# Asociar RIESGO .--------------------------------------------------------------


# Actualizar info asociar riesgo ------------------------------------------


observeEvent(input$full_page,{
  
  riesgos_colte <- riesgos_colte_poll() %>% 
    mutate(ID_Riesgo = gsub("R", "", ID_Riesgo))
  updateSelectInput(session, "riesgo_proceso_asociar", choices = c('',sort(as.numeric(unique(riesgos_colte$ID_Riesgo)), decreasing = TRUE)), selected = '')
  
  updateSelectInput(session, "riesgo_asociar_macroproceso", choices = c('',unique(organigrama_poll()$Macroproceso)), selected = '')
})


observeEvent(input$riesgo_asociar_macroproceso,{
  selected_macroproceso <- input$riesgo_asociar_macroproceso
  updated_choices <- organigrama_poll() %>% 
    filter(Macroproceso == selected_macroproceso )
  
  respuesta = unique(updated_choices$Detalle_Proceso)
  updateSelectInput(session, "riesgo_asociar_proceso", choices = c(respuesta,''),selected = '')
  
})


observeEvent(input$riesgo_asociar_proceso,{
  
  selected_proceso <-input$riesgo_asociar_proceso
  update_choices <- organigrama_poll() %>%
    filter(Detalle_Proceso == selected_proceso)
  
  respuesta = unique(update_choices$Subproceso)
  updateSelectInput(session, "riesgo_asociar_subproceso", choices = c(respuesta,''),selected = '')
  
})


# Información del caso ----------------------------------------------------

observeEvent(input$riesgo_proceso_asociar, {
  
  # Si el input está vacío, asigna un mensaje por defecto a todos los outputs
  if (input$riesgo_proceso_asociar == "") {
    mensaje_default <- "Seleccione un riesgo"
    output$descripción_riesgo_asociar <- renderText({ mensaje_default })
    output$ron1_riesgo_asociar       <- renderText({ mensaje_default })
    output$ron2_riesgo_asociar       <- renderText({ mensaje_default })
    output$ron3_riesgo_asociar       <- renderText({ mensaje_default })
    output$tipo_impacto_asociar      <- renderText({ mensaje_default })
    output$relacionado_con_asociar   <- renderText({ mensaje_default })
    output$riesgo_inherente_asociar  <- renderText({ mensaje_default })
    output$tratamiento_asociar       <- renderText({ mensaje_default })
    output$severidad_asociar         <- renderText({ mensaje_default })
    output$prob_ocurrencia_asociar   <- renderText({ mensaje_default })
    output$imp_asociar               <- renderText({ mensaje_default })
  } else {
    # Se obtiene la información solo si se seleccionó un riesgo
    informacion_casos <- fn_informacion_caso_completo(input$riesgo_proceso_asociar, riesgos_colte_poll())
    
    # Vector de nombres de columnas y outputs correspondientes
    campos  <- c("descripcion_r", "n1", "n2", "n3", "tipo_impacto", 
                 "relacionado_con", "riesgoi", "tratamiento", "nivel", "prob", "imp")
    nombres <- c("descripción_riesgo_asociar", "ron1_riesgo_asociar", "ron2_riesgo_asociar", 
                 "ron3_riesgo_asociar", "tipo_impacto_asociar", "relacionado_con_asociar", 
                 "riesgo_inherente_asociar", "tratamiento_asociar", "severidad_asociar", 
                 "prob_ocurrencia_asociar", "imp_asociar")
    
    output$descripción_riesgo_asociar <- renderText({
      informacion_casos[['descripcion_r']]
    })
    output$ron1_riesgo_asociar <- renderText({
      informacion_casos[['n1']]
    })
    output$ron2_riesgo_asociar <- renderText({
      informacion_casos[['n2']]
    })
    output$ron3_riesgo_asociar <- renderText({
      informacion_casos[['n3']]
    })
    output$tipo_impacto_asociar <- renderText({
      informacion_casos[['tipo_impacto']]
    })
    output$relacionado_con_asociar <- renderText({
      informacion_casos[['relacionado_con']]
    })
    output$riesgo_inherente_asociar <- renderText({
      informacion_casos[['riesgoi']]
    })
    output$tratamiento_asociar <- renderText({
      informacion_casos[['tratamiento']]
    })
    output$severidad_asociar <- renderText({
      informacion_casos[['nivel']]
    })
    output$prob_ocurrencia_asociar <- renderText({
      informacion_casos[['prob']]
    })
    output$imp_asociar <- renderText({
      informacion_casos[['imp']]
    })
  }
})



# Mostrar subproceso asociar -------------------------------------------------------

output$id_macroproceso_asociar_riesgo = renderText({
  if (input$riesgo_asociar_macroproceso == '') {
    "Seleccione un Macroproceso"
  }
  else {
    macro = organigrama %>% filter(Macroproceso == input$riesgo_asociar_macroproceso) %>% pull(ID_Macroproceso)
    unique(macro)
  }
})
output$id_proceso_asociar_riesgo = renderText({
  if (input$riesgo_asociar_proceso == '') {
    "Seleccione un Proceso"
  }
  else {
    pro = organigrama %>% filter(Detalle_Proceso == input$riesgo_asociar_proceso) %>% pull(ID_Proceso)
    unique(pro)
  }
})
output$id_subproceso_asociar_riesgo = renderText({
  if (input$riesgo_asociar_subproceso == '') {
    "Seleccione un Subproceso"
  }
  else {
    sub = organigrama %>% filter(Subproceso == input$riesgo_asociar_subproceso) %>% pull(ID_Subproceso)
    unique(sub)
  }
})



observeEvent(input$ReinCamporiesgoAsociar, ignoreInit = T, {
  
  updateSelectInput(session, "riesgo_proceso_asociar", selected = '')
  updateSelectInput(session, "riesgo_asociar_materializado", selected = '')
  updateSelectInput(session, "riesgo_asociar_macroproceso", selected = '')
  updateSelectInput(session, "riesgo_asociar_proceso", selected = '')
  updateSelectInput(session, "riesgo_asociar_subproceso", selected = '')
  updateSelectInput(session, "responsable_r_colte_riesgo_asociar", selected = '')
})

# Subir riesgo asociar ----------------------------------------------------


observeEvent(input$riesgos_upload_asociar, ignoreInit = TRUE, {
  informacion_casos <- fn_informacion_caso_completo(input$riesgo_proceso_asociar, riesgos_colte_poll())
  
  macro = organigrama %>% filter(Macroproceso == input$riesgo_asociar_macroproceso) %>% pull(ID_Macroproceso)
  pro = organigrama %>% filter(Detalle_Proceso == input$riesgo_asociar_proceso) %>% pull(ID_Proceso)
  sub = organigrama %>% filter(Subproceso == input$riesgo_asociar_subproceso) %>% pull(ID_Subproceso)
  creacion = riesgos_colte_poll() %>% filter(ID_Riesgo == input$riesgo_proceso_asociar) %>% 
    summarise(fecha_creacion = min(fecha_creacion, na.rm = TRUE)) %>%
    pull(fecha_creacion)
  
  shinyjs::disable("riesgos_upload_asociar")
  
  if (input$riesgo_proceso_asociar != "" && input$riesgo_asociar_materializado != "" && 
      input$riesgo_asociar_subproceso != "" && input$responsable_r_colte_riesgo_asociar != "")  {
    shinyalert(size = "s",
               paste0("Esta acción subirá la asociación del riesgo ", input$riesgo_proceso_asociar,
                      ' al subproceso: ', unique(sub)),
               type='info',
               showCancelButton = TRUE,
               cancelButtonText = "Cancelar",
               confirmButtonText = "Envíar",
               confirmButtonCol = "#FE4902",
               closeOnClickOutside = TRUE,
               callbackR = function(x) {
                 if (x == TRUE) {
                   
                   nuevo_riesgo <- data.frame(ID_Riesgo_Subproceso = paste0("R", input$riesgo_proceso_asociar, "-", unique(sub)),
                                              ID_Riesgo = as.numeric(input$riesgo_proceso_asociar),
                                              Materializado = input$riesgo_asociar_materializado,
                                              ID_Macroproceso = unique(macro),
                                              Macroproceso = input$riesgo_asociar_macroproceso,
                                              ID_Proceso = unique(pro),
                                              Detalle_Proceso = input$riesgo_asociar_proceso,
                                              ID_Subproceso = unique(sub),
                                              Subproceso = input$riesgo_asociar_subproceso,
                                              Detalle = unique(as.character(informacion_casos[['descripcion_r']])),
                                              N1 = unique(as.character(informacion_casos[['n1']])),
                                              N2 = unique(as.character(informacion_casos[['n2']])),
                                              N3 = unique(as.character(informacion_casos[['n3']])),
                                              Tipo_Impacto = unique(as.character(informacion_casos[['tipo_impacto']])),
                                              Generador = unique(as.character(informacion_casos[['generador']])),
                                              Prob_Ocurrencia = unique(as.numeric(informacion_casos[['prob']])),
                                              Impacto = unique(as.numeric(informacion_casos[['imp']])),
                                              Riesgo_Inherente = unique(as.character(informacion_casos[['riesgoi']])),
                                              Severidad = unique(as.character(informacion_casos[['nivel']])),
                                              Tratamiento = unique(as.character(informacion_casos[['tratamiento']])),
                                              RelacionadoCon = unique(as.character(informacion_casos[['relacionado_con']])), 
                                              Responsable_riesgo = input$responsable_r_colte_riesgo_asociar,
                                              fecha_creacion = creacion,
                                              fecha_modificacion = as.POSIXct(Sys.time(), format = "%Y-%m-%d %H:%M:%S")
                                              )
                   
                   print(str(nuevo_riesgo))
                   
                   dbWriteTable(con_pronus_dg, 'Riesgos1', nuevo_riesgo, append = TRUE, encoding = 'latin1')

                   # Logging: Asociación de riesgo a subproceso
                   tryCatch({
                     log_action(
                       conn = con_pronus_dg,
                       caso = "Riesgo",
                       id_referencia = paste0("R", input$riesgo_proceso_asociar),
                       accion = "asociación",
                       detalle_accion = paste0("Asociación del riesgo R", input$riesgo_proceso_asociar, " al subproceso ", input$riesgo_asociar_subproceso, " (", nuevo_riesgo$ID_Riesgo_Subproceso, ")"),
                       usuario = auth_output()$correo,
                       usuario_nombre = persona()
                     )
                   }, error = function(e) {
                     warning(paste("Error al registrar log de asociación:", e$message))
                   })

                   updateSelectInput(session, "riesgo_proceso_asociar", selected = '')
                   updateSelectInput(session, "riesgo_asociar_materializado", selected = '')
                   updateSelectInput(session, "riesgo_asociar_macroproceso", selected = '')
                   updateSelectInput(session, "riesgo_asociar_proceso", selected = '')
                   updateSelectInput(session, "riesgo_asociar_subproceso", selected = '')
                   updateSelectInput(session, "responsable_r_colte_riesgo_asociar", selected = '')
                   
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
                   #   to(correo_director, correo_radicador) %>%
                   #   subject(paste0("Asociación de Riesgo a Subproceso")) %>%
                   #   text(paste0(
                   #     "Buen día.\n\n",
                   #     "Se confirma la correcta asociación del riesgo ", input$riesgo_proceso_asociar,
                   #     " al subproceso ", unique(sub), ".\n\n",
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
                 shinyjs::enable("riesgos_upload_asociar")
               }
    )
  } else {
    shinyjs::enable("riesgos_upload_asociar")
      shinyalert(
        "Hay información Incompleta. Por Favor verifique los Campos Obligatorios. ",
        type='warning')
  }
})



# Activar Riesgos -------------------------------------------------------


observeEvent(input$riesgo_general_subproceso, {
  if (input$riesgo_general_subproceso == 'General') {
    shinyjs::show(id = 'activacion_riesgo_general')
    shinyjs::hide(id = 'activacion_riesgo_subproceso')
  }
  else {
    shinyjs::hide(id = 'activacion_riesgo_general')
    shinyjs::show(id = 'activacion_riesgo_subproceso')
  }
})

observe({
  updateSelectInput(
    session,
    "activar_riesgo_select",
    choices = c(unique(riesgos_inactivos_colte_poll()$ID_Riesgo_Subproceso), ''),
    selected = ''
  )
  
  updateSelectInput(
    session,
    "activar_riesgo_select_general",
    choices = c(unique(riesgos_inactivos_colte_poll()$ID_Riesgo), ''),
    selected = ''
  )
})


observeEvent(input$activar_riesgo_boton, {
  shinyjs::disable("activar_riesgo_boton")
  # riesgos_inactivos_colte_poll = dbReadTable(con_pronus_dg, "RiesgosInactivos")
  # controles_inactivos_colte_poll = dbReadTable(con_pronus_dg, "ControlesInactivos")

## Por subproceso ----------------------------------------------------------

  
  if (
      input$riesgo_general_subproceso == 'Por subproceso') {
    shinyalert(size = "s",
               text = HTML(
                 paste0(
                   "Esta acción activará el riesgo ", input$activar_riesgo_select, 
                   ".<br><br><strong>Recuerde asociar un control al riesgo activado.</strong>"
                 )
               ),
               type='info',
               html = TRUE,
               showCancelButton = TRUE,
               cancelButtonText = "Cancelar",
               confirmButtonText = "Envíar",
               confirmButtonCol = "#FE4902",
               closeOnClickOutside = TRUE,
               callbackR = function(x) {
                 if (x == TRUE) {
                   
                   riesgo = riesgos_inactivos_colte_poll() %>% 
                     filter(ID_Riesgo_Subproceso == input$activar_riesgo_select) %>% 
                     mutate(ID_Subproceso = sub("^[^-]+-", "", ID_Riesgo_Subproceso)) %>% 
                     left_join(organigrama, by = 'ID_Subproceso') %>% 
                     mutate(fecha_modificacion = Sys.time()) %>% 
                     rename(fecha_creacion = Fecha_creacion) %>% 
                     select(ID_Riesgo_Subproceso, ID_Riesgo, Materializado, ID_Macroproceso,
                            Macroproceso, ID_Proceso, Detalle_Proceso, ID_Subproceso,
                            Subproceso, Detalle, N1, N2, N3, Tipo_Impacto, Generador,
                            Prob_Ocurrencia, Impacto, Riesgo_Inherente, Severidad, Tratamiento,
                            RelacionadoCon, Responsable_riesgo, fecha_creacion, fecha_modificacion)
                   
                   control = controles_inactivos_colte_poll() %>% 
                     filter(ID_Riesgo_Subproceso %in% riesgo$ID_Riesgo_Subproceso) %>% 
                     mutate(fecha_modificacion = Sys.time()) %>% 
                     rename(fecha_creacion = Fecha_creacion,
                            Controln = Nombre_Control) %>% 
                     select(ID_Control, Controln, Detalle_Control, Clase_Control, Tipo_Control, Doc_Control,
                            Resp_Control, Complejidad_Control, Autoev_Control, Evidencia_Aplicacion,
                            ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto,
                            Responsable_control, fecha_creacion, fecha_modificacion)
                   
                   dbWriteTable(con_pronus_dg, 'Riesgos1', riesgo, append = TRUE, encoding = 'latin1')
                   dbWriteTable(con_pronus_dg, 'Controles1', control, append = TRUE, encoding = 'latin1')

                   # Logging: Activación de riesgo individual
                   tryCatch({
                     log_action(
                       conn = con_pronus_dg,
                       caso = "Riesgo",
                       id_referencia = input$activar_riesgo_select,
                       accion = "activación",
                       detalle_accion = paste0("Activación del riesgo ", input$activar_riesgo_select),
                       usuario = auth_output()$correo,
                       usuario_nombre = persona()
                     )
                   }, error = function(e) {
                     warning(paste("Error al registrar log de activación:", e$message))
                   })

                   updateSelectInput(session, "activar_riesgo_select", selected = '', choices = c(unique(riesgos_inactivos_colte_poll()$ID_Riesgo_Subproceso), ''))
                   
                   id_riesgo_sub = input$activar_riesgo_select
                   
                   query_delete <- glue::glue_sql("
            DELETE FROM RiesgosInactivos
            WHERE
              ID_Riesgo_Subproceso = {id_riesgo_sub}
          ", .con = con_pronus_dg)
                   
                   query_delete2 <- glue::glue_sql("
            DELETE FROM ControlesInactivos
            WHERE
              ID_Riesgo_Subproceso = {id_riesgo_sub}
          ", .con = con_pronus_dg)
                   
                   DBI::dbExecute(con_pronus_dg, query_delete)
                   DBI::dbExecute(con_pronus_dg, query_delete2)
                   
                   showNotification("Riesgo recuperado con exito.", type = "message", duration = 5)
                 }
                 shinyjs::enable("activar_riesgo_boton")
               }
    )
  }

# General -----------------------------------------------------------------

  else if (
           input$riesgo_general_subproceso == "General") {
    shinyalert(size = "s",
               title = NULL,
               text = htmltools::HTML(paste0(
                 "<div>Esta acción activará el riesgo <strong>",
                 input$activar_riesgo_select_general,
                 "</strong> de forma general.</div>",
                 "<div style='font-size:12px; margin-top:8px; line-height:1.4;'>
    <em>Nota:</em> Se activará asociado a todos los subprocesos en los que actualmente esté inactivo. 
    Si alguno no se requiere activo, deberá inactivarse manualmente por subproceso después de la activación.
  </div>",
                 "<div style='font-weight:bold; margin-top:8px;'>
    Adicionalmente, recuerde asociar un control al riesgo activado.
  </div>"
               )),
               html = TRUE,
               type = "info",
               showCancelButton = TRUE,
               cancelButtonText = "Cancelar",
               confirmButtonText = "Envíar",
               confirmButtonCol = "#FE4902",
               closeOnClickOutside = TRUE,
               callbackR = function(x) {
                 if (x == TRUE) {
                   
                   riesgo_general = riesgos_inactivos_colte_poll() %>% 
                     filter(ID_Riesgo == input$activar_riesgo_select_general) %>% 
                     mutate(ID_Subproceso = sub("^[^-]+-", "", ID_Riesgo_Subproceso)) %>% 
                     left_join(organigrama, by = 'ID_Subproceso') %>% 
                     mutate(fecha_modificacion = Sys.time()) %>% 
                     rename(fecha_creacion = Fecha_creacion) %>% 
                     select(ID_Riesgo_Subproceso, ID_Riesgo, Materializado, ID_Macroproceso,
                            Macroproceso, ID_Proceso, Detalle_Proceso, ID_Subproceso,
                            Subproceso, Detalle, N1, N2, N3, Tipo_Impacto, Generador,
                            Prob_Ocurrencia, Impacto, Riesgo_Inherente, Severidad, Tratamiento,
                            RelacionadoCon, Responsable_riesgo, fecha_creacion, fecha_modificacion)
                   
                   control_general = controles_inactivos_colte_poll() %>% 
                     filter(ID_Riesgo_Subproceso %in% riesgo_general$ID_Riesgo_Subproceso) %>% 
                     mutate(fecha_modificacion = Sys.time()) %>% 
                     rename(fecha_creacion = Fecha_creacion,
                            Controln = Nombre_Control) %>% 
                     select(ID_Control, Controln, Detalle_Control, Clase_Control, Tipo_Control, Doc_Control,
                            Resp_Control, Complejidad_Control, Autoev_Control, Evidencia_Aplicacion,
                            ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto,
                            Responsable_control, fecha_creacion, fecha_modificacion)
                   
                   dbWriteTable(con_pronus_dg, 'Riesgos1', riesgo_general, append = TRUE, encoding = 'latin1')
                   dbWriteTable(con_pronus_dg, 'Controles1', control_general, append = TRUE, encoding = 'latin1')

                   # Logging: Activación de riesgo general
                   tryCatch({
                     log_action(
                       conn = con_pronus_dg,
                       caso = "Riesgo",
                       id_referencia = input$activar_riesgo_select_general,
                       accion = "activación",
                       detalle_accion = paste0("Activación general del riesgo ", input$activar_riesgo_select_general, " en ", nrow(riesgo_general), " subproceso(s)"),
                       usuario = auth_output()$correo,
                       usuario_nombre = persona()
                     )
                   }, error = function(e) {
                     warning(paste("Error al registrar log de activación general:", e$message))
                   })

                   updateSelectInput(session, "activar_riesgo_select_general", selected = '', choices = c(unique(riesgos_inactivos_colte_poll()$ID_Riesgo), ''))
                   updateSelectInput(session, "riesgo_proceso_asociar", choices = c('',sort(as.numeric(unique(riesgos_colte_poll()$ID_Riesgo)), decreasing = TRUE)), selected = '')
                   id_riesgo_sub = input$activar_riesgo_select_general
                   
                   query_delete <- glue::glue_sql("
            DELETE FROM RiesgosInactivos
            WHERE
              ID_Riesgo = {id_riesgo_sub}
          ", .con = con_pronus_dg)
                   
                   query_delete2 <- glue::glue_sql("
            DELETE FROM ControlesInactivos
            WHERE
              ID_Riesgo_Subproceso IN ({riesgo_general$ID_Riesgo_Subproceso*})
          ", .con = con_pronus_dg)
                   
                   DBI::dbExecute(con_pronus_dg, query_delete)
                   DBI::dbExecute(con_pronus_dg, query_delete2)
                   
                   showNotification("Riesgo recuperado con exito.", type = "message", duration = 5)
                 }
                 shinyjs::enable("activar_riesgo_boton")
               }
    )
  }
})
