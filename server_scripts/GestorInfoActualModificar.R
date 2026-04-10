selector_count_gestor_mod_sub <- reactiveVal(0)


observeEvent(input$gestor_modificar_id_caso, {

# Info Actual  -----------------------------------------------------------------
  
  
# Riesgos Generales -------------------------------------------------------

  if (startsWith(input$gestor_modificar_id_caso, "MR-")) {
    #casos_pendientes = dbReadTable(con_pronus_dg, "Casos1")
    informacion_casos <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

    # Validar que se encontró el caso
    if (is.na(informacion_casos[['idriesgo']])) {
      showNotification("No se encontró información del caso.", type = "warning", duration = 5)
      return()
    }

    updateSelectInput(session, 'materializado_mod', selected = informacion_casos[['materializado']])
    updateTextAreaInput(session, 'cambiar_descripcion_riesgo_mod', value = informacion_casos[['descripcion_r']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional1_mod', selected = informacion_casos[['n1']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional_2_mod', selected = informacion_casos[['n2']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional_3_mod', selected = informacion_casos[['n3']])
    # Manejar NA en relacionado_con
    relacionado_con_val <- informacion_casos[['relacionado_con']]
    if (!is.na(relacionado_con_val) && nzchar(relacionado_con_val)) {
      updateSelectInput(session, 'relacionado_con_gestor_riesgo_mod', selected = unlist(strsplit(relacionado_con_val, ",")))
    } else {
      updateSelectInput(session, 'relacionado_con_gestor_riesgo_mod', selected = character(0))
    }

    output$materializado_mod_riesgo <- renderText(
      as.character(informacion_casos[["materializado"]])
    )
    output$detalle_riesgo_mod <- renderText(
      as.character(informacion_casos[["descripcion_r"]])
    )
    output$RON1_mod <- renderText(
      as.character(informacion_casos[["n1"]])
    )
    output$RON2_mod <- renderText(
      as.character(informacion_casos[["n2"]])
    )
    output$RON3_mod <- renderText(
      as.character(informacion_casos[["n3"]])
    )
    output$Relacionado_CON_mod <- renderText({
      relacionado_val <- informacion_casos[['relacionado_con']]
      if (!is.na(relacionado_val) && nzchar(relacionado_val)) {
        paste(unlist(strsplit(relacionado_val, ",")), collapse = ", ")
      } else {
        ""
      }
    })
    
  }

# Control General ---------------------------------------------------------

  
  else if (startsWith(input$gestor_modificar_id_caso, "MC-")) {

    informacion_casos <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

    # Validar que se encontró el caso
    if (is.na(informacion_casos[['id_control']])) {
      showNotification("No se encontró información del caso.", type = "warning", duration = 5)
      return()
    }

    updateTextInput(session, 'cambiar_nombre_control_mod', value = informacion_casos[['controln']])
    updateSelectInput(session, 'cambiar_responsable_control_mod', selected = informacion_casos[['responsable_control']])
    updateTextAreaInput(session, 'cambiar_descripcion_control_mod', value = informacion_casos[['descripcion_c']])
    
    updateSelectInput(session, 'cambiar_colte_clase_control_mod', selected = informacion_casos[['clase']])
    updateSelectInput(session, 'cambiar_colte_tipo_control_mod', selected = informacion_casos[['tipo']])
    updateSelectInput(session, 'cambiar_colte_documentacion_control_mod', selected = informacion_casos[['documentacion']])
    updateSelectInput(session, 'cambiar_colte_responsable_control_mod', selected = informacion_casos[['responsable']])
    updateSelectInput(session, 'cambiar_colte_complejidad_control_mod', selected = informacion_casos[['complejidad']])
    updateSelectInput(session, 'cambiar_colte_autoevaluacion_mod', selected = informacion_casos[['autoevaluacion']])
    updateSelectInput(session, 'cambiar_colte_evidencia_control_mod', selected = informacion_casos[['evidencia']])
    
    
    output$nombre_control_modificar <- renderText({
      as.character(informacion_casos[['controln']])
    })
    output$responsable_control_modificar <- renderText({
      as.character(informacion_casos[['responsable_control']])
    })
    output$descripcion_modificar_control_g <- renderText({
      as.character(informacion_casos[['descripcion_c']])
    })
    output$calificacion_diseño_mod_control <- renderText({
      fn_calificacion_control(
        Tipo = input$cambiar_colte_tipo_control_mod,
        Clase = input$cambiar_colte_clase_control_mod,
        Documentacion = input$cambiar_colte_documentacion_control_mod,
        Evidencia = input$cambiar_colte_evidencia_control_mod,
        Complejidad = input$cambiar_colte_complejidad_control_mod, 
        Autoevaluacion = input$cambiar_colte_autoevaluacion_mod,
        Responsable = input$cambiar_colte_responsable_control_mod
      )
    })
  }

# Riesgo por Subproceso ---------------------------------------------------

  
  else if (startsWith(input$gestor_modificar_id_caso, "MRS-")) {

    informacion_casos <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

    # Validar que se encontró el caso
    if (is.na(informacion_casos[['idriesgo']])) {
      showNotification("No se encontró información del caso.", type = "warning", duration = 5)
      return()
    }
    
    

## Agente Generador --------------------------------------------------------

    # 1. Inicializa contadores y listas reactivas
    
    respuestas_gestor_mod_sub <- reactiveValues(listas = list(), textos = list())
    
    # 2. Renderiza dinámicamente los campos
    output$dynamic_selectors_gestor_mod_sub <- renderUI({
      count <- selector_count_gestor_mod_sub()
      if (count == 0) return(NULL)
      
      lapply(1:count, function(i) {
        fluidRow(
          column(6, selectInput(
            inputId = paste0("agente_generador_list_gestor_mod_sub", i),
            label = 'Agente Generador',
            choices = c('', 'Recurso Humano', 'Tecnología', 'Procesos', 'Infraestructura', 'Eventos Externos'),
                        #'Persona Maliciosa', 'Cliente', 'Producto', 'Canal', 'Jurisdicción'),
            selected = if (!is.null(respuestas_gestor_mod_sub$listas[[i]])) respuestas_gestor_mod_sub$listas[[i]]() else '',
            selectize = FALSE
          )),
          column(6, textAreaInput(
            inputId = paste0("agente_generador_gestor_mod_sub", i),
            label = 'Descripción de la causa',
            value = if (!is.null(respuestas_gestor_mod_sub$textos[[i]])) respuestas_gestor_mod_sub$textos[[i]]() else '',
            width = '100%',
            rows = 2
          ))
        )
      })
    })
    
    # 3. Precargar datos al seleccionar un caso
    observeEvent(input$gestor_modificar_id_caso, {
      req(input$gestor_modificar_id_caso)

      informacion <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

      # Validar que se encontró el caso antes de usar strsplit
      if (is.na(informacion[['idriesgo']])) {
        selector_count_gestor_mod_sub(0)
        respuestas_gestor_mod_sub$listas <- list()
        respuestas_gestor_mod_sub$textos <- list()
        return()
      }

      # Manejar NA en generador y ag_generador
      generador_val <- informacion[['generador']]
      ag_generador_val <- informacion[['ag_generador']]

      if (!is.na(generador_val) && nzchar(generador_val)) {
        generador_values <- unlist(strsplit(generador_val, ","))
      } else {
        generador_values <- character(0)
      }

      if (!is.na(ag_generador_val) && nzchar(ag_generador_val)) {
        agente_values <- unlist(strsplit(ag_generador_val, ","))
      } else {
        agente_values <- character(0)
      }

      n <- length(generador_values)
      selector_count_gestor_mod_sub(n)

      respuestas_gestor_mod_sub$listas <- list()
      respuestas_gestor_mod_sub$textos <- list()

      for (i in seq_len(n)) {
        respuestas_gestor_mod_sub$listas[[i]] <- reactiveVal(agente_values[i])
        respuestas_gestor_mod_sub$textos[[i]] <- reactiveVal(generador_values[i])
      }
    })
    
    # 4. Añadir nuevos campos dinámicamente
    observeEvent(input$add_agente_btn_gestor_mod_sub, {
      new_count <- selector_count_gestor_mod_sub() + 1
      selector_count_gestor_mod_sub(new_count)

      respuestas_gestor_mod_sub$listas[[new_count]] <- reactiveVal('')
      respuestas_gestor_mod_sub$textos[[new_count]] <- reactiveVal('')
    })

    # 5. Validación para evitar comas en los campos de Descripción de la causa
    observe({
      count <- selector_count_gestor_mod_sub()
      if (count > 0) {
        lapply(1:count, function(i) {
          input_id <- paste0("agente_generador_gestor_mod_sub", i)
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
    
  
    updateSelectInput(session, 'responsable_mod_riesgo_sub', selected = informacion_casos[['responsable_r']])
    # Manejar NA en tipo_impacto
    tipo_impacto_val <- informacion_casos[['tipo_impacto']]
    if (!is.na(tipo_impacto_val) && nzchar(tipo_impacto_val)) {
      updateSelectInput(session, 'cambiar_tipo_impacto_mod_sub', selected = capitalize_first(unlist(strsplit(tipo_impacto_val, ","))))
    } else {
      updateSelectInput(session, 'cambiar_tipo_impacto_mod_sub', selected = character(0))
    }
    
    updateNumericInput(session, 'cambiar_probabilidad_riesgo_mod_sub', value = as.numeric(informacion_casos[['prob']]))
    updateNumericInput(session, 'cambiar_impacto_riesgo_mod_sub', value = as.numeric(informacion_casos[['imp']]))
    
    
    output$gestor_riesgo_actual_mod_sub <- renderText({
      if (is.na(input$cambiar_probabilidad_riesgo_mod_sub) | is.na(input$cambiar_impacto_riesgo_mod_sub)) {
        "Faltan más datos"
      }
      else {
        as.character(round(as.numeric(input$cambiar_probabilidad_riesgo_mod_sub)* as.numeric(input$cambiar_impacto_riesgo_mod_sub), 2))
      }
    })
    output$cambiar_gestor_nivel_actual_riesgo_mod_sub <- renderUI({
      tryCatch({
        severidad = calculo_severidad(input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)
        r_nivel = severidad[[1]]
        color = severidad[[2]]
        
        tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
        tag
      }, error = function(e) {
        return('')
      })
    })
    output$cambiar_tratamiento_riesgos_mod_sub <- renderText({
      determinar_tratamiento(as.numeric(input$cambiar_probabilidad_riesgo_mod_sub), as.numeric(input$cambiar_impacto_riesgo_mod_sub))
    })
    output$gestor_id_riesgo_activo_mod_sub <- renderText({
      as.character(informacion_casos[['idriesgo']])
    })
    output$gestor_id_materializado_activo_mod_sub <- renderText({
      as.character(informacion_casos[['materializado']])
    })
    output$gestor_macroproceso_actual_riesgo_mod_sub <- renderText({
      organigrama %>% 
        filter(Subproceso == informacion_casos[['subproceso']]) %>% 
        pull(Macroproceso)
    })
    output$gestor_proceso_actual_riesgo_mod_sub <- renderText({
      organigrama %>% 
        filter(Subproceso == informacion_casos[['subproceso']]) %>% 
        pull(Detalle_Proceso)
    })
    output$gestor_subproceso_actual_riesgo_mod_sub <- renderText({
      informacion_casos[['subproceso']]
    })
    output$gestor_desripcion_caso_mod_sub <- renderText({
      informacion_casos[['descripcion_r']]
    })
    output$ropera1_mod_sub <- renderText({
      informacion_casos[['n1']]
    })
    output$ropera2_mod_sub <- renderText({
      informacion_casos[['n2']]
    })
    output$ropera3_mod_sub <- renderText({
      informacion_casos[['n3']]
    })
    output$impacto_riesgo_mod_sub <- renderText({
      paste(unlist(strsplit(informacion_casos[['tipo_impacto']], ",")), collapse = ", ")
    })
    output$Relacionado_con_mod_sub <- renderText({
      paste(unlist(strsplit(informacion_casos[['relacionado_con']], ",")), collapse = ", ")
    })
    output$prob_inherente_riesgo_sub_mod <- renderText({
      as.character(informacion_casos[['prob']])
    })
    output$imp_inherente_riesgo_sub_mod <- renderText({
      as.character(informacion_casos[['imp']])
    })
    output$riesgo_inherente_riesgo_sub_mod <- renderText({
      as.character(informacion_casos[['riesgoi']])
    })
    # output$severidad_inherente_riesgo_sub_mod <- renderText({
    #   as.character(informacion_casos[['nivel']])
    # })
    output$severidad_inherente_riesgo_sub_mod <- renderUI({
     tryCatch({
        severidad = calculo_severidad(informacion_casos[['prob']], informacion_casos[['imp']])
        r_nivel = severidad[[1]]
        color = severidad[[2]]
        
        tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
        tag
      }, error = function(e) {
        return('')
      })
    })
    
    
    output$prob_residual_riesgo_sub_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        informacion_casos[['prob']], informacion_casos[['imp']])
      if (is.na(resultado$Probabilidad_Residual)) {
        informacion_casos[['prob']]
      } else {
        resultado$Probabilidad_Residual
      }
    })
    
    output$imp_residual_riesgo_sub_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        informacion_casos[['prob']], informacion_casos[['imp']])
      if (is.na(resultado$Impacto_Residual)) {
        informacion_casos[['imp']]
      } else {
        resultado$Impacto_Residual
      }
    })
    
    output$riesgo_residual_riesgo_sub_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        informacion_casos[['prob']], informacion_casos[['imp']])
      as.character(round(as.numeric(resultado$Probabilidad_Residual)* as.numeric(resultado$Impacto_Residual), 2))
    })
    
    output$severidad_residual_riesgo_sub_mod <- renderUI({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        informacion_casos[['prob']], informacion_casos[['imp']])
      tryCatch({
        severidad = calculo_severidad(resultado$Probabilidad_Residual[1], resultado$Impacto_Residual[1])
        r_nivel = severidad[[1]]
        color = severidad[[2]]
        
        tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
        tag
      }, error = function(e) {
        return('')
      })
    })
    
    output$prob_residual_cambiar_riesgo_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)
      if (is.na(resultado$Probabilidad_Residual)) {
        informacion_casos[['prob']]
      } else {
        resultado$Probabilidad_Residual
      }
    })
    
    output$imp_residual_cambiar_riesgo_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)
      if (is.na(resultado$Probabilidad_Residual)) {
        informacion_casos[['imp']]
      } else {
        resultado$Impacto_Residual
      }
    })
    
    output$riesgo_residual_cambiar_riesgo_mod <- renderText({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)
      as.character(round(as.numeric(resultado$Probabilidad_Residual)* as.numeric(resultado$Impacto_Residual), 2))
    })
    
    output$sever_residual_cambiar_riesgo_mod <- renderUI({
      resultado <- fn_calificacion_controles_individual(controles_colte_poll(), riesgos_colte_poll(), str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)
      tryCatch({
        severidad = calculo_severidad(resultado$Probabilidad_Residual[1], resultado$Impacto_Residual[1])
        r_nivel = severidad[[1]]
        color = severidad[[2]]
        
        tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
        tag
      }, error = function(e) {
        return('')
      })
    })
    
    observeEvent(input$cambiar_probabilidad_riesgo_mod_sub,{
      if(!is.na(input$cambiar_probabilidad_riesgo_mod_sub)) {
        if(input$cambiar_probabilidad_riesgo_mod_sub > 5) {
          updateNumericInput(session, "cambiar_probabilidad_riesgo_mod_sub", value = 5)
        } 
        else if (input$cambiar_probabilidad_riesgo_mod_sub < 1) {
          updateNumericInput(session, "cambiar_probabilidad_riesgo_mod_sub", value = 1)
        }
      } 
      else {
        updateNumericInput(session, "cambiar_probabilidad_riesgo_mod_sub", value = '')
      }
    })
    
    observeEvent(input$cambiar_impacto_riesgo_mod_sub,{
      if(!is.na(input$cambiar_impacto_riesgo_mod_sub)) {
        if(input$cambiar_impacto_riesgo_mod_sub > 5) {
          updateNumericInput(session, "cambiar_impacto_riesgo_mod_sub", value = 5)
        } 
        else if (input$cambiar_impacto_riesgo_mod_sub < 1){
          updateNumericInput(session, "cambiar_impacto_riesgo_mod_sub", value = 1)
        }
      } 
      else {
        updateNumericInput(session, "cambiar_impacto_riesgo_mod_sub", value = '')
      }
    })
    

## Modal controles ---------------------------------------------------------

    
    tabla_controles <- reactiveVal(NULL)
    
    observe({
      req(controles_colte_poll(), riesgos_colte_poll(), input$gestor_modificar_id_caso)
      
      resultado <- fn_tabla_controles_modificar_riesgo(
        controles_colte_poll(),
        riesgos_colte_poll(),
        str_remove(input$gestor_modificar_id_caso, "MRS-")
      )
      
      tabla_controles(resultado$data)
      output$controles_asociados_riesgo_mod_sub <- renderDataTable({ resultado$table })
    })
    

## Reactividad Control ----------------------------------------------------------
    
    
    resultado_residual_riesgo_sub_mod_control <- reactive({
      req(input$cambiar_control_mitigacion_ocurrencia_riesgo_mod,
          input$cambiar_control_mitigacion_impacto_riesgo_mod,
          input$controles_asociados_riesgo_mod_sub_rows_selected,
          tabla_controles(),
          informacion_casos)
      
      fila <- input$controles_asociados_riesgo_mod_sub_rows_selected
      fila_data <- tabla_controles()[fila, ]
      
      fn_calificacion_controles_individual(
        controles_colte_poll(),
        riesgos_colte_poll(),
        str_remove(input$gestor_modificar_id_caso, "MRS-"),
        informacion_casos[['prob']],
        informacion_casos[['imp']],
        fila_data$ID_Control,
        input$cambiar_control_mitigacion_ocurrencia_riesgo_mod,
        input$cambiar_control_mitigacion_impacto_riesgo_mod
      )
    })
    
    control_por_subproceso_riesgo_mod <- reactive({
      req(input$controles_asociados_riesgo_mod_sub_rows_selected,
          tabla_controles(),
          informacion_casos)
      
      fila <- input$controles_asociados_riesgo_mod_sub_rows_selected
      fila_data <- tabla_controles()[fila, ]
    })
    
## UI Modal --------------------------------------------------------------------
    
    observeEvent(input$controles_asociados_riesgo_mod_sub_rows_selected, ignoreInit = TRUE, {
      req(tabla_controles())
      fila <- input$controles_asociados_riesgo_mod_sub_rows_selected
      fila_data <- tabla_controles()[fila, ]
      
      showModal(
        modalDialog(
        title = "Detalle del control",
        fluidRow(
          box(
            id = "gestion_campos_control_riesgos_sub_modificar", width = 7, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Diligencie los campos a Modificar"), align = 'center')
            ),
            fluidRow(
              column(12, selectInput("cambiar_control_responsable_riesgo_mod", "Responsable", choices = c('', unique(organigramaCOLTE %>% 
                                                                                             filter(APROBADOR == 1) %>% 
                                                                                             pull(CARGO)))))
            ),
            fluidRow(
              column(6,numericInput('cambiar_control_mitigacion_ocurrencia_riesgo_mod', label = 'Mitigación Ocurrencia', value = 0, min = 0, max = 100, step = 5)),
              column(6,numericInput('cambiar_control_mitigacion_impacto_riesgo_mod', label = 'Mitigación Impacto', value = 0, min = 0, max = 100, step = 5))
            ),
            fluidRow(
              column(4, h3("Probabilidad Residual"), align = 'center'),
              column(4, h3("Impacto Residual"), align = 'center'),
              column(4, h3("Riesgo Residual"), align = 'center')
            ),
            fluidRow(
              column(4, textOutput("prob_residual_riesgo_sub_mod_control"), align = 'center'),
              column(4, textOutput("imp_residual_riesgo_sub_mod_control"), align = 'center'),
              column(4, textOutput("riesgo_residual_riesgo_sub_mod_control"), align = 'center')
            ),
            fluidRow(
              column(12, h3("Severidad Residual"), align = 'center')
            ),
            fluidRow(
              column(12, uiOutput("severidad_residual_riesgo_sub_mod_control"), align = 'center')
            )
          ),
          box(
            id = "informacion_control_actual_riesgo_mod", width = 5, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(4, h3("Clase Control")),
              column(4, h3("Tipo Control")),
              column(4, h3("Documentación Control"))
            ),
            fluidRow(
              column(4, textOutput("clase_control_riesgo_mod_sub_control")),
              column(4, textOutput("tipo_control_riesgo_mod_sub_control")),
              column(4, textOutput("doc_control_riesgo_mod_sub_control"))
            ),
            fluidRow(
              column(4, h3("Responsable Control")),
              column(4, h3("Complejidad Control")),
              column(4, h3("Autoevaluación Control"))
            ),
            fluidRow(
              column(4, textOutput("res_control_riesgo_mod_sub_control")),
              column(4, textOutput("com_control_riesgo_mod_sub_control")),
              column(4, textOutput("auto_control_riesgo_mod_sub_control")) 
            ),
            fluidRow(
              column(12, h3("Evidencia Control"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("evidencia_control_riesgo_mod_sub_control"), align = 'center') 
            ),
            fluidRow(
              column(6, h3("Mitigación Ocurrencia")),
              column(6, h3("Mitigación Impacto"))
            ),
            fluidRow(
              column(6, textOutput("mitgacion_o_control_riesgo_mod_sub_control")),
              column(6, textOutput("mitigacion_i_control_riesgo_mod_sub_control"))
            ),
            fluidRow(
              h3("Calificación de Diseño"), align = 'center'),
            fluidRow(
              textOutput("cc_alaga_control_putaje_riesgo_mod")
            )
          )
        ),
        footer = tagList(
          actionButton("confirmar_accion_control_riesgo_mod", "Confirmar", class = "btn-primary"),
          modalButton("Cerrar")
        ),
        size = "l"
        )
      )
      
## Datos Control -----------------------------------------------------------
      
      info_control <- fn_control_consolidado_subproceso(fila_data$ID_Control, str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        controles_colte_poll())
      
      updateNumericInput(session, 'cambiar_control_mitigacion_ocurrencia_riesgo_mod', value = as.numeric(info_control[['Mitigacion_ocurrencia']]))
      updateNumericInput(session, 'cambiar_control_mitigacion_impacto_riesgo_mod', value = as.numeric(info_control[['Mitigacion_impacto']]))
      updateSelectInput(session, 'cambiar_control_responsable_riesgo_mod', selected = as.character(info_control[['Responsable_control']]))
      
      output$clase_control_riesgo_mod_sub_control <- renderText({
        info_control[['Clase_Control']]
      })
      output$tipo_control_riesgo_mod_sub_control <- renderText({
        info_control[['Tipo_Control']]
      })
      output$doc_control_riesgo_mod_sub_control <- renderText({
        info_control[['Doc_Control']]
      })
      output$res_control_riesgo_mod_sub_control <- renderText({
        info_control[['Resp_Control']]
      })
      output$com_control_riesgo_mod_sub_control <- renderText({
        info_control[['Complejidad_Control']]
      })
      output$auto_control_riesgo_mod_sub_control <- renderText({
        info_control[['Autoev_Control']]
      })
      output$evidencia_control_riesgo_mod_sub_control <- renderText({
        info_control[['Evidencia_Aplicacion']]
      })
      output$mitgacion_o_control_riesgo_mod_sub_control <- renderText({
        info_control[['Mitigacion_ocurrencia']]
      })
      output$mitigacion_i_control_riesgo_mod_sub_control <- renderText({
        info_control[['Mitigacion_impacto']]
      })
      output$cc_alaga_control_putaje_riesgo_mod <- renderText({
        fn_calificacion_control(info_control[['Tipo_Control']], info_control[['Clase_Control']], info_control[['Doc_Control']],
                                info_control[['Evidencia_Aplicacion']], info_control[['Complejidad_Control']],info_control[['Autoev_Control']], 
                                info_control[['Resp_Control']])
      })
      
## Limite Mitigación -------------------------------------------------------
      
      
      observeEvent(input$cambiar_control_mitigacion_ocurrencia_riesgo_mod, {
        if(!is.na(input$cambiar_control_mitigacion_ocurrencia_riesgo_mod)) {
          if(input$cambiar_control_mitigacion_ocurrencia_riesgo_mod != 0) {
            updateNumericInput(session, "cambiar_control_mitigacion_impacto_riesgo_mod", value = 0)
          }
          if (input$cambiar_control_mitigacion_ocurrencia_riesgo_mod < 0 | input$cambiar_control_mitigacion_ocurrencia_riesgo_mod > 100) {
            updateNumericInput(session, "cambiar_control_mitigacion_ocurrencia_riesgo_mod", value = 0)
          }
        }
      }
      )
      
      observeEvent(input$cambiar_control_mitigacion_impacto_riesgo_mod, {
        if(!is.na(input$cambiar_control_mitigacion_impacto_riesgo_mod)) {
          if(input$cambiar_control_mitigacion_impacto_riesgo_mod != 0) {
            updateNumericInput(session, "cambiar_control_mitigacion_ocurrencia_riesgo_mod", value = 0)
          }
          if (input$cambiar_control_mitigacion_impacto_riesgo_mod < 0 | input$cambiar_control_mitigacion_impacto_riesgo_mod > 100) {
            updateNumericInput(session, "cambiar_control_mitigacion_impacto_riesgo_mod", value = 0)
          }
        }
      }
      )
    })
    
    output$prob_residual_riesgo_sub_mod_control <- renderText({
      resultado <- resultado_residual_riesgo_sub_mod_control()
      if (is.na(resultado$Probabilidad_Residual)) {
        informacion_casos[['prob']]
      } else {
        resultado$Probabilidad_Residual
      }
    })
    
    output$imp_residual_riesgo_sub_mod_control <- renderText({
      resultado <- resultado_residual_riesgo_sub_mod_control()
      if (is.na(resultado$Impacto_Residual)) {
        informacion_casos[['imp']]
      } else {
        resultado$Impacto_Residual
      }
    })
    
    output$riesgo_residual_riesgo_sub_mod_control <- renderText({
      resultado <- resultado_residual_riesgo_sub_mod_control()
      round(resultado$Probabilidad_Residual * resultado$Impacto_Residual, 2)
    })
    
    output$severidad_residual_riesgo_sub_mod_control <- renderUI({
      resultado <- resultado_residual_riesgo_sub_mod_control()
      tryCatch({
        severidad = calculo_severidad(resultado$Probabilidad_Residual[1], resultado$Impacto_Residual[1])
        r_nivel = severidad[[1]]
        color = severidad[[2]]
        
        tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
        tag
      }, error = function(e) {
        return('')
      })
    })
    
## Subir Control Riesgo Subproceso ---------------------------------------------
    
    
    observeEvent(input$confirmar_accion_control_riesgo_mod, ignoreInit = TRUE, {
      
      shinyjs::disable("confirmar_accion_control_riesgo_mod")
      mitigacion_ocurrencia = input$cambiar_control_mitigacion_ocurrencia_riesgo_mod
      mitigacion_impacto = input$cambiar_control_mitigacion_impacto_riesgo_mod
      responsable_c = input$cambiar_control_responsable_riesgo_mod
      id_control <- as.character(control_por_subproceso_riesgo_mod()$ID_Control)
      id_riesgo = str_remove(input$gestor_modificar_id_caso, "MRS-")

      fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
      
      query_update <- glue::glue_sql("
      UPDATE Controles1
      SET
        Mitigacion_Ocurrencia = {mitigacion_ocurrencia},
        Mitigacion_Impacto = {mitigacion_impacto},
        Responsable_control = {responsable_c},
        fecha_modificacion = {fecha_mod}
      WHERE
        ID_Control = {id_control} AND ID_Riesgo_Subproceso = {id_riesgo}
    ", .con = con_pronus_dg)

      DBI::dbExecute(con_pronus_dg, query_update)
      
      fila <- input$controles_asociados_riesgo_mod_sub_rows_selected
      fila_data <- tabla_controles()[fila, ]
      info_control <- fn_control_consolidado_subproceso(fila_data$ID_Control, str_remove(input$gestor_modificar_id_caso, "MRS-"),
                                                        controles_colte_poll())
      if (
        mitigacion_ocurrencia != info_control[['Mitigacion_ocurrencia']] |
        mitigacion_impacto != info_control[['Mitigacion_impacto']]
      ) {
        query_update2 <- glue::glue_sql("
      UPDATE Riesgos1
      SET
        fecha_modificacion = {fecha_mod}
      WHERE
        ID_Riesgo_Subproceso = {id_riesgo}
    ", .con = con_pronus_dg)
        
        DBI::dbExecute(con_pronus_dg, query_update2)
      }
      
      removeModal()
      shinyjs::enable("confirmar_accion_control_riesgo_mod")

      showNotification("Control modificado con exito, por favor espere unos segundos
                       a la actualización de la información.", type = "message", duration = 5)
    })
  }
})