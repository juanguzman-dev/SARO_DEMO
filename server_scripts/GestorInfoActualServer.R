added_selectors_count <- reactiveVal(0)


# Boton añadir agentes ----------------------------------------------------


# Evento para añadir más selectores dinámicamente
observeEvent(input$add_agente_btn_gestor, ignoreInit = TRUE, {
  
  informacion_casos <- fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
  generador_values <- unlist(strsplit(informacion_casos[[11]], ","))
  
  current_count <- length(generador_values) + added_selectors_count() + 1
  #print(current_count)
  added_selectors_count(added_selectors_count() + 1)
  print(paste("Añadidos: ", added_selectors_count()))
  
  insertUI(
    selector = "#dynamic_selectors_gestor",
    where = "beforeEnd",
    ui = fluidRow(
      column(6, selectInput(paste0("agente_generador_list_gestor", current_count),
                            label = 'Agente Generador',
                            choices = c('Recurso Humano', 'Tecnología', 'Procesos', 'Infraestructura', 'Eventos Externos'))),
                                        #'Persona Maliciosa', 'Cliente', 'Producto', 'Canal', 'Jurisdicción'))),
      column(6, textAreaInput(paste0("agente_generador_gestor", current_count),
                              'Descripción de la causa', value = '', width = '100%', rows = 2))
    )
  )

  # Validación para evitar comas en el nuevo campo añadido
  local({
    input_id <- paste0("agente_generador_gestor", current_count)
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
})

# Observo el input seleccionado
observeEvent(input$gestor_id_caso,{

  if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CR") {
#1.  Casos de Riesgos --------------------------------------------------------

## 1.1. Modificar inputs ---------------------------------------------------
    added_selectors_count(0)
    print("valor")
    print(added_selectors_count())
    
    informacion_casos <- fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
    

    #Traemos la información pre diligenciada de los riesgos:
    updateSelectInput(session, 'cambiar_riesgo_materializado', selected = informacion_casos[['materializado']])
    updateTextAreaInput(session, 'cambiar_descripcion_riesgo', value = informacion_casos[['descripcion_r']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional1', selected = informacion_casos[['n1']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional_2', selected = informacion_casos[['n2']])
    updateSelectInput(session, 'gestor_cambiar_riesgo_operacional_3', selected = informacion_casos[['n3']])
    updateSelectInput(session, 'cambiar_tipo_impacto', selected = unlist(strsplit(informacion_casos[['tipo_impacto']], ",")))
    updateSelectInput(session, 'relacionado_con_gestor_riesgo', selected = unlist(strsplit(informacion_casos[['relacionado_con']], ",")))
    updateNumericInput(session, 'cambiar_probabilidad_riesgo', value = as.numeric(informacion_casos[['prob']]))
    updateNumericInput(session, 'cambiar_impacto_riesgo', value = as.numeric(informacion_casos[['imp']]))
    updateSelectInput(session, 'cambiar_responsable_r_colte', selected = informacion_casos[['responsable_r']])
    
    
    fila_proceso = organigrama %>%
      filter(ID_Subproceso == fn_informacion_caso(input$gestor_id_caso, casos_pendientes())[['idproceso']])

    updateSelectInput(session, 'cambiar_macro_proceso_asociado_gest', selected = fila_proceso$Macroproceso, choices = unique(organigrama$Macroproceso))
    
    observeEvent(input$cambiar_macro_proceso_asociado_gest,{
      
      updated_choices_procesos <- organigrama %>%
        filter(Macroproceso == input$cambiar_macro_proceso_asociado_gest)
      
      respuesta_procesos = unique(updated_choices_procesos$Detalle_Proceso)
      respuesta_subprocesos = unique(updated_choices_procesos$Subproceso)
      
      if (input$cambiar_macro_proceso_asociado_gest == fila_proceso$Macroproceso) {

        updateSelectInput(session, 'cambiar_proceso_asociado_gest', selected = fila_proceso$Detalle_Proceso, choices = respuesta_procesos)
        
      } else {
        
        updateSelectInput(session, 'cambiar_proceso_asociado_gest', selected = '', choices = c(respuesta_procesos,''))
        updateSelectInput(session, 'cambiar_subproceso_asociado_gest', selected = '', choices = c(respuesta_subprocesos,''))
        
      }
      
    })

    observeEvent(input$cambiar_proceso_asociado_gest,{
      
      updated_choices_subprocesos <- organigrama %>%
        filter(Detalle_Proceso == input$cambiar_proceso_asociado_gest)
      
      respuesta_subprocesos = unique(updated_choices_subprocesos$Subproceso)
      
      if (input$cambiar_proceso_asociado_gest == fila_proceso$Detalle_Proceso) {
        
        updateSelectInput(session, 'cambiar_subproceso_asociado_gest', selected = fila_proceso$Subproceso, choices = respuesta_subprocesos)
        
      } else {
        
        updateSelectInput(session, 'cambiar_subproceso_asociado_gest', selected = '', choices = c(respuesta_subprocesos,''))
        
      }
      
    })

# Pensar esta parte -------------------------------------------------------

    # Convierte los datos de generador y tipo_agente_lista en vectores separados
    generador_values <- unlist(strsplit(informacion_casos[[11]], ","))
    tipo_agente_values <- unlist(strsplit(informacion_casos[[30]], ","))
    
    output$dynamic_selectors_gestor <- renderUI({
      selector_count_gest <- length(generador_values)  # Obtener el número inicial de selectores

      # Crear una lista de UI para los selectores y textos
      ui_list <- lapply(seq_along(generador_values), function(i) {
        fluidRow(
          column(6, selectInput(paste0("agente_generador_list_gestor", i),
                                label = 'Agente Generador',
                                choices = c('Recurso Humano', 'Tecnología', 'Procesos', 'Infraestructura', 'Eventos Externos'),
                                            #'Persona Maliciosa', 'Cliente', 'Producto', 'Canal', 'Jurisdicción'),
                                selected = tipo_agente_values[i])),
          column(6, textAreaInput(paste0("agente_generador_gestor", i),
                                  'Descripción de la causa', value = generador_values[i], width = '100%', rows = 2))
        )
      })

      # Devolver la lista de UI
      do.call(tagList, ui_list)
    })

    # Validación para evitar comas en los campos cargados desde la base de datos
    observe({
      if (length(generador_values) > 0) {
        lapply(seq_along(generador_values), function(i) {
          input_id <- paste0("agente_generador_gestor", i)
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
    
## 1.2. Modificar resumen --------------------------------------------------

    output$gestor_id_riesgo_activo <- renderText({
      informacion_casos[['idriesgo']]
    })

    output$gestor_id_materializado_activo <- renderText({
      informacion_casos[['materializado']]
    })

    output$gestor_subproceso_id_actual_riesgo <- renderText({
      informacion_casos[['idproceso']]
    })

    output$gestor_macroproceso_id_actual_riesgo <- renderText({

      # validate(
      #   need(input$gestor_id_caso != "", "Please enter a value.")
      # )

      sub_id = informacion_casos[['idproceso']]
      organigrama %>%
        filter(ID_Subproceso == sub_id) %>%
        pull(ID_Macroproceso)
    })

    output$gestor_proceso_id_actual_riesgo <- renderText({

      # validate(
      #   need(input$gestor_id_caso != "", "Please enter a value.")
      # )

      sub_id = informacion_casos[['idproceso']]
      organigrama %>%
        filter(ID_Subproceso == sub_id) %>%
        pull(ID_Proceso)
    })

    output$gestor_macroproceso_actual_riesgo <- renderText({

      validate(
        need(input$gestor_id_caso != "", "Please enter a value.")
      )

      sub_id = informacion_casos[['idproceso']]
      organigrama %>%
        filter(ID_Subproceso == sub_id) %>%
        pull(Macroproceso)

    })

    output$gestor_proceso_actual_riesgo <- renderText({

      validate(
        need(input$gestor_id_caso != "", "Please enter a value.")
      )

      sub_id = informacion_casos[['idproceso']]
      organigrama %>%
        filter(ID_Subproceso == sub_id) %>%
        pull(Detalle_Proceso)
    })


    output$subproceso_activo <- renderText({
      informacion_casos[['subproceso']]
    })

    output$responsable_activo <- renderText({
      informacion_casos[['responsable_r']]
    })


    output$impacto_activo_1 <- renderText({
      as.character(informacion_casos[['tipo_impacto']])
    })

    output$gestor_desripcion_caso <- renderText({
      as.character(informacion_casos[['descripcion_r']])
    })

    output$agente_generador_lista <- renderText({
      as.character(informacion_casos[['ag_generador']])
    })

    output$agente_generador <- renderText({
      as.character(informacion_casos[['generador']])
    })
    
    output$AgentesGeneradores <- renderText({
      req(input$gestor_id_caso)
      
      if (!startsWith(input$gestor_id_caso, "CR")) {
        return(NULL)
      }
      
      HTML(fn_agentes_generadores(
        casos_pendientes = casos_pendientes(),
        gestor_id = input$gestor_id_caso
      ))
    })

    output$ropera1 <- renderText({
      informacion_casos[['n1']]
    })

    output$ropera2 <- renderText({
      informacion_casos[['n2']]
    })

    output$ropera3 <- renderText({
      informacion_casos[['n3']]
    })


    output$prob_activo <- renderText({
      informacion_casos[['prob']]
    })

    output$impacto_activo <- renderText({
      informacion_casos[['imp']]
    })

    output$riesgo_inherente_gestor_riesgo_actual <- renderText({
      informacion_casos[['riesgoi']]
    })

    output$nivel_inherente_activo <- renderText({
      informacion_casos[['nivel']]
    })

    output$tratamiento_gestor_riesgo_actual <- renderText({
      informacion_casos[['tratamiento']]
    })

    output$relacionado_con_actual_gestor <- renderText({
      as.character(informacion_casos[['relacionado_con']])
    })


  } else if(substr(input$gestor_id_caso,start = 1, stop = 2) == "CE"){
# 2. Casos de eventos --------------------------------------------------------

## 2.1. Modificar inputs ---------------------------------------------------
    # eros_pendientes <- dbReadTable(con_pronus_dg, "CasosEros")
    # informacion_ero <- fn_informacion_ero("CE-6479-Potencial", eros_pendientes)
    
    informacion_ero <- fn_informacion_ero(input$gestor_id_caso, eros_pendientes())
    print(paste0("Usuario en este momento ", persona()))

    #Traemos la información pre diligenciada de los eventos:
    
    updateSelectInput(session, "cambiar_linea1_ero", selected = informacion_ero[['Linea1']])
    
    observeEvent(input$cambiar_linea1_ero,{
      
      opciones_linea_2_eros = lineas_negocio %>% 
        filter(Lineas_negocio_1 == input$cambiar_linea1_ero) %>% 
        select(Lineas_negocio_2) %>% 
        unlist() %>% 
        as.vector()
      
      if (input$cambiar_linea1_ero == informacion_ero[['Linea1']]) {
        updateSelectInput(session, "cambiar_linea2_ero", choices = opciones_linea_2_eros,selected = informacion_ero[['Linea2']])
      } else {
        updateSelectInput(session, "cambiar_linea2_ero", choices = c('',opciones_linea_2_eros),selected = '')
      }
    })
    
    updateSelectInput(session, "cambiar_departamento_ero_gest", selected = informacion_ero[['Departamento']])
    
    # observeEvent(input$cambiar_departamento_ero_gest,{
    #   
    #   municipios = catalogo_sacE %>% 
    #     filter(Nombre.Departamento == input$cambiar_departamento_ero_gest) %>% 
    #     select(Nombre.Municipio) %>% 
    #     unlist() %>% 
    #     as.vector()
    #   
    #   if (input$cambiar_departamento_ero_gest == informacion_ero[['Departamento']]) {
    #     updateSelectInput(session, "cambiar_municipio_ero_gest", choices = municipios, selected = informacion_ero[['Municipio']])
    #   } else {
    #     updateSelectInput(session, "cambiar_municipio_ero_gest", choices = c('',municipios), selected = '')
    #   }
    # })
    
    observeEvent(input$cambiar_departamento_ero_gest, {
      tryCatch({
        municipios <- catalogo_sacE %>% 
          filter(Nombre.Departamento == input$cambiar_departamento_ero_gest) %>% 
          select(Nombre.Municipio) %>% 
          unlist() %>% 
          as.vector()
        
        if (length(municipios) == 0) stop("Departamento no encontrado")
        
        if (input$cambiar_departamento_ero_gest == informacion_ero[['Departamento']]) {
          updateSelectInput(session, "cambiar_municipio_ero_gest", choices = municipios, selected = informacion_ero[['Municipio']])
        } else {
          updateSelectInput(session, "cambiar_municipio_ero_gest", choices = c('', municipios), selected = '')
        }
      }, error = function(e) {
        showNotification("No se encontraron municipios para el departamento seleccionado.", type = "error")
      })
    })
    
    
    # Proceso y Subproceso
    observeEvent(input$cambiar_Macroproceso_gestor,{
      tryCatch({
        selected_macroproceso <- input$cambiar_Macroproceso_gestor
        updated_choices <- organigrama %>% 
          filter(Macroproceso == selected_macroproceso)
        respuesta = unique(updated_choices$Detalle_Proceso)
        
        selected_proceso <-input$cambiar_Proceso_gestor
        update_choices_pr <- organigrama %>%
          filter(Detalle_Proceso == selected_proceso)
        respuesta_sub = unique(update_choices_pr$Subproceso)
        
        lista_riesgo <- riesgos_colte_poll() %>% 
          filter(riesgos_colte_poll()$Subproceso == input$cambiar_Subproceso_gestor)
        lista_riesgo <- lista_riesgo$ID_Riesgo_Subproceso %>% 
          `names<-`(lista_riesgo$Detalle)
        
        ID = informacion_ero[['Proceso']]
        fila = which(organigrama$ID_Subproceso == ID)
        
        MRC = organigrama[fila, 'Macroproceso']
        PRC = organigrama[fila, 'Detalle_Proceso']
        SUB = organigrama[fila, 'Subproceso']
        
        if (input$cambiar_Macroproceso_gestor == MRC) {
          updateSelectInput(session, "cambiar_Proceso_gestor", choices = c(respuesta), selected = PRC)
        } else {
          updateSelectInput(session, "cambiar_Proceso_gestor", choices = c(respuesta, ''), selected = '')
          updateSelectInput(session, "cambiar_Subproceso_gestor", choices = c(respuesta_sub, ''), selected = '')
          updateSelectInput(session, "cambiar_riesgo_casos", choices = c(''), selected = '')
          
          output$id_riesgo_escogido_gestor = renderText({
            as.character('')
          })
        }
      }, error = function(e) {
        showNotification("Error al actualizar procesos.", type = "error")
        
        selected_macroproceso <- input$cambiar_Macroproceso_gestor
        updated_choices <- organigrama %>% 
          filter(Macroproceso == selected_macroproceso)
        respuesta = unique(updated_choices$Detalle_Proceso)
        
        selected_proceso <-input$cambiar_Proceso_gestor
        update_choices_pr <- organigrama %>%
          filter(Detalle_Proceso == selected_proceso)
        respuesta_sub = unique(update_choices_pr$Subproceso)
        
        updateSelectInput(session, "cambiar_Proceso_gestor", choices = c(respuesta, ''), selected = '')
        updateSelectInput(session, "cambiar_Subproceso_gestor", choices = c(respuesta_sub, ''), selected = '')
        updateSelectInput(session, "cambiar_riesgo_casos", choices = c(''), selected = '')
      })
    })
    
    observeEvent(input$cambiar_Proceso_gestor, {
      tryCatch({
        selected_proceso <- input$cambiar_Proceso_gestor
        update_choices <- organigrama %>% filter(Detalle_Proceso == selected_proceso)
        respuesta <- unique(update_choices$Subproceso)
        
        ID <- informacion_ero[['Proceso']]
        fila <- which(organigrama$ID_Subproceso == ID)
        
        PRC <- organigrama[fila, 'Detalle_Proceso']
        SUB <- organigrama[fila, 'Subproceso']
        
        if (input$cambiar_Proceso_gestor == PRC) {
          updateSelectInput(session, "cambiar_Subproceso_gestor", choices = c(respuesta), selected = SUB)
        } else {
          updateSelectInput(session, "cambiar_Subproceso_gestor", choices = c(respuesta, ''), selected = '')
          updateSelectInput(session, "cambiar_riesgo_casos", choices = c(''), selected = '')
          
          output$id_riesgo_escogido_gestor <- renderText({ as.character('') })
        }
      }, error = function(e) {
        showNotification("Error al actualizar subprocesos.", type = "error")
        
        selected_proceso <- input$cambiar_Proceso_gestor
        update_choices <- organigrama %>% filter(Detalle_Proceso == selected_proceso)
        respuesta <- unique(update_choices$Subproceso)
        
        updateSelectInput(session, "cambiar_Subproceso_gestor", choices = c(respuesta, ''), selected = '')
        updateSelectInput(session, "cambiar_riesgo_casos", choices = c(''), selected = '')
      })
    })
    
    observeEvent(input$cambiar_Subproceso_gestor, {
      tryCatch({
        lista_riesgo <- riesgos_colte_poll() %>% 
          filter(riesgos_colte_poll()$Subproceso == input$cambiar_Subproceso_gestor)
        lista_riesgo <- lista_riesgo$ID_Riesgo_Subproceso %>% 
          `names<-`(lista_riesgo$Detalle)
        
        ID <- informacion_ero[['Proceso']]
        fila <- which(organigrama$ID_Subproceso == ID)
        
        SUB <- organigrama[fila, 'Subproceso']
        
        if (input$cambiar_Subproceso_gestor == SUB) {
          updateSelectInput(session, "cambiar_riesgo_casos", choices = c(lista_riesgo), selected = informacion_ero[[28]])
        } else {
          updateSelectInput(session, "cambiar_riesgo_casos", choices = c(lista_riesgo, ''), selected = '')
        }
        
        output$id_riesgo_escogido_gestor <- renderText({
          if (input$cambiar_riesgo_casos == '') '' else as.character(input$cambiar_riesgo_casos)
        })
      }, error = function(e) {
        showNotification("Error al actualizar riesgos.", type = "error")
        
        lista_riesgo <- riesgos_colte_poll() %>% 
          filter(riesgos_colte_poll()$Subproceso == input$cambiar_Subproceso_gestor)
        lista_riesgo <- lista_riesgo$ID_Riesgo_Subproceso %>% 
          `names<-`(lista_riesgo$Detalle)
        
        updateSelectInput(session, "cambiar_riesgo_casos", choices = c(lista_riesgo, ''), selected = '')
      })
    })
    
    # Sacar ID del subproceso
    ID = informacion_ero[['Proceso']]
    fila = which(organigrama$ID_Subproceso == ID)
    
    SUB = organigrama[fila, 'Subproceso']
    MRC = organigrama[fila, 'Macroproceso']
    PRC = organigrama[fila, 'Detalle_Proceso']
    
    
    updateTextAreaInput(session, "cambiar_ero_descripcion", value = gsub("\r\n", "\n", informacion_ero[['Descripcion_Ero']]))
    updateSelectInput(session, "cambiar_producto_ero", selected = informacion_ero[[12]])
    updateSelectInput(session, "cambiar_tipo_ero", selected = informacion_ero[[1]])
    
    updateAirDateInput(session, "cambiar_fecha_inicio", value = informacion_ero[["FechaI"]])
    updateAirDateInput(session, "cambiar_fecha_finalizacion", value = informacion_ero[["FechaF"]])
    updateAirDateInput(session, "cambiar_fecha_descubrimiento", value = informacion_ero[["FechaD"]])
    
    updateSelectInput(session, "cambiar_linea1_ero", selected = informacion_ero[[8]])
    
    updateSelectInput(session, "cambiar_tipo_perdida_ero", selected = informacion_ero[[13]])
    updateDateInput(session, "cambiar_fecha_registro", value = informacion_ero[[14]])
    updateSelectInput(session, "cambiar_divida_ero", selected = informacion_ero[[15]])
    updateNumericInput(session, 'cambiar_qbruta_ero', value = informacion_ero[[16]], min = 0)
    updateSelectInput(session, "cambiar_recuperacion_ero", selected = informacion_ero[[17]])
    updateDateInput(session, "cambiar_fecha_recuperacion", value = informacion_ero[[18]])
    updateNumericInput(session, 'cambiar_q_seguros', value = informacion_ero[[19]], min = 0)
    updateNumericInput(session, 'cambiar_q_otros', value = informacion_ero[[20]], min = 0)
    updateSelectInput(session, "cambiar_prioridad_ero", selected = informacion_ero[[25]])
    updateSelectInput(session, "cambiar_ero_area", selected = informacion_ero[[26]])
    updateSelectInput(session, "cambiar_ero_canal", selected = informacion_ero[[27]])
    #updateSelectInput(session, "cambiar_riesgo_casos", selected = informacion_ero[[28]])
    updateSelectInput(session, "cambiar_Macroproceso_gestor", selected = MRC)
    updateSelectInput(session, "cambiar_Proceso_gestor", selected = PRC)
    updateSelectInput(session, "cambiar_Subproceso_gestor", selected = SUB)


## 2.2. Modificar el resumen -----------------------------------------------


    output$tipo_riesgo_ero_actual <- renderText({
      informacion_ero[['Tipo']]
    })

    output$finicio_actual  <- renderText({
      format(as.POSIXct(informacion_ero[['FechaI']], tz = "UTC"), tz = "America/Bogota", usetz = FALSE)
    })

    output$ffinalizacion_actual <- renderText({
      format(as.POSIXct(informacion_ero[['FechaF']], tz = "UTC"), tz = "America/Bogota", usetz = FALSE)
    })

    output$fdescubrimiento_actual <- renderText({
      format(as.POSIXct(informacion_ero[['FechaD']], tz = "UTC"), tz = "America/Bogota", usetz = FALSE)
    })

    output$linea1_ero_actual <- renderText({
      informacion_ero[['Linea1']]
    })

    output$linea2_ero_actual <- renderText({
      informacion_ero[['Linea2']]
    })

    output$id_macro_ero_actual <- renderText({
      ID = informacion_ero[['Proceso']]
      fila = which(organigrama$ID_Subproceso == ID)
      SUB = organigrama[fila, 'ID_Macroproceso']
    })

    output$id_proceso_ero_actual <- renderText({
      ID = informacion_ero[['Proceso']]
      fila = which(organigrama$ID_Subproceso == ID)
      SUB = organigrama[fila, 'ID_Proceso']
    })

    output$subproceso_ero_actual <- renderText({
      informacion_ero[['Proceso']]
    })

    output$descr_ero_actual <- renderUI({
      tags$div(
        style = "white-space: pre-wrap; word-break: break-word;",
        informacion_ero[['Descripcion_Ero']]
      )
    })

    output$prod_usuario_ero_actual <- renderText({
      informacion_ero[['Producto']]
    })

    output$tipo_perdida_actual <- renderText({
      informacion_ero[['TipoPerdida']]
    })

    output$fecha_registro_actual <- renderText({
      informacion_ero[['FechaRegistro']]
    })

    output$divisa_actual_ero <- renderText({
      informacion_ero[['Divisa']]
    })

    output$cuantia_bruta <- renderText({
      informacion_ero[['QBruta']]
    })

    output$recuperacion_ero_actual <- renderText({
      informacion_ero[['Recup']]
    })

    output$fecha_actual_recuperacion <- renderText({
      informacion_ero[['FechaRecup']]
    })

    output$q_seguros_actual <- renderText({
      informacion_ero[['QSeguros']]
    })

    output$q_otros_actual <- renderText({
      informacion_ero[['QOtros']]
    })

    output$departamento_actual <- renderText({
      informacion_ero[['Departamento']]
    })

    output$municipio_actual <- renderText({
      informacion_ero[['Municipio']]
    })

    output$prioridad_actual <- renderText({
      informacion_ero[['Prioridad']]
    })

    output$area_ero_actual <- renderText({
      informacion_ero[['Area']]
    })

    output$canal_ero_actual <- renderText({
      informacion_ero[['Canal']]
    })

    output$riesgo_actual_gestion_eros <- renderText({
      informacion_ero[['Riesgo']]
    })
    
    output$recup_total_ero <- renderText({
      as.numeric(input$cambiar_q_seguros)+as.numeric(input$cambiar_q_otros)
    })
    
    output$pneta_ero <- renderText({
      as.numeric(input$cambiar_qbruta_ero)-(as.numeric(input$cambiar_q_seguros)+as.numeric(input$cambiar_q_otros))
    })
    

  } else if(substr(input$gestor_id_caso,start = 1, stop = 2) == "CC"){

# 3.  Casos de controles ------------------------------------------------------

    informacion_casos <- fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
    
# 3.1. Modificar inputs --------------------------------------------------------

    #Traemos la información pre diligenciada de los controles:
    updateTextInput(session, 'cambiar_nombre_control', value = informacion_casos[['controln']])
    updateSelectInput(session, 'cambiar_colte_clase_control', selected = informacion_casos[['clase']])
    updateSelectInput(session, 'cambiar_colte_tipo_control', selected = informacion_casos[['tipo']])
    updateSelectInput(session, 'cambiar_colte_documentacion_control', selected = informacion_casos[['documentacion']])
    updateTextAreaInput(session, 'cambiar_descripcion_control', value = informacion_casos[['descripcion_c']])
    updateSelectInput(session, 'cambiar_colte_responsable_control', selected = informacion_casos[['responsable']])
    updateSelectInput(session, 'cambiar_colte_complejidad_control', selected = informacion_casos[['complejidad']])
    updateSelectInput(session, 'cambiar_colte_autoevaluacion', selected = informacion_casos[['autoevaluacion']])
    updateNumericInput(session, 'cambiar_control_mitigacion_ocurrencia', value = as.numeric(informacion_casos[['mit_ocurrencia']]))
    updateNumericInput(session, 'cambiar_control_mitigacion_impacto', value = as.numeric(informacion_casos[['mit_impacto']]))
    updateSelectInput(session, 'cambiar_colte_evidencia_control', selected = informacion_casos[['evidencia']])
    updateSelectInput(session, 'cambiar_responsable_control', selected = informacion_casos[['responsable_control']])

## 3.2. Modificar el resumen ---------------------------------------------
    
    output$cc_nombre_actual <- renderText({
      informacion_casos[[17]]
    })
    
    output$cc_clase_control <- renderText({
      informacion_casos[[19]]
    })
    
    output$cc_evidencia_control <- renderText({
      informacion_casos[[25]]
    })
    
    output$cc_tipo_control <- renderText({
      informacion_casos[[20]]
    })
    
    output$cc_doc_control <- renderText({
      informacion_casos[[21]]
    })
    
    output$cc_responsable_control <- renderText({
      informacion_casos[[22]]
    })
    
    output$cc_complejidad_control <- renderText({
      informacion_casos[[23]]
    })
    output$cc_autoevaluacion_control <- renderText({
      informacion_casos[[24]]
    })
    output$cc_mit_ocurrencia <- renderText({
      informacion_casos[[27]]
    })
    output$cc_mit_impacto <- renderText({
      informacion_casos[[28]]
    })
    output$cc_descripcion_control_actual <- renderText({
      informacion_casos[[18]]
    })
    
    output$responsable_del_control <- renderText({
      informacion_casos[[31]]
    })
    
  }


})



# Código pendiente por asignar --------------------------------------------



###Información Actual EROS-----

### Información Asociación Controles Actuales ----

informacion_caso_seleccionado = reactive({
  req(input$gestor_id_caso)
  fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
})

output$ac_nombre_actual <- renderText({
  informacion_caso_seleccionado()[[17]]
})

output$ac_clase_control <- renderText({
  informacion_caso_seleccionado()[[19]]
})

output$ac_evidencia_control <- renderText({
  informacion_caso_seleccionado()[[25]]
})

output$ac_tipo_control <- renderText({
  informacion_caso_seleccionado()[[20]]
})

output$ac_doc_control <- renderText({
  informacion_caso_seleccionado()[[21]]
})

output$ac_responsable_control <- renderText({
  informacion_caso_seleccionado()[[22]]
})

output$ac_complejidad_control <- renderText({
  informacion_caso_seleccionado()[[23]]
})
output$ac_autoevaluacion_control <- renderText({
  informacion_caso_seleccionado()[[24]]
})
output$ac_mit_ocurrencia <- renderText({
  informacion_caso_seleccionado()[[27]]
})
output$ac_mit_impacto <- renderText({
  informacion_caso_seleccionado()[[28]]
})
output$ac_descripcion_control_actual <- renderText({
  informacion_caso_seleccionado()[[18]]
})



##############
output$ac_gestor_id_riesgo_activo <- renderText({
  informacion_caso_seleccionado()[[1]]
})

output$ac_gestor_id_materializado_activo <- renderText({
  informacion_caso_seleccionado()[[2]]
})

output$ac_gestor_tipo_riesgo <- renderText({
  informacion_caso_seleccionado()[[3]]#Revisar.
})

output$ac_subproceso_activo <- renderText({
  informacion_caso_seleccionado()[[4]]
})

output$ac_responsable_activo <- renderText({
  informacion_caso_seleccionado()[["responsable_r"]]
})


output$ac_impacto_activo_1 <- renderText({
  as.character(informacion_caso_seleccionado()[[10]])
})

output$ac_gestor_desripcion_caso <- renderText({
  as.character(informacion_caso_seleccionado()[[5]])
})

output$ac_agente_generador <- renderText({
  as.character(informacion_caso_seleccionado()[[11]])
})

output$ac_ropera1 <- renderText({
  informacion_caso_seleccionado()[[7]]
})

output$ac_ropera2 <- renderText({
  informacion_caso_seleccionado()[[8]]
})

output$ac_ropera3 <- renderText({
  informacion_caso_seleccionado()[[9]]
})


output$ac_prob_activo <- renderText({
  informacion_caso_seleccionado()[[12]]
})

output$ac_impacto_activo <- renderText({
  informacion_caso_seleccionado()[[13]]
})

output$ac_severidad <- renderText({
  informacion_caso_seleccionado()[[14]]
})

output$ac_nivel_inherente_activo <- renderText({
  informacion_caso_seleccionado()[[15]]
})



output$cambiar_tratamiento_riesgos <- renderText({
  determinar_tratamiento(as.numeric(input$cambiar_probabilidad_riesgo), as.numeric(input$cambiar_impacto_riesgo))
})



#######  Pone por defecto la respuesta anterior
observe({
  
  Evento_de_riesgo_operacional1 = organigrama %>%
    filter(Macroproceso %in% input$cambiar_macro_proceso_asociado)
  
  EDRO_2_choices=as.character(unique(
    Evento_de_riesgo_operacional1$Detalle_Proceso))
  
  updateSelectInput(session,"cambiar_proceso_asociado",choices = EDRO_2_choices)
  
  observe({
    Evento_de_riesgo_operacional2 = organigrama %>%
      filter(Detalle_Proceso %in% input$cambiar_proceso_asociado)
    
    EDRO_3_choices=as.character(unique(
      Evento_de_riesgo_operacional2$Subproceso))
    
    updateSelectInput(session,"cambiar_subproceso_asociado",choices = EDRO_3_choices)
  })
})



observeEvent(input$cambiar_riesgo_casos, {
  risk_class_riesgo = riesgos_colte %>% 
    filter(riesgos_colte$ID_Riesgo_Subproceso == input$cambiar_riesgo_casos)
  
  output$cambiar_ero_operacional1 = renderText(risk_class_riesgo$N1)
  output$cambiar_ero_operacional2 = renderText(risk_class_riesgo$N2)
  output$cambiar_ero_operacional3 = renderText(risk_class_riesgo$N3)
})

