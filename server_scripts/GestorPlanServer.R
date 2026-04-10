# PREGUNTAR PERMISOS

# observeEvent(input$id_plan_accion, {
#   selecciones = casos_por_persona_contabilidad(persona(), organigramaSARO,casos_activos())
#   updateSelectInput(session, 'contabilidad_id_caso', choices = unique(selecciones))
# })

# Actualizar id y ocultar campos ------------------------------------------


observeEvent(input$necesita_plan, {
  if (input$necesita_plan == 'Crear Plan de Acción') {
    shinyjs::show(id = "ingresar_campos")
    shinyjs::hide(id = "seleccionar_plan_accion_box")
  }
  else {
    shinyjs::hide(id = "ingresar_campos")
    shinyjs::show(id = "seleccionar_plan_accion_box")
  }
})

observeEvent(input$tabsetgestor,{
  selecciones = eros()$ID_Ero
  selecciones_pendiente = eros_pendientes() %>% 
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso)))) %>% 
    pull(ID_Caso)
  seleccion = c(unique(selecciones), unique(selecciones_pendiente))
  updateSelectizeInput(session, "eventos_plan_accion", choices = sort(unique(seleccion), decreasing = TRUE), server = TRUE)
})

observeEvent(input$continuidad_plan_accion, {
  if (input$continuidad_plan_accion == "No" | input$continuidad_plan_accion == '') {
    shinyjs::hide(id = "continuidad_text_plan")
  }
  else {
    shinyjs::show(id = "continuidad_text_plan")
  }
})

observeEvent(input$seleccionar_plan_accion, {

  if(!is.null(input$seleccionar_plan_accion) && input$seleccionar_plan_accion != "") {
    shinyjs::show(id = "datos_plan_actual")
    shinyjs::hide(id = "no_hay_plan_accion")
  }
  else {
    shinyjs::show(id = "no_hay_plan_accion")
    shinyjs::hide(id = "datos_plan_actual")
  }
})


# Subir plan --------------------------------------------------------------


observeEvent(input$confirmar_plan, ignoreInit = TRUE, {
  shinyjs::disable("confirmar_plan")
  if (input$desc_plan_accion != "" & input$responsable_plan_accion != "" & input$seguimiento_plan_accion != "" &
      input$area_plan_accion != "" & input$subproceso_plan_accion != "" & input$riesgos_plan_accion != "" & 
      input$causa_plan_accion != "") {
    shinyalert(
      paste0("Esta acción subirá el evento de acción ",fn_nuevo_plan_id(plan_accion_pendiente()), " a la base de Datos. ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) { # Se ejecutará solo si se confirma la acción

          # risk_class_ = riesgos_colte %>%
          #   filter(riesgos_colte$ID_Riesgo_Subproceso == input$riesgo_casos)
          #
          # RON1 = risk_class_$N1
          # RON2 = risk_class_$N2
          # RON3 = risk_class_$N3
          continuidad_text_plan = input$continuidad_text_plan
          
          if(continuidad_text_plan == "No") {
            continuidad_text_plan = NA
          }
          
          planes_accion_pendientes <- data.frame(ID = fn_nuevo_plan_id(plan_accion_pendiente()),
                                                 ERO = paste(input$eventos_plan_accion, collapse = ','),
                                                 FechaRegistro = input$start_plan,
                                                 FechaFin = input$end_plan,
                                                 Objetivo = paste(input$objetivo_plan, collapse = ', '),
                                                 Responsable = input$responsable_plan_accion,
                                                 Seguimiento = input$seguimiento_plan_accion,
                                                 Area = input$area_plan_accion,
                                                 Contcreados = input$controles_creados_plan,
                                                 Contfallados = paste(input$controles_fallos_plan, collapse = ', '),
                                                 Subproceso = input$subproceso_plan_accion,
                                                 Riesgo = input$riesgos_plan_accion,
                                                 Appafectados = input$aplicativos_plan_accion,
                                                 causa = input$causa_plan_accion,
                                                 Descripcion = input$desc_plan_accion,
                                                 Continuidad = continuidad_text_plan)

           dbWriteTable(con_pronus_dg, 'PlanAccionEROS', planes_accion_pendientes, append = TRUE, encoding = 'latin1')

           # Logging: Asignación de plan de acción a evento
           tryCatch({
             log_action(
               conn = con_pronus_dg,
               caso = "Evento",
               id_referencia = input$eventos_plan_accion,
               accion = "asignación de plan de acción",
               detalle_accion = paste0("Asignación de plan de acción al evento ", input$eventos_plan_accion, " - Responsable: ", input$responsable_plan_accion),
               usuario = auth_output()$correo,
               usuario_nombre = persona()
             )
           }, error = function(e) {
             warning(paste("Error al registrar log de asignación de plan de acción:", e$message))
           })

           showNotification("El registro del plan de acción se subió exitosamente")


          updateSelectInput(session, "eventos_plan_accion", selected = '')
          updateSelectInput(session, "objetivo_plan", selected = '')
          updateSelectInput(session, "responsable_plan_accion", selected = '')
          updateSelectInput(session, "subproceso_plan_accion", selected = '')
          updateDateInput(session, "start_plan", value = NA)
          updateDateInput(session, "end_plan", value = NA)
          updateSelectInput(session, "riesgos_plan_accion", selected = '')
          updateSelectInput(session, "seguimiento_plan_accion", selected = '')
          updateSelectInput(session, "area_plan_accion", selected = '')
          updateSelectInput(session, "controles_fallos_plan", selected = '')
          updateSelectInput(session, "continuidad_plan_accion", selected = '')
          updateTextInput(session, "controles_creados_plan", value = '')
          updateTextInput(session, "aplicativos_plan_accion", value = '')
          updateTextInput(session, "causa_plan_accion", value = '')
          updateTextInput(session, "continuidad_text_plan", value = '')
          updateTextAreaInput(session, "desc_plan_accion", value = '')
          

        }
        shinyjs::enable("confirmar_plan")
      }
    )}
  else {
    shinyjs::enable("confirmar_plan")
    if (input$desc_plan_accion == "") {
      shinyalert(
        "Descripción incompleta. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$responsable_plan_accion == "") {
      shinyalert(
        "Responsable no seleccionado. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$seguimiento_plan_accion == "") {
      shinyalert(
        "Seguimiento incompleto. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$area_plan_accion == "") {
      shinyalert(
        "Area incompleta. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$subproceso_plan_accion == "") {
      shinyalert(
        "Subproceso no seleccionado. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$riesgos_plan_accion == "") {
      shinyalert(
        "Riesgos no seleccionados. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
    else if (input$causa_plan_accion == "") {
      shinyalert(
        "Causa incompleta. Por Favor verifique los Campos Obligatorios.",
        type='warning')
    }
  }
})


# Mostrar info plan seleccionado ------------------------------------------


observeEvent(input$necesita_plan,{
  
  if (input$necesita_plan == 'Seleccionar plan de Acción') {
    
    selecciones = sort(plan_accion_seleccionar(plan_accion_pendiente(),persona(),organigramaSARO), decreasing = TRUE)
    updateSelectInput(session, 'seleccionar_plan_accion', choices = unique(selecciones)) 
  }
})
# Crear una versión local de plan_accion_pendiente que se pueda actualizar manualmente
plan_accion_local <- reactiveVal(NULL)

# Inicializar con los datos de la base de datos
observe({
  if(is.null(plan_accion_local())) {
    plan_accion_local(plan_accion_pendiente())
  }
})

# Actualizar cuando cambie plan_accion_pendiente (para nuevos registros)
observe({
  plan_accion_local(plan_accion_pendiente())
})

informacion_plan_seleccionado = reactive({
  req(input$seleccionar_plan_accion)
  # Usar los datos locales que se pueden actualizar manualmente
  datos_plan <- plan_accion_local()
  if(is.null(datos_plan)) {
    datos_plan <- plan_accion_pendiente()
  }
  fn_informacion_plan_accion(input$seleccionar_plan_accion, datos_plan)
})

output$eventos_plan_id_seleccionado <- renderText({
  as.character(informacion_plan_seleccionado()[[1]])
})

output$fecha_registro_plan_seleccionado <- renderText({
  format(informacion_plan_seleccionado()[[2]], "%d/%m/%Y") 
})

output$fecha_registro_plan_finalización <- renderText({
  format(informacion_plan_seleccionado()[[3]], "%d/%m/%Y")
})

output$objetivo_registro_plan <- renderText({
  as.character(informacion_plan_seleccionado()[[4]])
})

output$responsable_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[5]]
})

output$seguimiento_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[6]]
})

output$area_registro_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[7]]
})

output$controles_creados_plan <- renderText({
  informacion_plan_seleccionado()[[8]]
})

output$controles_fallados_plan <- renderText({
  as.character(informacion_plan_seleccionado()[[9]])
})

output$subproceso_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[10]]
})

output$macroproceso_plan_seleccionado <- renderText({
  organigrama %>% 
    filter(Subproceso == informacion_plan_seleccionado()[[10]]) %>% 
    pull(Macroproceso)
})

output$proceso_plan_seleccionado <- renderText({
  organigrama %>% 
    filter(Subproceso == informacion_plan_seleccionado()[[10]]) %>% 
    pull(Detalle_Proceso)
})

output$riesgos_materializados_seleccionado <- renderText({
  informacion_plan_seleccionado()[[11]]
})

output$aplicativos_afectados_seleccionado <- renderText({
  informacion_plan_seleccionado()[[12]]
})

output$causa_evento_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[13]]
})

output$descripcion_plan_seleccionado <- renderText({
  informacion_plan_seleccionado()[[14]]
})

output$afecta_plan_seleccionado <- renderText({
  conti = informacion_plan_seleccionado()[[15]]
  
  if (is.na(conti) | conti == "") {
    conti = "No"
  }
  else {
    conti
  }
})


# CAMBIAR MACROPROCESO PROCESO Y SUBPROCESO ------------------------------------


observeEvent(input$macroproceso_plan_accion,{
  selected_macroproceso <- input$macroproceso_plan_accion
  updated_choices <- organigrama %>% 
    filter(Macroproceso == selected_macroproceso)
  
  respuesta = unique(updated_choices$Detalle_Proceso)
  updateSelectInput(session, "proceso_plan_accion", choices = c(respuesta,''),selected = '')
})


observeEvent(input$proceso_plan_accion,{
  
  selected_proceso <-input$proceso_plan_accion
  update_choices <- organigrama %>%
    filter(Detalle_Proceso == selected_proceso)
  
  respuesta = unique(update_choices$Subproceso)
  updateSelectInput(session, "subproceso_plan_accion", choices = c(respuesta,''),selected = '')
})

# EDITAR PLAN - CAMBIAR MACROPROCESO PROCESO Y SUBPROCESO --------------------

# Variable reactiva para controlar si se están cargando datos iniciales
cargando_datos_iniciales <- reactiveVal(FALSE)

observeEvent(input$edit_macroproceso_plan_accion,{
  # Solo reaccionar si no se están cargando datos iniciales
  if(!cargando_datos_iniciales()) {
    selected_macroproceso <- input$edit_macroproceso_plan_accion
    updated_choices <- organigrama %>% 
      filter(Macroproceso == selected_macroproceso)
    
    respuesta = unique(updated_choices$Detalle_Proceso)
    updateSelectInput(session, "edit_proceso_plan_accion", choices = c(respuesta,''),selected = '')
  }
})

observeEvent(input$edit_proceso_plan_accion,{
  # Solo reaccionar si no se están cargando datos iniciales
  if(!cargando_datos_iniciales()) {
    selected_proceso <-input$edit_proceso_plan_accion
    update_choices <- organigrama %>%
      filter(Detalle_Proceso == selected_proceso)
    
    respuesta = unique(update_choices$Subproceso)
    updateSelectInput(session, "edit_subproceso_plan_accion", choices = c(respuesta,''),selected = '')
  }
})

# CARGAR DATOS CUANDO SE HABILITA EDICIÓN ------------------------------------

observeEvent(input$editar_plan_accion, {
  if(input$editar_plan_accion && !is.null(input$seleccionar_plan_accion) && input$seleccionar_plan_accion != "") {
    # Activar flag de carga de datos iniciales
    cargando_datos_iniciales(TRUE)
    
    info_plan <- informacion_plan_seleccionado()
    
    # Cargar fechas
    updateDateInput(session, "edit_start_plan", value = info_plan[[2]])
    updateDateInput(session, "edit_end_plan", value = info_plan[[3]])
    
    # Cargar objetivo (separar string por comas)
    objetivos_actuales <- unlist(strsplit(as.character(info_plan[[4]]), ", "))
    updateSelectInput(session, "edit_objetivo_plan", selected = objetivos_actuales)
    
    # Cargar responsable, seguimiento, area
    updateSelectInput(session, "edit_responsable_plan_accion", selected = info_plan[[5]])
    updateSelectInput(session, "edit_seguimiento_plan_accion", selected = info_plan[[6]])
    updateSelectInput(session, "edit_area_plan_accion", selected = info_plan[[7]])
    
    # Cargar macroproceso, proceso, subproceso con delay para evitar conflictos
    macroproceso_actual <- organigrama %>% 
      filter(Subproceso == info_plan[[10]]) %>% 
      pull(Macroproceso) %>% 
      unique()
    proceso_actual <- organigrama %>% 
      filter(Subproceso == info_plan[[10]]) %>% 
      pull(Detalle_Proceso) %>% 
      unique()
    
    # Cargar macroproceso primero
    updateSelectInput(session, "edit_macroproceso_plan_accion", selected = macroproceso_actual)
    
    # Usar delay para cargar proceso después de que macroproceso actualice las opciones
    shinyjs::delay(100, {
      # Actualizar choices de proceso basado en macroproceso
      updated_choices_proceso <- organigrama %>% 
        filter(Macroproceso == macroproceso_actual) %>%
        pull(Detalle_Proceso) %>%
        unique()
      updateSelectInput(session, "edit_proceso_plan_accion", 
                        choices = c(updated_choices_proceso, ''), 
                        selected = proceso_actual)
      
      # Usar otro delay para cargar subproceso
      shinyjs::delay(100, {
        # Actualizar choices de subproceso basado en proceso
        updated_choices_subproceso <- organigrama %>%
          filter(Detalle_Proceso == proceso_actual) %>%
          pull(Subproceso) %>%
          unique()
        updateSelectInput(session, "edit_subproceso_plan_accion", 
                          choices = c(updated_choices_subproceso, ''), 
                          selected = info_plan[[10]])
        
        # Desactivar flag después de completar la carga
        shinyjs::delay(50, {
          cargando_datos_iniciales(FALSE)
        })
      })
    })
    
    # Cargar riesgos, aplicativos, causa
    updateSelectInput(session, "edit_riesgos_plan_accion", selected = info_plan[[11]])
    updateTextInput(session, "edit_aplicativos_plan_accion", value = info_plan[[12]])
    updateTextInput(session, "edit_causa_plan_accion", value = info_plan[[13]])
    
    # Cargar controles
    updateTextInput(session, "edit_controles_creados_plan", value = info_plan[[8]])
    controles_fallados <- unlist(strsplit(as.character(info_plan[[9]]), ", "))
    updateSelectInput(session, "edit_controles_fallos_plan", selected = controles_fallados)
    
    # Cargar continuidad
    continuidad_actual <- if(is.na(info_plan[[15]]) || info_plan[[15]] == "") "No" else "Sí"
    updateSelectInput(session, "edit_continuidad_plan_accion", selected = continuidad_actual)
    
    # Cargar descripción
    updateTextAreaInput(session, "edit_desc_plan_accion", value = info_plan[[14]])
  }
})

# ACTUALIZAR PLAN DE ACCIÓN --------------------------------------------------

observeEvent(input$actualizar_plan, ignoreInit = TRUE, {
  shinyjs::disable("actualizar_plan")
  
  # Verificar que el usuario sea personal SARO
  if (!(persona() %in% organigramaSARO$NOMBRE)) {
    shinyalert("No tiene permisos para editar planes de acción. Solo el personal SARO puede realizar esta acción.", type = "error")
    shinyjs::enable("actualizar_plan")
    return()
  }
  
  if (input$edit_desc_plan_accion != "" & input$edit_responsable_plan_accion != "" & 
      input$edit_seguimiento_plan_accion != "" & input$edit_area_plan_accion != "" & 
      input$edit_subproceso_plan_accion != "" & input$edit_riesgos_plan_accion != "" & 
      input$edit_causa_plan_accion != "") {
    
    shinyalert(
      paste0("Esta acción actualizará el plan de acción ", input$seleccionar_plan_accion, ". ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Actualizar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          # Preparar datos para actualización
          continuidad_text_plan = if(input$edit_continuidad_plan_accion == "No") NA else input$edit_continuidad_plan_accion
          
          # Actualizar usando UPDATE con parámetros seguros
          tryCatch({
            # Escapar comillas simples en los valores de texto
            escape_sql <- function(x) {
              if(is.null(x) || is.na(x)) return("NULL")
              if(is.character(x)) {
                return(paste0("'", gsub("'", "''", x), "'"))
              }
              return(paste0("'", x, "'"))
            }
            
            # Preparar valores
            fecha_registro <- escape_sql(input$edit_start_plan)
            fecha_fin <- escape_sql(input$edit_end_plan)
            objetivo <- escape_sql(paste(input$edit_objetivo_plan, collapse = ', '))
            responsable <- escape_sql(input$edit_responsable_plan_accion)
            seguimiento <- escape_sql(input$edit_seguimiento_plan_accion)
            area <- escape_sql(input$edit_area_plan_accion)
            subproceso <- escape_sql(input$edit_subproceso_plan_accion)
            riesgo <- escape_sql(input$edit_riesgos_plan_accion)
            aplicativos <- escape_sql(input$edit_aplicativos_plan_accion)
            causa <- escape_sql(input$edit_causa_plan_accion)
            controles_creados <- escape_sql(input$edit_controles_creados_plan)
            controles_fallados <- escape_sql(paste(input$edit_controles_fallos_plan, collapse = ', '))
            descripcion <- escape_sql(input$edit_desc_plan_accion)
            continuidad <- if(is.na(continuidad_text_plan)) "NULL" else escape_sql(continuidad_text_plan)
            
            # Obtener el ID real del plan
            plan_info <- plan_accion_pendiente() %>%
              mutate(ERO_split = strsplit(ERO, ",")) %>%
              filter(sapply(ERO_split, function(x) input$seleccionar_plan_accion %in% x))
            
            if(nrow(plan_info) == 0) {
              showNotification("No se encontró el plan de acción", type = "error")
              return()
            }
            
            plan_id_real <- plan_info$ID[1]
            
            # Construir query UPDATE
            query <- paste0("UPDATE PlanAccionEROS SET ",
                           "FechaRegistro = ", fecha_registro, ", ",
                           "FechaFin = ", fecha_fin, ", ",
                           "Objetivo = ", objetivo, ", ",
                           "Responsable = ", responsable, ", ",
                           "Seguimiento = ", seguimiento, ", ",
                           "Area = ", area, ", ",
                           "Subproceso = ", subproceso, ", ",
                           "Riesgo = ", riesgo, ", ",
                           "Appafectados = ", aplicativos, ", ",
                           "causa = ", causa, ", ",
                           "Contcreados = ", controles_creados, ", ",
                           "Contfallados = ", controles_fallados, ", ",
                           "Continuidad = ", continuidad, ", ",
                           "Descripcion = ", descripcion, " ",
                           "WHERE ID = ", plan_id_real)
            
            # Ejecutar UPDATE
            result <- dbExecute(con_pronus_dg, query)

            if(result > 0) {
              showNotification("El plan de acción se actualizó exitosamente", type = "message")

              # Logging: Actualización de plan de acción - detectar qué cambió
              tryCatch({
                # Obtener valores anteriores desde plan_info
                valores_anteriores <- list(
                  FechaRegistro = as.character(plan_info$FechaRegistro[1]),
                  FechaFin = as.character(plan_info$FechaFin[1]),
                  Objetivo = as.character(plan_info$Objetivo[1]),
                  Responsable = as.character(plan_info$Responsable[1]),
                  Seguimiento = as.character(plan_info$Seguimiento[1]),
                  Area = as.character(plan_info$Area[1]),
                  Subproceso = as.character(plan_info$Subproceso[1]),
                  Riesgo = as.character(plan_info$Riesgo[1]),
                  Appafectados = as.character(plan_info$Appafectados[1]),
                  causa = as.character(plan_info$causa[1]),
                  Contcreados = as.character(plan_info$Contcreados[1]),
                  Contfallados = as.character(plan_info$Contfallados[1]),
                  Continuidad = as.character(plan_info$Continuidad[1]),
                  Descripcion = as.character(plan_info$Descripcion[1])
                )

                # Preparar valores nuevos desde inputs
                valores_nuevos <- list(
                  FechaRegistro = as.character(input$edit_start_plan),
                  FechaFin = as.character(input$edit_end_plan),
                  Objetivo = paste(input$edit_objetivo_plan, collapse = ', '),
                  Responsable = input$edit_responsable_plan_accion,
                  Seguimiento = input$edit_seguimiento_plan_accion,
                  Area = input$edit_area_plan_accion,
                  Subproceso = input$edit_subproceso_plan_accion,
                  Riesgo = input$edit_riesgos_plan_accion,
                  Appafectados = input$edit_aplicativos_plan_accion,
                  causa = input$edit_causa_plan_accion,
                  Contcreados = input$edit_controles_creados_plan,
                  Contfallados = paste(input$edit_controles_fallos_plan, collapse = ', '),
                  Continuidad = if(input$edit_continuidad_plan_accion == "No") NA else input$edit_continuidad_plan_accion,
                  Descripcion = input$edit_desc_plan_accion
                )

                # Nombres legibles para los campos
                nombres_campos <- list(
                  FechaRegistro = "Fecha de registro",
                  FechaFin = "Fecha fin",
                  Objetivo = "Objetivo",
                  Responsable = "Responsable",
                  Seguimiento = "Seguimiento",
                  Area = "Área",
                  Subproceso = "Subproceso",
                  Riesgo = "Riesgo",
                  Appafectados = "Aplicativos afectados",
                  causa = "Causa",
                  Contcreados = "Controles creados",
                  Contfallados = "Controles fallados",
                  Continuidad = "Continuidad",
                  Descripcion = "Descripción"
                )

                # Detectar cambios
                cambios <- c()
                for(campo in names(valores_anteriores)) {
                  # Normalizar NA/NULL para comparación
                  valor_ant <- valores_anteriores[[campo]]
                  valor_nuevo <- valores_nuevos[[campo]]

                  if(is.na(valor_ant)) valor_ant <- ""
                  if(is.na(valor_nuevo)) valor_nuevo <- ""
                  if(is.null(valor_ant)) valor_ant <- ""
                  if(is.null(valor_nuevo)) valor_nuevo <- ""

                  # Comparar
                  if(valor_ant != valor_nuevo) {
                    cambios <- c(cambios, paste0(nombres_campos[[campo]], ": ", valor_nuevo))
                  }
                }

                # Generar detalle de acción
                if(length(cambios) > 0) {
                  detalle <- paste0("Modificación del plan de acción del evento ",
                                   input$seleccionar_plan_accion,
                                   ". Campos modificados: ",
                                   paste(cambios, collapse = "; "))
                } else {
                  detalle <- paste0("Modificación del plan de acción del evento ",
                                   input$seleccionar_plan_accion,
                                   " (sin cambios detectados)")
                }

                log_action(
                  conn = con_pronus_dg,
                  caso = "Evento",
                  id_referencia = input$seleccionar_plan_accion,
                  accion = "modificación",
                  detalle_accion = detalle,
                  usuario = auth_output()$correo,
                  usuario_nombre = persona()
                )
              }, error = function(e) {
                warning(paste("Error al registrar log de actualización de plan de acción:", e$message))
              })

              # Actualizar inmediatamente los datos locales con los nuevos valores
              tryCatch({
                # Obtener los datos actualizados directamente de la base de datos
                datos_actualizados <- dbReadTable(con_pronus_dg, "PlanAccionEROS")
                plan_accion_local(datos_actualizados)
                
                # También incrementar el trigger para asegurar la actualización en reportería
                plan_actualizado_trigger(plan_actualizado_trigger() + 1)
                
              }, error = function(e) {
                print(paste("Error al actualizar datos locales:", e$message))
              })
              
              # Deshabilitar edición
              updateCheckboxInput(session, "editar_plan_accion", value = FALSE)
            } else {
              showNotification("No se encontró el registro para actualizar", type = "warning")
            }
            
          }, error = function(e) {
            showNotification(paste("Error al actualizar:", e$message), type = "error")
            print(paste("Error en actualización:", e$message))
            print(paste("Query que falló:", query))
          })
        }
        shinyjs::enable("actualizar_plan")
      }
    )
  }
  else {
    shinyjs::enable("actualizar_plan")
    if (input$edit_desc_plan_accion == "") {
      shinyalert("Descripción incompleta. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_responsable_plan_accion == "") {
      shinyalert("Responsable no seleccionado. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_seguimiento_plan_accion == "") {
      shinyalert("Seguimiento incompleto. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_area_plan_accion == "") {
      shinyalert("Area incompleta. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_subproceso_plan_accion == "") {
      shinyalert("Subproceso no seleccionado. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_riesgos_plan_accion == "") {
      shinyalert("Riesgos no seleccionados. Por favor verifique los campos obligatorios.", type='warning')
    }
    else if (input$edit_causa_plan_accion == "") {
      shinyalert("Causa incompleta. Por favor verifique los campos obligatorios.", type='warning')
    }
  }
})
