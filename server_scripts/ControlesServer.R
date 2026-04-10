# observeEvent(input$casos_aprobacion,{
#   
# 
#   
# })

# Actualizar info al entrar al modulo -------------------------------------



observeEvent(input$full_page,{
  
  riesgos_colte <- riesgos_colte_poll()
  riesgos_ordenados <- riesgos_colte[
    order(-as.numeric(gsub("R(\\d+).*", "\\1", riesgos_colte$ID_Riesgo_Subproceso)))
    , ]
  
  riesgos_no_aprobados <- casos_pendientes() %>% 
    filter(!(is.na(ID_Riesgo)) & is.na(ID_Control)) %>% 
    distinct(ID_Riesgo, .keep_all = TRUE) %>% 
    mutate(ID_Riesgo = gsub("R", "", ID_Riesgo)) %>% 
    filter(!(ID_Riesgo %in% riesgos_ordenados$ID_Riesgo))
  
  riesgos_combinados <- c(unique(riesgos_ordenados$ID_Riesgo_Subproceso),
                          unique(substr(riesgos_no_aprobados$ID_Caso, 4, nchar(riesgos_no_aprobados$ID_Caso))))
  
  riesgos_combinados_ordenados <- riesgos_combinados[order(-as.numeric(gsub("R(\\d+).*", "\\1", riesgos_combinados)))]
  
  updateSelectInput(session, "alaga_riesgo_asociar", choices = c('', riesgos_combinados_ordenados), selected = '')
  
  controles_colte <- controles_colte_poll() %>%
    mutate(ID_Control = as.numeric(gsub("C", "", ID_Control))) %>%
    arrange(desc(ID_Control))
  
  updateSelectInput(session, "alaga_controles_asociar", choices = c('', unique(controles_colte$ID_Control)), selected = '')
  
  valores_duplicados <- controles_colte$ID_Control[duplicated(controles_colte$ID_Control)]
  updateSelectInput(session, "alaga_controles_desasociar", choices = c('', unique(valores_duplicados)), selected = '')
})


# Actualizar riesgo asociar -----------------------------------------------


observeEvent(input$alaga_controles_asociar,{
  controles_colte <- controles_colte_poll() %>%
    mutate(ID_Control = as.numeric(gsub("C", "", ID_Control))) # Eliminar la "C" y convertir a número
  riesgos_colte = riesgos_colte_poll()
  
  if(input$alaga_controles_asociar != ""){
    updated_choices <- riesgos_no_asociados_control(input$alaga_controles_asociar, controles_colte, riesgos_colte)
    updated_choices_ordenados <- updated_choices[order(-as.numeric(gsub("R(\\d+).*", "\\1", updated_choices)))]
    
    updateSelectInput(session, "c_riesgo_a_asociar", choices = updated_choices_ordenados)
  } else {
    updated_choices <- c('')
    updateSelectInput(session, "c_riesgo_a_asociar", choices = updated_choices, selected = '')
  }
})



# Subir control -----------------------------------------------------------


observeEvent(input$control_upload, ignoreInit = TRUE, {
  shinyjs::disable("control_upload")
  
  controles_colte = controles_colte_poll()
  
  if (input$colte_control_descripcion != "" & input$responsable_control_UI != "" & input$nombre_control != "" & input$alaga_riesgo_asociar != "" & input$colte_clase_control != "" & input$colte_tipo_control != "" & 
      input$colte_documentacion_control != "" & input$colte_responsable_control != "" & input$colte_complejidad_control != "" & input$colte_autoevaluacion != "" & 
      input$colte_evidencia_control != "" & !(is.na(input$control_mitigacion_ocurrencia)) & !(is.na(input$control_mitigacion_impacto))) {
    shinyalert(
      paste0("Esta acción subirá el caso de la creación preliminar del control: ", fn_nuevo_id_control(controles_colte, casos_pendientes())),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) { # Se ejecutará solo si se confirma la acción
          tabla_casos_pendientes <- data.frame(ID_Caso = fn_crear_caso_control(controles_colte, input$alaga_riesgo_asociar, casos_pendientes()),
                                               ID_Riesgo = NA,
                                               Materializado = NA,
                                               Proceso = NA, 
                                               Subproceso = NA,
                                               Detalle = NA,
                                               Responsable = NA,
                                               N1 = NA,
                                               N2 = NA,
                                               N3 = NA,
                                               Tipo_Impacto = NA,
                                               Generador = NA,
                                               Prob_Ocurrencia = NA,
                                               Impacto = NA,
                                               Riesgo_Inherente = NA, 
                                               Severidad = NA,
                                               Tratamiento = NA,
                                               ID_Control = fn_nuevo_id_control(controles_colte, casos_pendientes()),
                                               Controln = iconv(input$nombre_control, from = "UTF-8", to = "ASCII//TRANSLIT"),
                                               Detalle_Control = iconv(input$colte_control_descripcion, from = "UTF-8", to = "ASCII//TRANSLIT"),
                                               Clase_Control = input$colte_clase_control, 
                                               Tipo_Control = input$colte_tipo_control,
                                               Doc_Control = input$colte_documentacion_control,
                                               Resp_Control = input$colte_responsable_control,
                                               Complejidad_Control = input$colte_complejidad_control,
                                               Autoev_Control = input$colte_autoevaluacion,
                                               Evidencia_Aplicacion = input$colte_evidencia_control,
                                               ID_Riesgo_Subproceso = input$alaga_riesgo_asociar,
                                               Mitigacion_Ocurrencia = input$control_mitigacion_ocurrencia,
                                               Mitigacion_Impacto = input$control_mitigacion_impacto,
                                               Iteracion = 0,
                                               Responsable_control = input$responsable_control_UI)
          
          # NUEVA FUNCION
          tabla_gestor <- crear_tabla_gestor_cc_nueva(persona(), input$alaga_riesgo_asociar, casos_pendientes(), input$responsable_control_UI, organigramaCOLTE)

          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')

          # Logging: Creación de control
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Control",
              id_referencia = tabla_casos_pendientes$ID_Control,
              accion = "creación",
              detalle_accion = paste0("Creación de control preliminar ", tabla_casos_pendientes$ID_Control, " asociado al riesgo ", input$alaga_riesgo_asociar, " - Caso: ", tabla_casos_pendientes$ID_Caso),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de creación de control:", e$message))
          })

          updateSelectInput(session, "alaga_riesgo_asociar", selected = '')
          updateSelectInput(session, "responsable_control_UI", selected = '')
          updateTextInput(session, "nombre_control", value = '')
          updateTextAreaInput(session, "colte_control_descripcion", value = '')
          updateSelectInput(session, "colte_clase_control", selected = '')
          updateSelectInput(session, "colte_tipo_control", selected = '')
          updateSelectInput(session, "colte_documentacion_control", selected = '')
          updateSelectInput(session, "colte_responsable_control", selected = '')
          updateSelectInput(session, "colte_complejidad_control", selected = '')
          updateSelectInput(session, "colte_autoevaluacion", selected = '')
          updateSelectInput(session, "colte_evidencia_control", selected = '')
          updateNumericInput(session, "control_mitigacion_ocurrencia", value = NA)
          updateNumericInput(session, "control_mitigacion_impacto", value = NA)
        }
        shinyjs::enable("control_upload")
        
        
        ## Correo --------------------------------------------------------------
        
        
        lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
        
        correo1 = lista_correos$correo1
        correo2 = lista_correos$correo2
        correo_director = lista_correos$director
        
        
        # email <- envelope() %>%
        #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
        #   #to("nikolas.santacruz@pronus.co") %>%
        #   to(correo1, correo2, correo_director) %>%
        #   subject(paste0("Creación control ", tabla_casos_pendientes$ID_Control)) %>%
        #   text(paste0(
        #     "Buen día.\n\n",
        #     "Se confirma la creación del control ", tabla_casos_pendientes$ID_Caso,
        #     " con la siguiente descripción:\n", tabla_casos_pendientes$Detalle_Control, "\n",
        #     "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
        #     " atributos y proceder a aprobarlo o emitir sus observaciones al correo",
        #     " CoordinacionEquipoSARO@coltefinanciera.co.\n\n",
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
    shinyjs::enable("control_upload")
    if (nchar(input$colte_control_descripcion) > 5000) {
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


# Información asociar control ---------------------------------------------


informacion_control_seleccionadio = reactive({
  req(input$alaga_controles_asociar)
  fn_informacion_control(as.numeric(input$alaga_controles_asociar), controles_colte)
})

output$colte_nombre_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[["controln"]]
  }
})

output$colte_clase_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[3]]
  }
})

output$colte_tipo_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[4]]
  }
})
output$colte_documentacion_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[5]]
  }
})
output$colte_responsable_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[6]]
  }
})
output$colte_descripcion_control = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[2]]
  }
})
output$colte_complejidad_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[7]]
  }
})
output$colte_autoev_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[8]]
  }
})
output$colte_evidencia_control_ui = renderText({
  if (input$alaga_controles_asociar == ''){
    ''
  }
  else {
    informacion_control_seleccionadio()[[9]]
  }
})



# Información riesgo seleccionado -----------------------------------------


informacion_riesgo_seleccionado = reactive({
  req(input$c_riesgo_a_asociar)
  fn_informacion_riesgo(input$c_riesgo_a_asociar,riesgos_colte_poll())
})

output$alaga_control_id_proceso = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[1]]
  }
  
})
output$alaga_control_tipo_riesgo = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[2]]
  }

})

output$alaga_control_descripcion_riesgo = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[3]]
  }

})

output$alaga_control_pi = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[4]]
  }
  
})

output$alaga_control_ii = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[5]]
  }

})

output$alaga_control_ni = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[6]]
  }

})

output$alaga_control_nivel = renderText({
  
  if (input$c_riesgo_a_asociar == ''){
    ''
  } else{
    informacion_riesgo_seleccionado()[[7]]
  }

})

output$alaga_control_putaje = renderText({
  
  if(input$colte_tipo_control == "" | input$colte_clase_control == "" | input$colte_documentacion_control == "" | input$colte_evidencia_control == "" | input$colte_complejidad_control == "" | input$colte_autoevaluacion == "" | input$colte_responsable_control == ""){
    "Faltan datos por registrar"
  }else {
    fn_calificacion_control(input$colte_tipo_control, input$colte_clase_control, input$colte_documentacion_control,
                            input$colte_evidencia_control, input$colte_complejidad_control,input$colte_autoevaluacion, 
                            input$colte_responsable_control)
  }
})

output$persona2 = renderText({ 
  paste("¡Bienvenid@:",persona(), "al Módulo de Controles!", sep = " ")
})


observeEvent(input$alaga_controles_asociar, {
  if(input$alaga_controles_asociar == '') {
    shinyjs::hide("asociar_controles_box")
  }
  else {
    shinyjs::show("asociar_controles_box")
  }
})

# Mitigacion limite -------------------------------------------------------



observeEvent(input$control_mitigacion_ocurrencia, {
  if(!is.na(input$control_mitigacion_ocurrencia)) {
    if(input$control_mitigacion_ocurrencia != 0) {
      updateNumericInput(session, "control_mitigacion_impacto", label = 'Mitigación Impacto', value = 0)
    }
    if (input$control_mitigacion_ocurrencia < 0 | input$control_mitigacion_ocurrencia > 100) {
      updateNumericInput(session, "control_mitigacion_ocurrencia", label = 'Mitigación Ocurrencia', value = 0)
    }
  }
}
)

observeEvent(input$control_mitigacion_impacto, {
  if(!is.na(input$control_mitigacion_impacto)) {
    if(input$control_mitigacion_impacto != 0) {
      updateNumericInput(session, "control_mitigacion_ocurrencia", label = 'Mitigación Ocurrencia', value = 0)
    }
    if (input$control_mitigacion_impacto < 0 | input$control_mitigacion_impacto > 100) {
      updateNumericInput(session, "control_mitigacion_impacto", label = 'Mitigación Impacto', value = 0)
    }
  }
}
)

observeEvent(input$mit_prob_asociacion_control, {
  if(!is.na(input$mit_prob_asociacion_control)) {
    if(input$mit_prob_asociacion_control != 0) {
      updateNumericInput(session, "mit_imp_asociacion_control", label = 'Mitigación Impacto', value = 0)
    }
    if (input$mit_prob_asociacion_control < 0 | input$mit_prob_asociacion_control > 100) {
      updateNumericInput(session, "mit_prob_asociacion_control", label = 'Mitigación Ocurrencia', value = 0)
    }
  }
}
)

observeEvent(input$mit_imp_asociacion_control, {
  if(!is.na(input$mit_imp_asociacion_control)) {
    if(input$mit_imp_asociacion_control != 0) {
      updateNumericInput(session, "mit_prob_asociacion_control", label = 'Mitigación Ocurrencia', value = 0)
    }
    if (input$mit_imp_asociacion_control < 0 | input$mit_imp_asociacion_control > 100) {
      updateNumericInput(session, "mit_imp_asociacion_control", label = 'Mitigación Impacto', value = 0)
    }
  }
}
)

# Proyección cc control ---------------------------------------------------

output$control_riesgo_residual_proy <- renderText({
  if(input$colte_tipo_control == "" | input$colte_clase_control == "" | 
     input$colte_documentacion_control == "" | input$colte_evidencia_control == "" | 
     input$colte_complejidad_control == "" | input$colte_autoevaluacion == "" | 
     input$colte_responsable_control == "" | input$control_mitigacion_ocurrencia == "" |
     input$control_mitigacion_impacto == "" | input$alaga_riesgo_asociar == "" |
     is.na(as.numeric(input$control_mitigacion_ocurrencia)) |
     is.na(as.numeric(input$control_mitigacion_impacto))){
    return("Faltan datos por registrar")
  }
  else {
    # controles_actuales <- controles_colte[controles_colte$ID_Riesgo_Subproceso == "R652-PR-M4-P1-01", ]
    controles_actuales <- controles_colte_poll()[controles_colte_poll()$ID_Riesgo_Subproceso == input$alaga_riesgo_asociar, ]
    
    control_nuevo <- data.frame(
      ID_Riesgo_Subproceso = input$alaga_riesgo_asociar,
      Tipo_Control = input$colte_tipo_control,
      Clase_Control = input$colte_clase_control,
      Doc_Control = input$colte_documentacion_control,
      Evidencia_Aplicacion = input$colte_evidencia_control,
      Complejidad_Control = input$colte_complejidad_control,
      Autoev_Control = input$colte_autoevaluacion,
      Resp_Control = input$colte_responsable_control,
      Mitigacion_Ocurrencia = as.numeric(input$control_mitigacion_ocurrencia),
      Mitigacion_Impacto = as.numeric(input$control_mitigacion_impacto)
    )
    
    todos_controles <- bind_rows(controles_actuales, control_nuevo)
    
    riesgos_proj <- fn_calificacion_controles_alaga2(todos_controles, riesgos_colte_poll(), casos_pendientes())
    
    riesgo_especifico <- riesgos_proj %>%
      filter(ID_Riesgo_Subproceso == input$alaga_riesgo_asociar)
    
    texto <- paste0(
      round(riesgo_especifico$Riesgo_Residual, 2)
    )
    
    return(texto) 
  }
})


# Subir asociar control ---------------------------------------------------


observeEvent(input$control_asociar_upload, ignoreInit = TRUE, {
  shinyjs::disable("control_asociar_upload")
  
  if (input$alaga_controles_asociar != "" & input$c_riesgo_a_asociar != "" & input$asociar_control_responsable != "" &
      !(is.na(input$mit_prob_asociacion_control)) &
      !(is.na(input$mit_imp_asociacion_control))) {
    tabla_controles = controles_colte[controles_colte$ID_Riesgo_Subproceso == input$c_riesgo_a_asociar, ]

    # Filtrar filas con ID_Control NA (filas corruptas)
    tabla_controles = tabla_controles[!is.na(tabla_controles$ID_Control), ]

    if (nrow(tabla_controles) != 0) {
      puntajes <- list()

      mitigacion_ocurrencia_acumulado <- 0
      mitigacion_impacto_acumulado <- 0

      for (i in 1:nrow(tabla_controles)) {

        puntaje <- as.numeric(fn_calificacion_control(
          tabla_controles[i, "Tipo_Control"],
          tabla_controles[i, "Clase_Control"],
          tabla_controles[i, "Doc_Control"],
          tabla_controles[i, "Evidencia_Aplicacion"],
          tabla_controles[i, "Complejidad_Control"],
          tabla_controles[i, "Autoev_Control"],
          tabla_controles[i, "Resp_Control"]
        )) / 100
        # Agregar el puntaje a la lista
        
        mitigacion_ocurrencia <- as.numeric(tabla_controles[i, "Mitigacion_Ocurrencia"])
        mitigacion_impacto <- as.numeric(tabla_controles[i, "Mitigacion_Impacto"])
        
      
        mitigacion_ocurrencia_acumulado <- mitigacion_ocurrencia_acumulado + 
          (mitigacion_ocurrencia * puntaje)
        
        
        mitigacion_impacto_acumulado <- mitigacion_impacto_acumulado + 
          (mitigacion_impacto * puntaje)
      }
  
      # Puntaje del control a asociar
      lista = fn_informacion_control(as.numeric(input$alaga_controles_asociar), controles_colte)

      puntaje_control_actual = as.numeric(fn_calificacion_control(
        lista[[4]],
        lista[[3]],
        lista[[5]],
        lista[[9]],
        lista[[7]],
        lista[[8]],
        lista[[6]]
      ))/100

      mitigacion_ocurrencia_acumulado <- mitigacion_ocurrencia_acumulado + as.numeric(input$mit_prob_asociacion_control) * puntaje_control_actual
      mitigacion_impacto_acumulado <- mitigacion_impacto_acumulado + as.numeric(input$mit_imp_asociacion_control) * puntaje_control_actual
      
      mitigacion_ocurrencia_acumulado <- mitigacion_ocurrencia_acumulado / 100
      mitigacion_impacto_acumulado <- mitigacion_impacto_acumulado / 100
      
      if (mitigacion_ocurrencia_acumulado > 1 || mitigacion_impacto_acumulado > 1) {
        shinyjs::enable("control_asociar_upload")
        showNotification("La mitigación acumulada supera el 100%, ingrese un menor valor de mitigación impacto u ocurrencia.", 
                         type = "default", duration = 5)
        return(NULL)
      }
      # if ((mitigacion_ocurrencia_acumulado > .95 & mitigacion_ocurrencia_acumulado < 1) || (mitigacion_impacto_acumulado > .95 & mitigacion_impacto_acumulado < 1)) {
      #   shinyjs::enable("control_asociar_upload")
      #   showNotification("La mitigacion propuesta ya no mitigara más el riesgo.")
      #   return(NULL)
      # }
    }
    shinyalert(
      paste0("Esta acción subirá el caso ", fn_asociar_control(input$alaga_controles_asociar, input$c_riesgo_a_asociar), " a la base de Datos. ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) { # Se ejecutará solo si se confirma la acción
          riesgos_colte = riesgos_colte_poll()
          controles_colte = controles_colte_poll()
          print("Paso al df asociar")
          info_riesgos_asociar = fn_informacion_riesgos_asociar(input$c_riesgo_a_asociar, riesgos_colte)
          info_informacion_control = fn_informacion_control(as.numeric(input$alaga_controles_asociar), controles_colte)
          
          tabla_casos_pendientes <- data.frame(ID_Caso = fn_asociar_control(input$alaga_controles_asociar, input$c_riesgo_a_asociar),###FALTA ESTO IMPORTANTISIMO
                                               ID_Riesgo = info_riesgos_asociar[[1]],
                                               Materializado = info_riesgos_asociar[[2]],
                                               Proceso = info_riesgos_asociar[[3]],
                                               Subproceso = info_riesgos_asociar[[4]],
                                               Detalle = info_riesgos_asociar[[5]],
                                               Responsable = info_riesgos_asociar[["responsable"]],
                                               N1 = info_riesgos_asociar[["n1"]],
                                               N2 = info_riesgos_asociar[["n2"]],
                                               N3 = info_riesgos_asociar[["n3"]],
                                               Tipo_Impacto = info_riesgos_asociar[[10]],
                                               Generador = info_riesgos_asociar[["generador"]],
                                               Prob_Ocurrencia = info_riesgos_asociar[[12]],
                                               Impacto = info_riesgos_asociar[[13]],
                                               Riesgo_Inherente = info_riesgos_asociar[[14]],
                                               Severidad = info_riesgos_asociar[[15]],
                                               Tratamiento = determinar_tratamiento(as.numeric(info_riesgos_asociar[[12]]), as.numeric(info_riesgos_asociar[[13]])),
                                               ID_Control = input$alaga_controles_asociar,
                                               Controln = info_informacion_control[[1]],
                                               Detalle_Control = info_informacion_control[[2]],
                                               Clase_Control = info_informacion_control[[3]],
                                               Tipo_Control = info_informacion_control[[4]],
                                               Doc_Control = info_informacion_control[[5]],
                                               Resp_Control = info_informacion_control[[6]],
                                               Complejidad_Control = info_informacion_control[[7]],
                                               Autoev_Control = info_informacion_control[[8]],
                                               Evidencia_Aplicacion = info_informacion_control[[9]],
                                               ID_Riesgo_Subproceso = input$c_riesgo_a_asociar,
                                               Mitigacion_Ocurrencia = as.numeric(input$mit_prob_asociacion_control),
                                               Mitigacion_Impacto = as.numeric(input$mit_imp_asociacion_control),
                                               Iteracion = 0,
                                               Responsable_control = input$asociar_control_responsable,
                                               RelacionadoCon = info_riesgos_asociar[['relacionado']])
          print("se asocio correcto al df")
          # tabla_gestor <- crear_tabla_gestor_ac(persona(),info_riesgos_asociar[[4]],input$c_riesgo_a_asociar,input$alaga_controles_asociar)
          tabla_gestor <- crear_tabla_gestor_ac_nueva(persona(),input$c_riesgo_a_asociar,input$alaga_controles_asociar, input$asociar_control_responsable, organigramaCOLTE)
          print("Paso la tabla de gestor asociar")
          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')

          # Logging: Asociación de control a riesgo
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Control",
              id_referencia = paste0("C", input$alaga_controles_asociar),
              accion = "asociación",
              detalle_accion = paste0("Asociación del control C", input$alaga_controles_asociar, " al riesgo ", input$c_riesgo_a_asociar, " - Caso: ", tabla_casos_pendientes$ID_Caso),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de asociación de control:", e$message))
          })

          print('se subio a sql')
          updateSelectInput(session, "alaga_controles_asociar", selected = "")
          updateSelectInput(session, "c_riesgo_a_asociar", selected = "")
          updateNumericInput(session, "mit_prob_asociacion_control", value = NA)
          updateNumericInput(session, "mit_imp_asociacion_control", value = NA)
          updateSelectInput(session, "asociar_control_responsable", selected = '')
          
          
          lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
          
          correo1 = lista_correos$correo1
          correo2 = lista_correos$correo2
          correo_director = lista_correos$director
          
          
          # email <- envelope() %>%
          #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
          #   #to("nikolas.santacruz@pronus.co") %>%
          #   to(correo1, correo2, correo_director) %>%
          #   subject(paste0("Creación Asociación del Control ", tabla_casos_pendientes$ID_Control)) %>%
          #   text(paste0(
          #     "Buen día.\n\n",
          #     "Se confirma la asociación del control ", tabla_casos_pendientes$ID_Caso,
          #     " al siguiente riesgo: ", tabla_casos_pendientes$ID_Riesgo_Subproceso, "\n",
          #     "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
          #     " atributos y proceder a aprobarlo o emitir sus observaciones al correo",
          #     " CoordinacionEquipoSARO@coltefinanciera.co.\n\n",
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
        shinyjs::enable("control_asociar_upload")
      }
      
    )}
  
  
  
  
  else {
    shinyjs::enable("control_asociar_upload")
    shinyalert(
    "Hay información Incompleta. Por Favor verifique los Campos Obligatorios. ",
    type='warning')}
})

observeEvent(input$ReinCampoControlAsociar, {
  updateSelectInput(session, "alaga_controles_asociar", selected = "")
  updateSelectInput(session, "c_riesgo_a_asociar", selected = "")
  updateNumericInput(session, "mit_prob_asociacion_control", value = NA)
  updateNumericInput(session, "mit_imp_asociacion_control", value = NA)
  updateSelectInput(session, "asociar_control_responsable", selected = '')
  print(input$alaga_controles_asociar)
})

observeEvent(input$ReinCampoControl, {
  updateSelectInput(session, "alaga_riesgo_asociar", selected = "")
  updateSelectInput(session, "responsable_control_UI", selected = "")
  updateTextInput(session, "nombre_control", value = "")
  updateTextAreaInput(session, "colte_control_descripcion", value = "")
  updateSelectInput(session, "colte_clase_control", selected = "")
  updateSelectInput(session, "colte_tipo_control", selected = "")
  updateSelectInput(session, "colte_documentacion_control", selected = "")
  updateSelectInput(session, "colte_responsable_control", selected = "")
  updateSelectInput(session, "colte_complejidad_control", selected = "")
  updateSelectInput(session, "colte_autoevaluacion", selected = "")
  updateSelectInput(session, "colte_evidencia_control", selected = "")
  updateNumericInput(session, "control_mitigacion_ocurrencia", value = NA)
  updateNumericInput(session, "control_mitigacion_impacto", value = NA)
})



# Proyeccion as control ------------------------------------------------------

output$proyeccion_control <- renderText({
  
  if (input$alaga_controles_asociar != "") {

    tabla_controles = controles_colte_poll()[controles_colte_poll()$ID_Riesgo_Subproceso == input$c_riesgo_a_asociar, ] %>% 
      filter(!is.na(ID_Control))
    if (nrow(tabla_controles) != 0) {
      puntajes <- list()
      mitigacion_ocurrencia_acumulado <- 0
      mitigacion_impacto_acumulado <- 0
      
      for (i in 1:nrow(tabla_controles)) {
        puntaje <- as.numeric(fn_calificacion_control(
          tabla_controles[i, "Tipo_Control"], 
          tabla_controles[i, "Clase_Control"], 
          tabla_controles[i, "Doc_Control"],
          tabla_controles[i, "Evidencia_Aplicacion"],
          tabla_controles[i, "Complejidad_Control"], 
          tabla_controles[i, "Autoev_Control"], 
          tabla_controles[i, "Resp_Control"]
        )) / 100
        # Agregar el puntaje a la lista
        
        mitigacion_ocurrencia <- as.numeric(tabla_controles[i, "Mitigacion_Ocurrencia"])
        mitigacion_impacto <- as.numeric(tabla_controles[i, "Mitigacion_Impacto"])
        
        mitigacion_ocurrencia_acumulado <- mitigacion_ocurrencia_acumulado + 
          (mitigacion_ocurrencia * puntaje)
        
        mitigacion_impacto_acumulado <- mitigacion_impacto_acumulado + 
          (mitigacion_impacto * puntaje)
      }
      # Puntaje del control a asociar
      lista = fn_informacion_control(as.numeric(input$alaga_controles_asociar), controles_colte_poll())
      puntaje_control_actual = as.numeric(fn_calificacion_control(
        lista[[4]], 
        lista[[3]], 
        lista[[5]],
        lista[[9]],
        lista[[7]], 
        lista[[8]], 
        lista[[6]]
      ))/100
      
      mitigacion_ocurrencia_acumulado <- mitigacion_ocurrencia_acumulado + as.numeric(input$mit_prob_asociacion_control) * puntaje_control_actual
      mitigacion_impacto_acumulado <- mitigacion_impacto_acumulado + as.numeric(input$mit_imp_asociacion_control) * puntaje_control_actual
      
      texto <- paste0("Proyección Mitigación:\n",
                      "- Mitigación Ocurrencia: ", round(mitigacion_ocurrencia_acumulado, 2), "%\n",
                      "- Mitigación Impacto: ", round(mitigacion_impacto_acumulado, 2), "%")
      return(texto)
    }
    else {
      texto = paste0("Proyección Mitigación:\n",
                     "- Mitigación Ocurrencia: 0%\n",
                     "- Mitigación Impacto: 0%")
      
      return(texto)
    } 
  }
})


output$riesgo_residual_proyectado <- renderText({
  req(input$alaga_controles_asociar)
  
  # 1. Filtrar controles ya asociados
  # controles_actuales <- controles_colte[controles_colte$ID_Riesgo_Subproceso == "R652-PR-M4-P1-01", ]
  # nuevo <- fn_informacion_control("1380", controles_colte)
  
  controles_actuales <- controles_colte_poll()[controles_colte_poll()$ID_Riesgo_Subproceso == input$c_riesgo_a_asociar, ] %>% 
    filter(!is.na(ID_Control))
  # 2. Obtener datos del nuevo control a asociar
  nuevo <- fn_informacion_control(as.numeric(input$alaga_controles_asociar), controles_colte_poll())
  
  control_nuevo <- data.frame(
    Controln = nuevo[["controln"]],
    ID_Riesgo_Subproceso = input$c_riesgo_a_asociar,
    Tipo_Control = nuevo[[4]],
    Clase_Control = nuevo[[3]],
    Doc_Control = nuevo[[5]],
    Evidencia_Aplicacion = nuevo[[9]],
    Complejidad_Control = nuevo[[7]],
    Autoev_Control = nuevo[[8]],
    Resp_Control = nuevo[[6]],
    Mitigacion_Ocurrencia = as.numeric(input$mit_prob_asociacion_control),
    Mitigacion_Impacto = as.numeric(input$mit_imp_asociacion_control)
  )
  
  # 3. Unir controles existentes con el nuevo
  todos_controles <- bind_rows(controles_actuales, control_nuevo)
  
  # 4. Calcular riesgos residuales proyectados
  riesgos_proj <- fn_calificacion_controles_alaga(todos_controles, riesgos_colte_poll())
  
  # 5. Filtrar el riesgo proyectado específico
  riesgo_especifico <- riesgos_proj %>%
    filter(ID_Riesgo_Subproceso == input$c_riesgo_a_asociar)
  
  # 6. Texto a mostrar
  texto <- paste0(
    "Proyección Riesgo Residual:\n",
    "- Probabilidad Residual: ", round(riesgo_especifico$Probabilidad_Residual, 2), "\n",
    "- Impacto Residual: ", round(riesgo_especifico$Impacto_Residual, 2), "\n",
    "- Riesgo Residual: ", round(riesgo_especifico$Riesgo_Residual, 2)
  )
  
  return(texto)
})


# Desasociar --------------------------------------------------------------


## Actualizar Riesgo desasociar --------------------------------------------


observeEvent(input$alaga_controles_desasociar, {
  riesgos = controles_colte_poll() %>% 
    filter(ID_Control == input$alaga_controles_desasociar) %>% 
    pull(ID_Riesgo_Subproceso)
  
  updateSelectInput(session, "riesgo_otro_asociar", choices = c('',unique(riesgos)), selected = '')
})



## Subir desasociar --------------------------------------------------------



observeEvent(input$control_desasociar_upload, {
  shinyjs::disable("control_desasociar_upload")
  
  controles_colte = controles_colte_poll()
  
  if (input$alaga_controles_desasociar != "" & input$riesgo_otro_asociar != "") {
    shinyalert(
      paste0("Esta acción desasociara el control ", input$alaga_controles_desasociar, " para el riesgo ", input$riesgo_otro_asociar),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          id_control <- input$alaga_controles_desasociar
          id_riesgo_sub <- input$riesgo_otro_asociar
          fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
          
          query_delete <- glue::glue_sql("
  DELETE FROM Controles1 WHERE ID_Control = {id_control} AND ID_Riesgo_Subproceso = {id_riesgo_sub}
", .con = con_pronus_dg)
          query_update <- glue::glue_sql("
  UPDATE Riesgos1
      SET
        fecha_modificacion = {fecha_mod}
      WHERE
        ID_Riesgo_Subproceso = {id_riesgo_sub}
", .con = con_pronus_dg)
          
          DBI::dbExecute(con_pronus_dg, query_delete)
          DBI::dbExecute(con_pronus_dg, query_update)

          # Logging: Desasociación de control de riesgo
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Control",
              id_referencia = paste0("C", id_control),
              accion = "desasociación",
              detalle_accion = paste0("Desasociación del control C", id_control, " del riesgo ", id_riesgo_sub),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de desasociación de control:", e$message))
          })

          updateSelectInput(session, "alaga_controles_desasociar", selected = '')
          updateSelectInput(session, "riesgo_otro_asociar", selected = '')
        }
        shinyjs::enable("control_desasociar_upload")
        
        
        ## Correo --------------------------------------------------------------
        
        
        correo_director <- organigramaSARO %>% 
          filter(DIRECTOR == 1) %>% 
          pull(CORREO) %>% 
          trimws()
        
        correo_radicador <- organigramaCOLTE %>% 
          mutate(NOMBRE = toupper(NOMBRE)) %>% 
          filter(NOMBRE == toupper(persona())) %>% 
          pull(CORREO) %>% 
          trimws()
        
        email <- envelope() %>%
          from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
          #to("nikolas.santacruz@pronus.co") %>%
          to(correo_director, correo_radicador) %>%
          subject(paste0("Desasociación del control al riesgo")) %>%
          text(paste0(
            "Buen día.\n\n",
            "Se confirma la correcta desasociación del riesgo ", input$riesgo_otro_asociar,
            " al control ", input$alaga_controles_desasociar, ".\n\n",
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
    )}
  else {
    shinyjs::enable("control_desasociar_upload")
    shinyalert(
      "Hay información Incompleta. Por Favor verifique los Campos Obligatorios.",
      type='warning')}
})

# Activar control ---------------------------------------------------------

observe({
  updateSelectInput(
    session,
    "activar_control_select_general",
    choices = c(unique(controles_inactivos_colte_poll()$ID_Control), ''),
    selected = ''
  )
})




observeEvent(input$activar_control_boton, {
  shinyjs::disable("activar_control_boton")
  # riesgos_inactivos_colte_poll = dbReadTable(con_pronus_dg, "RiesgosInactivos")
  # controles_inactivos_colte_poll = dbReadTable(con_pronus_dg, "ControlesInactivos")

  ## General -----------------------------------------------------------------
  
  if (input$control_general_subproceso == "General") {
    shinyalert(
      size = "s",
      html = TRUE,
      text = htmltools::HTML(paste0(
        "<div>Esta acción activará el control <strong>",
        input$activar_control_select_general,
        "</strong> de forma general.</div>",
        "<div style='font-weight:bold; margin-top:8px;'>
      Recuerde asociar un riesgo al control activado.
    </div>"
      )),
      type = 'info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Enviar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {

                   control_general = controles_inactivos_colte_poll() %>%
                     filter(ID_Control == input$activar_control_select_general) %>%
                     mutate(fecha_modificacion = Sys.time()) %>%
                     rename(fecha_creacion = Fecha_creacion,
                            Controln = Nombre_Control) %>%
                     select(ID_Control, Controln, Detalle_Control, Clase_Control, Tipo_Control, Doc_Control,
                            Resp_Control, Complejidad_Control, Autoev_Control, Evidencia_Aplicacion,
                            ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto,
                            Responsable_control, fecha_creacion, fecha_modificacion)

                   riesgo_general = riesgos_inactivos_colte_poll() %>%
                     filter(ID_Riesgo_Subproceso %in% control_general$ID_Riesgo_Subproceso) %>%
                     mutate(ID_Subproceso = sub("^[^-]+-", "", ID_Riesgo_Subproceso)) %>%
                     left_join(organigrama, by = 'ID_Subproceso') %>%
                     mutate(fecha_modificacion = Sys.time()) %>%
                     rename(fecha_creacion = Fecha_creacion) %>%
                     select(ID_Riesgo_Subproceso, ID_Riesgo, Materializado, ID_Macroproceso,
                            Macroproceso, ID_Proceso, Detalle_Proceso, ID_Subproceso,
                            Subproceso, Detalle, N1, N2, N3, Tipo_Impacto, Generador,
                            Prob_Ocurrencia, Impacto, Riesgo_Inherente, Severidad, Tratamiento,
                            RelacionadoCon, Responsable_riesgo, fecha_creacion, fecha_modificacion)

                   dbWriteTable(con_pronus_dg, 'Riesgos1', riesgo_general, append = TRUE, encoding = 'latin1')
                   dbWriteTable(con_pronus_dg, 'Controles1', control_general, append = TRUE, encoding = 'latin1')

                   # Logging: Activación general de control
                   tryCatch({
                     num_riesgos_activados <- length(unique(control_general$ID_Riesgo_Subproceso))
                     log_action(
                       conn = con_pronus_dg,
                       caso = "Control",
                       id_referencia = input$activar_control_select_general,
                       accion = "activación",
                       detalle_accion = paste0("Activación general del control ", input$activar_control_select_general, " en ", num_riesgos_activados, " riesgo(s)"),
                       usuario = auth_output()$correo,
                       usuario_nombre = persona()
                     )
                   }, error = function(e) {
                     warning(paste("Error al registrar log de activación de control:", e$message))
                   })

                   updateSelectInput(session, "activar_control_select_general", selected = '', choices = c(unique(controles_inactivos_colte_poll()$ID_Riesgo), ''))

                   id_control = input$activar_control_select_general

                   query_delete2 <- glue::glue_sql("
            DELETE FROM ControlesInactivos
            WHERE
              ID_Control = {id_control}
          ", .con = con_pronus_dg)

                   query_delete <- glue::glue_sql("
            DELETE FROM RiesgosInactivos
            WHERE
              ID_Riesgo_Subproceso IN ({control_general$ID_Riesgo_Subproceso*})
          ", .con = con_pronus_dg)

                   DBI::dbExecute(con_pronus_dg, query_delete)
                   DBI::dbExecute(con_pronus_dg, query_delete2)

                   showNotification("Control recuperado con exito.", type = "message", duration = 5)
                 }
                 shinyjs::enable("activar_control_boton")
               }
    )
  }
})