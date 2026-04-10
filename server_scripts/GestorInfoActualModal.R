
# Modal -------------------------------------------------------------------

observeEvent(input$gestor_id_caso, {
  
  ## 2.3 Resumen Modal -------------------------------------------------------
  
  
  contabilidad <- fn_conta_eros_individual(eros_pendientes(), input$gestor_id_caso) %>% 
    arrange(Iteracion)
  
  
  output$modal_tipo_perdida <- renderText({

    tipo_perdida = "B"
    if (nrow(contabilidad) == 0) {
      tipo_perdida = 'No Tiene'
    }
    if ("A" %in% contabilidad$TipoPerdida) {
      tipo_perdida = "A"
    }
    tipo_perdida
  })
  
  output$modal_cuentas_PUC <- renderText({
    
    if (nrow(contabilidad) == 0) {
      cuentas_puc = 'No Tiene'
    }
    else {
      cuentas_puc_perdida = paste(na.omit(contabilidad$CuentaPUCperdida), collapse = ", ")
      cuentas_puc_seguros = paste(na.omit(contabilidad$CuentaPUCseguros), collapse = ", ")
      cuentas_puc_otros = paste(na.omit(contabilidad$CuentaPUCotros), collapse = ", ")
      
      cuentas_puc <- paste(cuentas_puc_perdida, cuentas_puc_seguros, cuentas_puc_otros, sep = "\n")
    }
    cuentas_puc
  })
  
  output$modal_perdida_total <- renderText({

    if (nrow(contabilidad) == 0) {
      perdida = 'No Tiene'
    }
    else {
      # Pérdida total = Pérdida Bruta - Reintegros (Seguros + Otros)
      perdida = scales::dollar(as.numeric(tail(contabilidad$`Perdida Neta acumulada`, 1)))
    }
  })
  
  output$caso_registrado_modal <- renderText({
    if (casos_activos() %>% filter(ID_Caso == input$gestor_id_caso) %>% pull(Modificado) == 0) { # No es un caso para modificar
        registro <- eros_pendientes() %>%
          filter(ID_Caso == input$gestor_id_caso) %>%
          filter(Estado == 'Reportado') %>%
          distinct(Usuario) %>%
          pull(Usuario) %>%
          first()
    }
    else {
        registro <- eros_pendientes() %>%
          filter(ID_Caso == input$gestor_id_caso) %>%
          filter(Estado == 'En edición') %>%
          distinct(Usuario) %>%
          pull(Usuario) %>%
          first()
    }
    paste0("<b>Registrado por:</b> ", registro)
  })
  
  ultimo_registro <- eros_pendientes() %>% 
    filter(ID_Caso == input$gestor_id_caso) %>% 
    filter(Iteracion == max(Iteracion)) %>% 
    slice(1)
  
  
  output$gestor_caso_modal <- renderText({
    gestor = ultimo_registro %>% pull(GestorCaso)
    HTML(paste0("<b>Gestor del evento:</b> ", gestor))
  })
  
  output$numero_caso_modal <- renderText({
    id = ultimo_registro %>% 
      pull(ID_Caso) %>% 
      sub(".*-(\\d+)-.*", "\\1", .)
    HTML(paste0("<b>Evento Nro:</b> ", id))
  })
  
  output$Fecha_hora_modal <- renderText({
    fecha <- eros_pendientes() %>% 
      filter(ID_Caso == input$gestor_id_caso, Iteracion == 0) %>% 
      slice(1) %>% 
      distinct() %>%
      pull(FechaReportado)
    HTML(paste0("<b>Fecha y hora del Reporte del Evento</b> ", format(as.POSIXct(fecha, tz = "UTC"), tz = "America/Bogota", usetz = FALSE)))
  })
  
  output$Subproceso_modal <- renderText({
    pr = ultimo_registro %>% pull(Proceso)
    sub = organigrama %>% filter(ID_Subproceso == pr) %>% pull(Subproceso)
    HTML(paste0("<b>Subproceso del Riesgo:</b> ", sub))
  })
  
  output$Tipo_Caso_Modal <- renderText({
    tipo = ultimo_registro %>% pull(Tipo)
    HTML(paste0("<b>Tipo:</b> ", tipo))
  })
  
  output$linea1_modal <- renderText({
    linea1 = ultimo_registro %>% pull(Linea1)
    HTML(paste0("<b>Linea operativa nivel 1:</b> ", linea1))
  })
  
  output$linea2_modal <- renderText({
    linea2 = ultimo_registro %>% pull(Linea2)
    HTML(paste0("<b>Linea operativa nivel 2:</b> ", linea2))
  })
  
  output$Departamento_modal <- renderText({
    departamento = ultimo_registro %>% pull(Departamento)
    HTML(paste0("<b>Departamento:</b> ", departamento))
  })
  
  output$Municipio_modal <- renderText({
    mun = ultimo_registro %>% pull(Municipio)
    HTML(paste0("<b>Municipio:</b> ", mun))
  })
  
  output$Estado_final_modal <- renderText({
    estado = ultimo_registro %>% pull(Estado)
    HTML(paste0("<b>Estado:</b> ", estado))
  })
  
  output$Area_modal <- renderText({
    area = ultimo_registro %>% pull(Area)
    HTML(paste0("<b>Area:</b> ", area))
  })
  
  output$Producto_final_modal <- renderText({
    Producto = ultimo_registro %>% pull(Producto)
    HTML(paste0("<b>Producto:</b> ", Producto))
  })
  
  output$Canal_final_modal <- renderText({
    Canal = ultimo_registro %>% pull(Canal)
    HTML(paste0("<b>Canal:</b> ", Canal))
  })
  
  output$men_env_modal <- renderText({
    men = mensajes_ero() %>%
      filter(ID_Caso == input$gestor_id_caso)
    men = nrow(men)
  })


  output$fecha_contable_modal <- renderText({
    FechaR = contabilidad %>% pull(FechaRegistro)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })

  output$fecha_recup_seguros_modal <- renderText({
    FechaR = contabilidad %>% pull(FechaRecuperacion)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })

  output$fecha_recup_otros_modal <- renderText({
    FechaR = contabilidad %>% pull(FechaRecuperacionOtros)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })

  output$usuarios_env_modal <- renderText({
    men = mensajes_ero() %>%
      filter(ID_Caso == input$gestor_id_caso)
    if (nrow(men) == 0) {
      usu = "No hay"
    }
    else {
      usuarios = men %>% pull(Receptor)
      usu = paste(unique(usuarios), collapse  = ", ")
    }
    usu
  })
  
  output$archivos_env_modal <- renderText({
    men <- mensajes_ero() %>%
      filter(ID_Caso == input$gestor_id_caso) %>% 
      filter(!(is.na(Archivo)) & Archivo != '')
    
    if (nrow(men) == 0) {
      archivo <- "No hay"
    } else {
      archivo <- paste("Número de archivos:", nrow(men))
    }
    
    archivo
  })
  
  
  output$fecha_i_modal <- renderText({
    fecha = ultimo_registro %>% pull(FechaI)
    format(as.POSIXct(fecha, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
  })
  
  output$fecha_f_modal <- renderText({
    fecha <- ultimo_registro %>% pull(FechaF)
    format(as.POSIXct(fecha, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
  })
  
  
  output$fecha_d_modal <- renderText({
    fecha <- ultimo_registro %>% pull(FechaD)
    format(as.POSIXct(fecha, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
  })
  
  output$detalle_evento_modal <- renderUI({
    tags$div(
      style = "white-space: pre-wrap; word-break: break-word;",
      ultimo_registro %>%  slice(1) %>% pull(Descripcion_Ero)
    )
  })
  
  output$detalle_riesgo_modal <- renderUI({
    riesgo <- ultimo_registro %>% pull(Riesgo)
    detalle <- riesgos_colte_poll() %>% 
      filter(ID_Riesgo_Subproceso == riesgo) %>% 
      pull(Detalle)
    
    tags$div(
      style = "white-space: pre-wrap; word-break: break-word;",
      detalle
    )
  })
  
  output$tabla_informe_contable_individual_modal <- renderDataTable(
    fn_tabla_conta_modal(eros_pendientes(), input$gestor_id_caso)
  )
  
  output$seguimiento_mensajes_modal <- renderDataTable(
    fn_tabla_seguimiento_modal(mensajes_ero(), input$gestor_id_caso)
  )
  
  output$seguimiento_ERO_modal <- renderDataTable(
    fn_tabla_seguimiento_eros_modal(seguimiento_ero_poll(), input$gestor_id_caso)
  )
  
  output$plan_accion_modal <- renderDataTable(
    fn_tabla_plan_modal(plan_accion_pendiente(), input$gestor_id_caso)
  )
})
