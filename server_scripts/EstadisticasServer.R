observeEvent(input$matriz_proceso, {
  if (input$matriz_proceso != 'Todos') {
    opciones1 = organigrama %>% 
      filter(Detalle_Proceso == input$matriz_proceso) %>% 
      pull(Subproceso)
    
    opciones = c(opciones1, "Todos")
  }
  else {
    opciones = c("Todos")
  }
  updateSelectInput(session, "matriz_subproceso", choices = opciones, selected = "Todos")
})



output$matriz_inherente=renderPlotly({
  resultados <- matriz_inherente_LAFT_v2(controles_colte_poll(),riesgos_colte_poll(),input$matriz_subproceso, input$matriz_proceso)
  # resultados <- matriz_riesgo_LAFT(
  #     controles_colte_poll(),
  #     riesgos_colte_poll(),
  #     input$matriz_subproceso,
  #     input$matriz_proceso,
  #     tipo = "inherente"
  #   )
   resultados$grafica
})

output$matriz_residual=renderPlotly({
  resultados <- matriz_residual_LAFT_v2(controles_colte_poll(),riesgos_colte_poll(),input$matriz_subproceso, input$matriz_proceso)
  # resultados <- matriz_riesgo_LAFT(
  #   controles_colte_poll(),
  #   riesgos_colte_poll(),
  #   input$matriz_subproceso,
  #   input$matriz_proceso,
  #   tipo = "residual"
  # )
   resultados$grafica
})

# DESCARGAR MATRIZ -

output$downloadMatrix <- downloadHandler(
  filename = function() {
    paste("MATRIZ_RIESGOS-", input$matriz_proceso, "-",input$matriz_subproceso, ".xlsx", sep = "")
  },
  content = function(file) {
    show('loading_message_residual_inh')
    # Inherente
    resultados_inherente <- matriz_inherente_LAFT_v2(controles_colte_poll(),riesgos_colte_poll(),input$matriz_subproceso, input$matriz_proceso)
    matriz_inherente <- resultados_inherente$tabla_matriz
    
    # Residual
    resultados_residual <- matriz_residual_LAFT_v2(controles_colte_poll(),riesgos_colte_poll(),input$matriz_subproceso, input$matriz_proceso)
    matriz_residual <- resultados_residual$tabla_matriz
    
    
    columnas_blancas <- data.frame(matrix(ncol = 3, nrow = nrow(matriz_inherente)))
    colnames(columnas_blancas) <- c("-", "-", "-")
    df_matriz_final <- cbind(matriz_inherente, columnas_blancas, matriz_residual)

    # Crear el workbook
    wb <- createWorkbook()
    addWorksheet(wb, "Matriz de Riesgo")

    # Definir estilos
    style_rojo <- createStyle(fgFill = "#FF0000")
    style_naranja <- createStyle(fgFill = "#FFC000")
    style_amarillo <- createStyle(fgFill = "#FFFF00")
    style_verde <- createStyle(fgFill = "#92D050")

    # Escribir los datos
    writeData(wb, "Matriz de Riesgo", df_matriz_final)

    # Amarillo
    addStyle(wb, "Matriz de Riesgo", style = style_amarillo, rows = 2:4, cols = c(2, 11), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_amarillo, rows = 4:5, cols = c(3, 12), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_amarillo, rows = 5:6, cols = c(4, 13), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_amarillo, rows = 6, cols = c(5, 6, 14, 15), gridExpand = TRUE)

    # Verde
    addStyle(wb, "Matriz de Riesgo", style = style_verde, rows = 5:6, cols = c(2, 11), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_verde, rows = 6, cols = c(3, 12), gridExpand = TRUE)

    # Naranja
    addStyle(wb, "Matriz de Riesgo", style = style_naranja, rows = 2:3, cols = c(3, 12), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_naranja, rows = 3:4, cols = c(4, 13), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_naranja, rows = 4:5, cols = c(5, 14), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_naranja, rows = 5, cols = c(6, 15), gridExpand = TRUE)

    # Rojo
    addStyle(wb, "Matriz de Riesgo", style = style_rojo, rows = 2, cols = c(4, 13), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_rojo, rows = 2:3, cols = c(5, 14), gridExpand = TRUE)
    addStyle(wb, "Matriz de Riesgo", style = style_rojo, rows = 2:4, cols = c(6, 15), gridExpand = TRUE)

    # Guardar el archivo
    saveWorkbook(wb, file, overwrite = TRUE)
    hide('loading_message_residual_inh')
  }
)

# Tablas aparte

tabla_reactiva_riesgos_server_ED <- reactive({
  if (input$riesgos_activos_inactivos == "Activos") {
    riesgos = riesgos_colte_poll()
    controles = controles_colte_poll()
    string = 'Activo'
  } else {
    riesgos = riesgos_inactivos_colte_poll()
    controles = controles_inactivos_colte_poll()
    string = 'Inactivo'
  }
  
  tabla_reactiva_riesgos(riesgos, controles, string)
})

tabla_reactiva_controles_server_ED <- reactive({
  if (input$riesgos_activos_inactivos == "Activos") {
    controles = controles_colte_poll() %>% 
      mutate(
        fecha_creacion = format(as.POSIXct(fecha_creacion, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"),
        fecha_modificacion = format(as.POSIXct(fecha_modificacion, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
      ) %>% 
      rename("Fecha Creación" = fecha_creacion,
             "Fecha Modificación" = fecha_modificacion)
  } else {
    controles = controles_inactivos_colte_poll() %>% 
      mutate(
        Fecha_inactivacion = format(as.POSIXct(Fecha_inactivacion, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"),
        Fecha_creacion = format(as.POSIXct(Fecha_creacion, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
      ) %>% 
      rename(Controln = Nombre_Control,
             "Fecha Inactivación" = Fecha_inactivacion,
             "Fecha Creación" = Fecha_creacion)
  }
  controles
})

# TABLA DE RIESGOS ----------------------------------------------------------------------------


output$tabla_riesgos_ed <- renderReactable({
  #print(colnames(tabla_reactiva_riesgos_server_ED()))
  reactable(
    tabla_reactiva_riesgos_server_ED()[,c("ID_Riesgo_Subproceso", "Materializado", "Prob_Ocurrencia", "Impacto",
                                      "Riesgo_Inherente", "Probabilidad_Residual", "Impacto_Residual","Riesgo_Residual")],
    fullWidth = TRUE,
    width = "auto",
    filterable = TRUE,
    # resizable = TRUE,
    showPageSizeOptions = TRUE,
    onClick = "expand",
    # highlight = TRUE,
    height = "auto",
    columns = list(
      ID_Riesgo_Subproceso = colDef(name = "ID Riesgo Subproceso", align = "center"),
      Materializado = colDef(name = "Materializado", align = "center"),
      Prob_Ocurrencia = colDef(name = "Prob Inherente", align = "center"),
      Impacto = colDef(name = "Impacto Inherente", align = "center"),
      Riesgo_Inherente = colDef(name = "Riesgo Inherente", align = "center"),
      Probabilidad_Residual = colDef(name="Prob Mitigada"),
      Impacto_Residual = colDef(name = "Impacto Mitigado", align = "center"),
      Riesgo_Residual = colDef(name = "Riesgo Residual", align = "center")
    ),
    details = function(index){
      # Obtener el ID del riesgo seleccionado
      id_riesgo <- tabla_reactiva_riesgos_server_ED()$ID_Riesgo_Subproceso[index]
      # Filtrar los controles asociados a ese riesgo
      
      tabla_controles <- tabla_reactiva_controles_server_ED() %>%
        filter(ID_Riesgo_Subproceso == id_riesgo) %>% 
        filter(!is.na(ID_Control) & ID_Control != "")

      fluidPage(
        fluidRow(h3("Descripción del Riesgo"), align = 'center'),
        fluidRow(p(tabla_reactiva_riesgos_server_ED()[index,"Detalle"][[1]]), align = 'center'),
        fluidRow(h3('Controles: '), align = 'center'),
        fluidRow(p(paste0("Este riesgo tiene asociados ", nrow(tabla_controles), " controles.")), align = 'center'),
        fluidRow(reactable(tabla_controles[, c("ID_Control","Controln","Clase_Control","Tipo_Control",
                                               "Doc_Control","Resp_Control","Complejidad_Control","Autoev_Control")],
                           fullWidth = TRUE,
                           width = "auto",
                           filterable = FALSE,
                           # resizable = TRUE,
                           showPageSizeOptions = TRUE,
                           onClick = "expand",
                           # highlight = TRUE,
                           height = "auto",
                           columns = list(
                             ID_Control = colDef(name = "ID", align = 'center'),
                             Controln = colDef(name = "Control", align = 'center'),
                             Clase_Control = colDef(name = "Clase", align = 'center'),
                             Tipo_Control = colDef(name = "Tipo", align = 'center'),
                             Doc_Control = colDef(name = "Documentación", align = 'center'),
                             Resp_Control = colDef(name = "Responsable", align = 'center'),
                             Complejidad_Control = colDef(name = "Complejidad", align = 'center'),
                             Autoev_Control = colDef(name = "Autoevaluación", align = 'center')
                           )
        ), align = 'center'),
      )
    }
  )
})

# TABLA DE CONTROLES -------------------------------------------------------------

output$tabla_controles <- renderReactable({
  controles_colte = tabla_reactiva_controles_server_ED()

  controles_ordenados <- controles_colte %>%
    mutate(ID_Control = as.numeric(gsub("C", "", ID_Control)),
           ) %>%
    arrange(ID_Control) %>%
    select(-Detalle_Control, -Mitigacion_Ocurrencia, -Mitigacion_Impacto, -Responsable_control)
  
  reactable(
    controles_ordenados,
    width = "auto",
    filterable = TRUE,
    # resizable = TRUE,
    showPageSizeOptions = TRUE,
    onClick = "expand",
    # highlight = TRUE,
    height = "auto",
    columns = list(
      ID_Control = colDef(name = "ID Control"),
      Controln = colDef(name = "Control"),
      Clase_Control = colDef(name = "Clase"),
      Tipo_Control = colDef(name = "Tipo"),
      Doc_Control = colDef(name = "Documentación"),
      Resp_Control = colDef(name = "Responsable"),
      Complejidad_Control = colDef(name = "Complejidad"),
      Autoev_Control =colDef(name = "Autoevaluación"),
      Evidencia_Aplicacion =colDef(name = "Evidencia"),
      ID_Riesgo_Subproceso =colDef(name = "ID Riesgo Subproceso")
    )
  )
})

# TABLA DE PROCESOS -----------------------------------------------------------------

output$tabla_procesos <- renderReactable({
  reactable(
    organigrama %>% 
      select(Macroproceso) %>% 
      unique(),
    fullWidth = TRUE,
    width = "auto",
    filterable = TRUE,
    # resizable = TRUE,
    showPageSizeOptions = TRUE,
    onClick = "expand",
    # highlight = TRUE,
    height = "auto",
    columns = list(
      Macroproceso = colDef(name = "ID Macroproceso", align = "left")
    ),
    details = function(index1){
      tabla_procesos_filtrada_macro <- organigrama %>%
        filter(Macroproceso == unique(Macroproceso)[index1]) %>%
        select(Macroproceso, ID_Proceso, Detalle_Proceso, ID_Subproceso, Subproceso)
      
      # tabla_procesos_filtrada_macro <- tabla_procesos_filtrada_macro %>%
      #   left_join(
      #     organigrama %>% select(ID_Subproceso, Responsable, Cargo), # Seleccionamos las columnas necesarias
      #     by = "ID_Subproceso"  # Columna en común
      #   )
      fluidPage(
        fluidRow(h3("Procesos asociados"), align = 'center'),
        br(),
        fluidRow(
          reactable(tabla_procesos_filtrada_macro,
                    fullWidth = TRUE,
                    width = "auto",
                    filterable = FALSE,
                    # resizable = TRUE,
                    showPageSizeOptions = TRUE,
                    onClick = "expand",
                    # highlight = TRUE,
                    height = "auto",
                    columns = list(
                      ID_Proceso = colDef(name = "ID Proceso"),
                      Detalle_Proceso = colDef(name = "Detalle")
                      # Responsable = colDef(name = "Responsable"),
                      # Cargo = colDef(name = "Cargo")
                      #Area = colDef(name = "Área")
                    ),
                    details = function(index2){
                      # tabla_riesgos_1 = tabla_procesos_filtrada_macro[tabla_procesos_filtrada_macro$ID_Proceso == tabla_procesos_filtrada_macro$ID_Proceso[index2],]
                      tabla_riesgos_1 = tabla_reactiva_riesgos_server_ED()[
                        tabla_reactiva_riesgos_server_ED()$ID_Proceso == tabla_procesos_filtrada_macro$ID_Proceso[index2],
                        c('ID_Riesgo_Subproceso','ID_Riesgo','Materializado','Detalle')
                      ]
                      tabla_riesgos_1 <- tabla_riesgos_1 %>%
                        filter(!is.na(ID_Riesgo_Subproceso) & ID_Riesgo_Subproceso != "")
                      fluidPage(
                        fluidRow(
                          column(
                            6,
                            h3("Número de riesgos")
                          ),
                          column(
                            6,
                            h3("Riesgos materializados")
                          ),
                          align = 'center'
                        ),
                        fluidRow(
                          column(
                            6,
                            nrow(tabla_riesgos_1)
                          ),
                          column(
                            6,
                            nrow(tabla_riesgos_1[tabla_riesgos_1$Materializado == 'Si',])
                          ),
                          align = 'center'
                        ),
                        br(),
                        fluidRow(h3("Listado riesgos"), align = 'center'),
                        br(),
                        fluidRow(
                          reactable(
                            tabla_riesgos_1 %>%
                              rename('ID_riesgo' = ID_Riesgo_Subproceso) %>%
                              select(ID_riesgo ,Detalle)
                          )
                        )
                      )
                    }
          )
        )
      )
    }
  )
})


# TABLA EROS ---------------------------------------------------------------------------

#Filtrar tabla EROS


filtered_table <- reactive({
  # eros <- dbReadTable(con_pronus_dg, "EROS")
  # eros_pendientes = dbReadTable(con_pronus_dg, "CasosEROS")
  # riesgos_colte_poll = dbReadTable(con_pronus_dg, "Riesgos1")
  # ERO = fn_df_tabla_ero(ERO, eros_pendientes, riesgos_colte)

  tabla_eros = fn_df_tabla_ero(eros(), eros_pendientes(), riesgos_colte_poll()) %>% 
    mutate(
      across(
        c(CuentaPUCperdida, CuentaPUCseguros, CuentaPUCotros, 
          QSeguros, QOtros, RTotal, QBruta, Pneta),
        ~ ifelse(
          is.na(.x),
          .x,
          format(as.numeric(.x), scientific = FALSE, trim = TRUE)
        )
      ),
      across(
        c(QSeguros, QOtros, RTotal, QBruta, Pneta),
        ~ dollar(as.numeric(.x))
      ),
      FechaReportado = format(as.POSIXct(FechaReportado, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"),
      FechaI = format(as.POSIXct(FechaI, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"),
      FechaF = format(as.POSIXct(FechaF, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"),
      FechaD = format(as.POSIXct(FechaD, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")
    )
  
  if (input$filtro_eros != 'Todos') {
    req(input$filtro_eros)
    req(input$filtro_eros_mes)
    if (input$filtro_eros_mes != "Todos") {
      tabla_eros %>%
        filter(tabla_eros$TipoPerdida == input$filtro_eros) %>%
        filter(format(floor_date(as.Date(FechaReportado),'3 months'),'%Y-%m') == input$filtro_eros_mes) %>% 
        arrange(ID_Ero)
    }
    else {
      tabla_eros %>%
        filter(tabla_eros$TipoPerdida == input$filtro_eros) %>% 
        arrange(ID_Ero)
    }
  }
  else {
    req(input$filtro_eros_mes)
    if (input$filtro_eros_mes != "Todos") {
      tabla_eros %>%
        filter(format(floor_date(as.Date(FechaReportado),'3 months'),'%Y-%m') == input$filtro_eros_mes) %>% 
        arrange(ID_Ero)
    }
    else {
      tabla_eros %>% 
        arrange(ID_Ero)
    }
  }
})

# Optimización fuera de renderReactable
# filtered_data <- reactive({
#   filtered_table() 
# })

output$tabla_eros <- renderReactable({
  # filtered_table() %>%
  #   mutate(across(c(FechaRegistro, FechaI, FechaF, FechaD, FechaRecuperacion),
  #                 ~ as.POSIXct(., tz = "America/Bogota")))
  data <- filtered_table() %>%
    select(-Descripcion_Ero, -Tipo, -FechaI, -FechaF, -FechaD,
           -FechaRegistro, -Divisa, -QBruta, -Recup, -FechaRecuperacion,
           -QSeguros, -QOtros, -RTotal, -Pneta, -Requiere_plan, -Descripcion_plan,
           -responsable_plan, -controles_creados, -controles_fallados, -subproceso_plan,
           -riesgo_materializado, -evento_relacionado, -aplicativos_afectados,
           -detalle_riesgo, -causa_evento)
  reactable(
    data,
    fullWidth = TRUE,
    width = "auto",
    filterable = TRUE,
    showPageSizeOptions = TRUE,
    onClick = "expand",
    height = "auto",
    columns = list(
      ID_Ero = colDef(name = "ID ERO", align = 'center'),
      Nombre = colDef(name = "Gestor del Caso", align = 'center'),
      RON1 = colDef(name = 'Nivel 1', align = 'center'),
      RON2 = colDef(name = 'Nivel 2', align = 'center'),
      RON3 = colDef(name = 'Nivel 3', align = 'center'),
      Linea1 = colDef(name = 'Linea opt 1', align = 'center'),
      Linea2 = colDef(name = 'Linea opt 2', align = 'center'),
      Proceso = colDef(name = "Proceso", align = 'center'),
      Producto = colDef(name = "Producto", align = 'center'),
      TipoPerdida = colDef(name = "Tipo de Perdida", align = 'center')
    ),
    details = function(index) {
      row <- filtered_table()[index, ]
      descripcion_ero <- row$Descripcion_Ero
      QBruta <- row$QBruta
      QSeguros <- row$QSeguros
      QOtros <- row$QOtros
      RTotal <- row$RTotal
      Pneta <- row$Pneta
      Divisa <- row$Divisa
      FechaRegistro <- row$FechaRegistro
      FechaI <- row$FechaI
      FechaF <- row$FechaF
      FechaD <- row$FechaD
      FechaRecuperacion <- row$FechaRecuperacion
      causa_ero <- row$causa_evento
      
      fluidPage(
        fluidRow(h3("Detalles del ERO"), align = 'center'),
        br(),
        fluidRow(p(descripcion_ero), align = 'center'),
        br(),
        fluidRow(h3('Causa Evento'), align = 'center'),
        fluidRow(p(causa_ero), align = 'center'),
        fluidRow(
          column(2, h3("Fecha Registro")),
          column(2, h3("Fecha Inicio")),
          column(2, h3("Fecha Finalización")),
          column(2, h3("Fecha Descubrimiento")),
          column(2, h3("Fecha Recuperacion")),align = 'center'
        ),
        fluidRow(column(2, p(FechaRegistro)),
                 column(2, p(FechaI)),
                 column(2, p(FechaF)),
                 column(2, p(FechaD)),
                 column(2, p(FechaRecuperacion)), align = 'center'
        ),
        br(),
        fluidRow(
          column(2, h3("Perdida Bruta")),
          column(2, h3("Q Seguros")),
          column(2, h3("Q Otros")),
          column(2, h3("Recuperacion Total")),
          column(2, h3("Perdida Neta")),
          column(2, h3("Divisa")), align = 'center'
        ),
        fluidRow(
          column(2, p(QBruta)),
          column(2, p(QSeguros)),
          column(2, p(QOtros)),
          column(2, p(RTotal)),
          column(2, p(Pneta)), 
          column(2, p(Divisa)), align = 'center'
        )
      )
    }
  )
})


#FILTRO
opciones_filtro <- reactive({
  
  fecha_max <- max(eros()$FechaReportado, eros_pendientes()$FechaReportado, na.rm = TRUE)
  
  if (!is.finite(fecha_max)) {
    fecha_max <- as.Date('2016-12-01')
  }
  
  fecha_max_trimestre <- ceiling_date(as.Date(fecha_max), unit = "quarter")
  
  choices = c(
    setNames(
      rev(paste0(
        format(seq(from = as.Date('2016-12-01'),
                   to = as.Date(fecha_max_trimestre), 
                   by = '3 months'), 
               '%Y'),
        mes_trimestre(seq(from = as.Date('2016-12-01'), 
                          to = as.Date(fecha_max_trimestre), 
                          by = '3 months'))
      )),
      rev(paste0(
        format(seq(from = as.Date('2016-12-01'), 
                   to = as.Date(fecha_max_trimestre), 
                   by = '3 months')
               , '%Y'),
        "-Q", quarter(seq(from = as.Date('2016-12-01'), 
                          to = as.Date(fecha_max_trimestre), 
                          by = '3 months'))
      ))
    ),"Todos"
  )
  
  return(choices)
})


observe({
  updateSelectInput(session, "filtro_eros_mes", choices = opciones_filtro())
})


# Desalle del IPI ---------------------------------------------------------

# =========================
# SERVER: lógica "Detalle IPI"
# =========================

# SelectInput: fechas únicas desde componente_a_preliminar_historico$fecha_corte
observe({
  updateSelectInput(
    session,
    inputId  = "fecha_corte_ipi",
    choices  = sort(unique(componente_a_preliminar_historico$fecha_corte)),
    selected = max(componente_a_preliminar_historico$fecha_corte, na.rm = TRUE)
  )
})

# Reactives filtrados por la misma fecha
eros_filtrado <- reactive({
  eros_totales2_historico %>%
    dplyr::filter(fecha_corte == input$fecha_corte_ipi) %>%
    dplyr::select(
      Evento = Referencia,
      `CRO Nivel 2` = Clase_de_riesgo_operacional_nivel_2,
      `Fecha de Registro` = Fecha,
      `Cantidad Bruta` = Cuantia_bruta,
      `Cantidad Recuperada Seguros` = Cuantia_recuperada_por_seguros,
      `Cantidad otras recuperaciones` = Cuantia_de_otras_recuperaciones,
      Año = Año,
      `Perdida Neta` = Perdida_neta
    ) %>%
    dplyr::mutate(
      `Cantidad Bruta` = scales::dollar(`Cantidad Bruta`, accuracy = 1, big.mark = ".", decimal.mark = ","),
      `Cantidad Recuperada Seguros` = scales::dollar(`Cantidad Recuperada Seguros`, accuracy = 1, big.mark = ".", decimal.mark = ","),
      `Cantidad otras recuperaciones` = scales::dollar(`Cantidad otras recuperaciones`, accuracy = 1, big.mark = ".", decimal.mark = ","),
      `Perdida Neta` = scales::dollar(`Perdida Neta`, accuracy = 1, big.mark = ".", decimal.mark = ",")
    )
})

comp_a_filtrado <- reactive({
  componente_a_preliminar_historico %>%
    dplyr::filter(fecha_corte == input$fecha_corte_ipi) %>%
    dplyr::select(
      Evento = Referencia,
      Año = Año,
      `Perdida Neta` = Perdida_neta
    ) %>%
    dplyr::mutate(
      `Perdida Neta` = scales::dollar(
        `Perdida Neta`,
        accuracy = 1,
        big.mark = ".",
        decimal.mark = ","
      )
    )
})

comp_b_filtrado <- reactive({
  componente_b_preliminar2_historico %>%
    dplyr::filter(fecha_corte == input$fecha_corte_ipi) %>%
    dplyr::select(
      Año = Año,
      `Riesgo Operacional Nivel 2` = Clase_de_riesgo_operacional_nivel_2,
      `Perdida Bruta` = Perdida_año
    ) %>%
    dplyr::mutate(
      `Perdida Bruta` = scales::dollar(
        `Perdida Bruta`,
        accuracy = 1,
        big.mark = ".",
        decimal.mark = ","
      )
    )
})



comp_total_filtrado <- reactive({
  componente_total_historico %>%
    dplyr::filter(fecha_corte == input$fecha_corte_ipi) %>%
    dplyr::select(
      Año = Año,
      `Perdida por componente A` = Perdida_año,
      `Pérdida por componente B` = Perdida_año_b,
      `Suma de Pérdidas` = perdida_a_b
    ) %>%
    dplyr::mutate(
      `Perdida por componente A` = scales::dollar(
        `Perdida por componente A`,
        accuracy = 1,
        big.mark = ".",
        decimal.mark = ","
      ),
      `Pérdida por componente B` = scales::dollar(
        `Pérdida por componente B`,
        accuracy = 1,
        big.mark = ".",
        decimal.mark = ","
      ),
      `Suma de Pérdidas` = scales::dollar(
        `Suma de Pérdidas`,
        accuracy = 1,
        big.mark = ".",
        decimal.mark = ","
      )
    )
})

promedio_perdida_filtrado <- reactive({
  df_promedio_perdida_historico %>%
    dplyr::filter(Fecha_corte == input$fecha_corte_ipi)
})

cp_filtrado <- reactive({
  df_CP_historico %>%
    dplyr::filter(Fecha_corte == input$fecha_corte_ipi)
})

c_filtrado <- reactive({
  df_C_historico %>%
    dplyr::filter(Fecha_corte == input$fecha_corte_ipi)
})

ipi_filtrado <- reactive({
  df_IPI_historico %>%
    dplyr::filter(Fecha_corte == input$fecha_corte_ipi)
})

# Outputs: Tablas (DT)
output$tabla_eros_filtrada <- DT::renderDT({
  DT::datatable(
    eros_filtrado(),
    rownames = FALSE,
    extensions = "Buttons",
    options = list(
      dom = "Blfrtip",                 # B=botón, l=selector 10/25/50/100, f=search, r=processing, t=table, i=info, p=paginación
      lengthMenu = list(c(10, 25, 50, 100), c(10, 25, 50, 100)),
      pageLength = 10,
      buttons = list(
        list(
          extend = "excel",
          exportOptions = list(
            modifier = list(page = "all")   # descarga todas las filas
          )
        )
      ),
      scrollX = TRUE
    )
  )
})

output$tabla_comp_a <- DT::renderDT({
  DT::datatable(
    comp_a_filtrado(),
    rownames = FALSE,
    extensions = "Buttons",
    options = list(
      dom = "Blfrtip",
      lengthMenu = list(c(10, 25, 50, 100), c(10, 25, 50, 100)),
      pageLength = 10,
      buttons = list(
        list(
          extend = "excel",
          exportOptions = list(modifier = list(page = "all"))
        )
      ),
      scrollX = TRUE
    )
  )
})

output$tabla_comp_b <- DT::renderDT({
  DT::datatable(
    comp_b_filtrado(),
    rownames = FALSE,
    extensions = "Buttons",
    options = list(
      dom = "Blfrtip",
      lengthMenu = list(c(10, 25, 50, 100), c(10, 25, 50, 100)),
      pageLength = 10,
      buttons = list(
        list(
          extend = "excel",
          exportOptions = list(modifier = list(page = "all"))
        )
      ),
      scrollX = TRUE
    )
  )
})



output$tabla_comp_total <- DT::renderDT({
  DT::datatable(
    comp_total_filtrado(),
    rownames = FALSE,
    extensions = "Buttons",
    options = list(
      dom = "Blfrtip",
      lengthMenu = list(c(10, 25, 50, 100), c(10, 25, 50, 100)),
      pageLength = 10,
      buttons = list(
        list(
          extend = "excel",
          exportOptions = list(modifier = list(page = "all"))
        )
      ),
      scrollX = TRUE
    )
  )
})
output$val_promedio_perdida <- renderText({
  df <- promedio_perdida_filtrado()
  if (nrow(df) == 0) return("-")
  formatC(df$promedio_perdida[1], format = "f", digits = 1, big.mark = ".", decimal.mark = ",")
})

output$val_cp <- renderText({
  df <- cp_filtrado()
  if (nrow(df) == 0) return("-")
  formatC(df$CP[1], format = "f", digits = 1, big.mark = ".", decimal.mark = ",")
})

output$val_c <- renderText({
  df <- c_filtrado()
  if (nrow(df) == 0) return("-")
  formatC(df$C[1], format = "f", digits = 2, big.mark = ".", decimal.mark = ",")
})

output$val_ipi <- renderText({
  df <- ipi_filtrado()
  if (nrow(df) == 0) return("-")
  formatC(df$IPI[1], format = "f", digits = 1, big.mark = ".", decimal.mark = ",")
})






# TABLA VERRO ---------------------------------------------------------------










output$grafica_verro = renderPlotly({
  
  df_plot <- df_verro %>%
    mutate(fecha_corte = as.Date(format(fecha_corte, "%Y-%m-01")))
  
  fecha_min <- min(df_plot$fecha_corte, na.rm = TRUE)
  fecha_max <- max(df_plot$fecha_corte, na.rm = TRUE)
  
  # ticks mensuales incluyendo sí o sí el último mes
  tick_vals <- seq(
    from = as.Date(format( fecha_min, "%Y-%m-01")),
    to   = as.Date(format( fecha_max, "%Y-%m-01")),
    by   = "month"
  )
  
  # (opcional pero recomendado) extender un poquito el rango para que no "corten" la última etiqueta
  fecha_max_ext <- seq(fecha_max, by = "month", length.out = 2)[2]
  
  plot_ly(
    data = df_plot,
    x = ~fecha_corte,
    y = ~Verro/1000000,
    type = "scatter",
    mode = "lines+markers",
    name = "Verro",
    line = list(color = "#A21824"),
    marker = list(color = "#A21824", opacity = 0.5)
  ) %>%
    layout(
      xaxis = list(
        title = "Fecha",
        showgrid = FALSE,
        tickmode = "array",
        tickvals = tick_vals,
        tickformat = "%b %Y",
        tickangle = -90,          # 👈 AQUÍ
        range = c(fecha_min, fecha_max_ext)
      ),
      yaxis = list(title = "Verro (Mn)", showgrid = FALSE)
    )
})


# Descarga Verro ----------------------------------------------------------


output$downloadVerro <- downloadHandler(
  filename = function() {
    "VERRO.xlsx"
  },
  content = function(file) {
    #show("loading_message_verro")
    write.xlsx(df_verro, file)
    #hide("loading_message_verro")
  }
)


# Descarga EROs -----------------------------------------------------------

output$btn_eros_download <- downloadHandler(
  filename = function() {
    "EROS.xlsx"
  },
  content = function(file) {
    show("loading_message_eros")
    
    # ERO <- dbReadTable(con_pronus_dg, "EROS")
    # plan_accion_pendiente = dbReadTable(con_pronus_dg, "PlanAccionEROS")
    # eros_pendientes = dbReadTable(con_pronus_dg, "CasosEROS")
    # riesgos_colte = dbReadTable(con_pronus_dg, "Riesgos1")
    # ERO = fn_df_tabla_ero(ERO, eros_pendientes, riesgos_colte)
    # ERO2 = fn_df_descarga_ero(ERO, plan_accion_pendiente, organigrama)
    
    
    ERO = fn_df_tabla_ero2(eros(), eros_pendientes(), riesgos_colte_poll(), riesgos_inactivos_colte_poll())
    ERO <- ERO %>%                                                             # SOLUCION TEMPORAL NO SE PORQUE HAY DUPLICADOS
      distinct(ID_Ero, .keep_all = TRUE)
    
    if (input$filtro_eros != 'Todos') {
      req(input$filtro_eros)
      req(input$filtro_eros_mes)
      if (input$filtro_eros_mes != "Todos") {
        ERO = ERO %>%
          filter(ERO$TipoPerdida == input$filtro_eros) %>%
          filter(format(floor_date(as.Date(FechaReportado),'3 months'),'%Y-%m') == input$filtro_eros_mes)
      }
      else {
        ERO = ERO %>%
          filter(ERO$TipoPerdida == input$filtro_eros)
      }
    }
    else {
      req(input$filtro_eros_mes)
      if (input$filtro_eros_mes != "Todos") {
        ERO = ERO %>%
          filter(format(floor_date(as.Date(FechaReportado),'3 months'),'%Y-%m') == input$filtro_eros_mes)
      }
      else {
        ERO
      }
    }
    
    ERO = fn_df_descarga_ero(ERO, plan_accion_pendiente(), organigrama)
    
    colnames(ERO)[colnames(ERO) == "ID_Ero"] <- "ID del ERO"
    colnames(ERO)[colnames(ERO) == "Nombre"] <- "Gestor del Caso"
    colnames(ERO)[colnames(ERO) == "Tipo"] <- "Tipo del Caso"
    colnames(ERO)[colnames(ERO) == "Descripcion_Ero"] <- "Descripción del Evento"
    colnames(ERO)[colnames(ERO) == "FechaI"] <- "Fecha de Inicio"
    colnames(ERO)[colnames(ERO) == "FechaF"] <- "Fecha de Finalización"
    colnames(ERO)[colnames(ERO) == "FechaD"] <- "Fecha de Descubrimiento"
    colnames(ERO)[colnames(ERO) == "RON1"] <- "Nivel 1"
    colnames(ERO)[colnames(ERO) == "RON2"] <- "Nivel 2"
    colnames(ERO)[colnames(ERO) == "RON3"] <- "Nivel 3"
    colnames(ERO)[colnames(ERO) == "Linea1"] <- "Linea Operativa Nivel 1"
    colnames(ERO)[colnames(ERO) == "Linea2"] <- "Linea Operativa Nivel 2"
    colnames(ERO)[colnames(ERO) == "Proceso"] <- "ID Proceso"
    colnames(ERO)[colnames(ERO) == "TipoPerdida"] <- "Tipo de Perdida"
    colnames(ERO)[colnames(ERO) == "FechaRegistro"] <- "Fecha registro contable de Perdida"
    colnames(ERO)[colnames(ERO) == "QBruta"] <- "Cuantía Bruta"
    colnames(ERO)[colnames(ERO) == "FechaRecuperacion"] <- "Fecha de Recuperación"
    colnames(ERO)[colnames(ERO) == "CuentaPUCseguros"] <- "Cuenta PUC Monto Recuperado por Seguros"
    colnames(ERO)[colnames(ERO) == "QSeguros"] <- "Cuantía Recuperada por Seguros"
    colnames(ERO)[colnames(ERO) == "FechaRecuperacionOtros"] <- "Fecha registro contable de Otras Recuperaciones"
    colnames(ERO)[colnames(ERO) == "CuentaPUCotros"] <- "Cuenta PUC Monto Recuperado por Otros"
    colnames(ERO)[colnames(ERO) == "QOtros"] <- "Cuentía Otras Recuperaciones"
    colnames(ERO)[colnames(ERO) == "RTotal"] <- "Cuantía Neta de Recuperaciones"
    colnames(ERO)[colnames(ERO) == "Pneta"] <- "Perdida Neta"
    colnames(ERO)[colnames(ERO) == "Codigo_riesgo"] <- "Codigo del Riesgo"
    colnames(ERO)[colnames(ERO) == "detalle_riesgo"] <- "Detalle del riesgo"
    colnames(ERO)[colnames(ERO) == "RelacionadoCon"] <- "Relacionado Con"
    colnames(ERO)[colnames(ERO) == "FechaReportado"] <- "Fecha Reportado"
    colnames(ERO)[colnames(ERO) == "RegistradoPor"] <- "Registrado por"
    colnames(ERO)[colnames(ERO) == "CuentaPUCperdida"] <- "Cuenta PUC Monto Perdida"
    colnames(ERO)[colnames(ERO) == "Requiere_plan"] <- "Requiere plan de acción"
    colnames(ERO)[colnames(ERO) == "Descripcion_plan"] <- "Descripción plan de acción"
    colnames(ERO)[colnames(ERO) == "responsable_plan"] <- "Responsable plan de acción"
    colnames(ERO)[colnames(ERO) == "Estado_plan"] <- "Estado Plan de acción"
    colnames(ERO)[colnames(ERO) == "controles_creados"] <- "Controles Creados"
    colnames(ERO)[colnames(ERO) == "controles_fallados"] <- "Controles Fallados"
    colnames(ERO)[colnames(ERO) == "subproceso_plan"] <- "Subprocesos"
    colnames(ERO)[colnames(ERO) == "riesgo_materializado"] <- "Otros Riesgos Materializados"
    colnames(ERO)[colnames(ERO) == "aplicativos_afectados"] <- "Aplicativos Afectados"
    colnames(ERO)[colnames(ERO) == "afecta_continuidad"] <- "Afecta Continuidad"
    colnames(ERO)[colnames(ERO) == "causa_evento"] <- "Causa del evento"
    colnames(ERO)[colnames(ERO) == "Fecha_creacion_plan"] <- "Fecha creación del plan"
    colnames(ERO)[colnames(ERO) == "Fecha_fin_plan"] <- "Fecha finalización del plan"
    colnames(ERO)[colnames(ERO) == "objetivos_plan"] <- "Objetivos plan acción"
    colnames(ERO)[colnames(ERO) == "Seguimiento_plan"] <- "Segumiento plan acción"
    colnames(ERO)[colnames(ERO) == "Area_plan"] <- "Area plan accion"
    colnames(ERO)[colnames(ERO) == "evento_relacionado"] <- "Eventos de riesgo relacionados"
    colnames(ERO)[colnames(ERO) == "nombre_subproceso"] <- "ID Subproceso"
    colnames(ERO)[colnames(ERO) == "Detalle_Proceso"] <- "Proceso"
    write.xlsx(ERO, file)
    hide("loading_message_eros")
  }
)


output$tabla = renderDT({
  data.table(tabla_mostrar())
})

output$grafica <- renderPlotly({
  grafica1(cont_riesgos_controles)
})

output$descargar_procesos <- downloadHandler(
  filename = function() {
    "Reporte_Procesos.xlsx"
  },
  content = function(file) {
    show("loading_message_procesos")
    matriz_descarga = tabla_reactiva_riesgos_completa() %>% filter(Detalle_Proceso == input$proceso_ed_filtro)
    print("paso1")
    
    matriz_descarga = fn_cambiar_nombre_ryc(matriz_descarga)
    
    print('paso3')
    write.xlsx(matriz_descarga,file)
    hide("loading_message_procesos")
  }
)



# Descarga de riesgos/controles ----------------------------------------------------


output$btn_techdoc_download <- downloadHandler(
  # disable('btn_techdoc_download'),
  filename = function() {
    "matriz_riesgos_controles.xlsx"
  },
  content = function(file) {
    show("loading_message_matriz")
    matriz_descarga = tabla_reactiva_riesgos_completa()
    
    matriz_descarga = fn_cambiar_nombre_ryc(matriz_descarga)

    write.xlsx(matriz_descarga,file)
    hide("loading_message_matriz")
  }
)

output$btn_techdoc_download_inactivos <- downloadHandler(
  filename = function() {
    "matriz_riesgos_controles_inactivos.xlsx"
  },
  content = function(file) {
    # riesgos_inactivos_colte_poll = dbReadTable(con_pronus_dg, "RiesgosInactivos")
    # controles_inactivos_colte_poll <- dbReadTable(con_pronus_dg, "ControlesInactivos")
    
    riesgos = riesgos_inactivos_colte_poll()
    controles = controles_inactivos_colte_poll() %>%
      mutate(
        CC = case_when(
          Clase_Control == 'Automático' ~ 100,
          Clase_Control == 'Semiautomático' ~ 40,
          TRUE ~ 20
        ),
        TC = case_when(
          Tipo_Control == 'Correctivo' ~ 20,
          Tipo_Control == 'Preventivo' ~ 100,
          Tipo_Control == 'Detectivo' ~ 70,
          TRUE ~ 10 
        ),
        DC = case_when(
          Doc_Control == 'Si' ~ 100,
          TRUE ~ 10
        ),
        RE = case_when(
          Resp_Control == 'Si' ~ 100,
          TRUE ~ 20
        ),
        CA = case_when(
          Complejidad_Control == 'Baja' ~ 100,
          Complejidad_Control == 'Media' ~ 40,
          TRUE ~ 10
        ),
        AC = case_when(
          Autoev_Control == 'Continua' ~ 100,
          Autoev_Control == 'Frecuente' ~ 40,
          TRUE ~ 0
        ),
        EA = case_when(
          Evidencia_Aplicacion == 'Conservada' ~ 100,
          Evidencia_Aplicacion == 'No conservada' ~ 40,
          TRUE ~ 10
        )
      ) %>% 
      mutate(calificacion_diseño = TC*0.2 + CC*0.25 + DC*0.1 + EA*0.1 + CA*0.1 + AC*0.15 + RE*0.1)# %>% 
      
    
    riesgos_completos <- fn_calificacion_controles_alaga(controles, riesgos) %>% 
      mutate(Severidad_Riesgo_Residual = calculo_severidad_gestor(Riesgo_Residual),
             ID_Subproceso = str_extract(ID_Riesgo_Subproceso, "PR.*")) %>% 
      left_join(organigrama_poll(), by = "ID_Subproceso") %>% 
      mutate(
        # --- Severidad de probabilidad ---
        severidad_probabilidad = case_when(
          Prob_Ocurrencia >= 0 & Prob_Ocurrencia <= 1 ~ "Nula",
          Prob_Ocurrencia > 1 & Prob_Ocurrencia <= 2 ~ "Remoto",
          Prob_Ocurrencia > 2 & Prob_Ocurrencia <= 3 ~ "Moderada",
          Prob_Ocurrencia > 3 & Prob_Ocurrencia <= 4 ~ "Alta",
          Prob_Ocurrencia > 4 ~ "Muy Alta",
          TRUE ~ NA_character_
        ),
        
        # --- Severidad de impacto ---
        severidad_impacto = case_when(
          Impacto >= 0 & Impacto <= 1 ~ "Muy Bajo",
          Impacto > 1 & Impacto <= 2 ~ "Bajo",
          Impacto > 2 & Impacto <= 3 ~ "Medio",
          Impacto > 3 & Impacto <= 4 ~ "Alto",
          Impacto > 4 ~ "Muy Alto",
          TRUE ~ NA_character_
        ),
        
        # --- Severidad total del riesgo ---
        Severidad = case_when(
          # Aceptable
          (severidad_probabilidad == "Nula"   & severidad_impacto %in% c("Muy Bajo", "Bajo")) |
            (severidad_probabilidad == "Remoto" & severidad_impacto %in% c("Muy Bajo")) ~ "Aceptable",
          
          # Tolerable
          (severidad_probabilidad == "Nula"       & severidad_impacto %in% c("Medio", "Alto", "Muy Alto")) |
            (severidad_probabilidad == "Remoto"     & severidad_impacto %in% c("Bajo", "Medio")) |
            (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Muy Bajo", "Bajo")) |
            (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Muy Bajo")) |
            (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Muy Bajo")) ~ "Tolerable",
          
          # Grave
          (severidad_probabilidad == "Remoto"     & severidad_impacto %in% c("Alto", "Muy Alto")) |
            (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Medio", "Alto")) |
            (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Bajo", "Medio")) |
            (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Bajo")) ~ "Grave",
          
          # Inaceptable
          (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Muy Alto")) |
            (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Alto", "Muy Alto")) |
            (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Medio", "Alto", "Muy Alto")) ~ "Inaceptable",
          
          TRUE ~ ".."
        )
      ) %>%
      mutate(
        # --- Severidad de probabilidad ---
        severidad_probabilidad_residual = case_when(
          Probabilidad_Residual >= 0 & Probabilidad_Residual <= 1 ~ "Nula",
          Probabilidad_Residual > 1 & Probabilidad_Residual <= 2 ~ "Remoto",
          Probabilidad_Residual > 2 & Probabilidad_Residual <= 3 ~ "Moderada",
          Probabilidad_Residual > 3 & Probabilidad_Residual <= 4 ~ "Alta",
          Probabilidad_Residual > 4 ~ "Muy Alta",
          TRUE ~ NA_character_
        ),
        
        # --- Severidad de impacto ---
        severidad_impacto_residual = case_when(
          Impacto_Residual >= 0 & Impacto_Residual <= 1 ~ "Muy Bajo",
          Impacto_Residual > 1 & Impacto_Residual <= 2 ~ "Bajo",
          Impacto_Residual > 2 & Impacto_Residual <= 3 ~ "Medio",
          Impacto_Residual > 3 & Impacto_Residual <= 4 ~ "Alto",
          Impacto_Residual > 4 ~ "Muy Alto",
          TRUE ~ NA_character_
        ),
        
        # --- Severidad total del riesgo ---
        Severidad_Riesgo_Residual = case_when(
          # Aceptable
          (severidad_probabilidad_residual == "Nula"   & severidad_impacto_residual %in% c("Muy Bajo", "Bajo")) |
            (severidad_probabilidad_residual == "Remoto" & severidad_impacto_residual %in% c("Muy Bajo")) ~ "Aceptable",
          
          # Tolerable
          (severidad_probabilidad_residual == "Nula"       & severidad_impacto_residual %in% c("Medio", "Alto", "Muy Alto")) |
            (severidad_probabilidad_residual == "Remoto"     & severidad_impacto_residual %in% c("Bajo", "Medio")) |
            (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Muy Bajo", "Bajo")) |
            (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Muy Bajo")) |
            (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Muy Bajo")) ~ "Tolerable",
          
          # Grave
          (severidad_probabilidad_residual == "Remoto"     & severidad_impacto_residual %in% c("Alto", "Muy Alto")) |
            (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Medio", "Alto")) |
            (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Bajo", "Medio")) |
            (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Bajo")) ~ "Grave",
          
          # Inaceptable
          (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Muy Alto")) |
            (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Alto", "Muy Alto")) |
            (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Medio", "Alto", "Muy Alto")) ~ "Inaceptable",
          
          TRUE ~ ".."
        )
      ) %>%
      select(ID_Riesgo_Subproceso, Materializado, Detalle, ID_Riesgo, ID_Macroproceso, Macroproceso,
             ID_Proceso, Detalle_Proceso, ID_Subproceso, Subproceso, 
             'Nivel 1' = N1, 'Nivel 2' = N2, 'Nivel 3' = N3,
             Responsable_riesgo, Tipo_Impacto, 'Relacionado Con' = RelacionadoCon,
             'Agente Generador' = Generador, 'Probabilidad Inherente' = Prob_Ocurrencia,'Severidad Probabilidad de Ocurrencia' = severidad_probabilidad,
             'Impacto Inherente' = Impacto,'Severidad Impacto' = severidad_impacto, Riesgo_Inherente, 'Severidad Inherente' = Severidad, Tratamiento,
             'Probabilidad Residual' = Probabilidad_Residual,'Severidad Probabilidad Residual' = severidad_probabilidad_residual, 'Impacto Residual' = Impacto_Residual,
             'Severidad Impacto Residual' = severidad_impacto_residual,Riesgo_Residual,
             'Severidad Residual' = Severidad_Riesgo_Residual, Fecha_inactivacion, Fecha_creacion) %>% 
      mutate(
        Fecha_creacion = format(
          as.POSIXct(Fecha_creacion, tz = "UTC"),
          tz = "America/Bogota",
          format = "%Y-%m-%d %H:%M:%S"
        ),
        Fecha_inactivacion = format(
          as.POSIXct(Fecha_inactivacion, tz = "UTC"),
          tz = "America/Bogota",
          format = "%Y-%m-%d %H:%M:%S"
        )
      )
    
    controles <- controles %>% 
      select(ID_Control, Nombre_Control, Detalle_Control,
             "Clase Control" = Clase_Control,
             CC,
             "Tipo Control" = Tipo_Control,
             TC,
             "Documentación Control" = Doc_Control,
             DC,
             "Responsable Control" = Resp_Control,
             RE,
             "Complejidad Control" = Complejidad_Control,
             CA,
             "Autoevaluación Control" = Autoev_Control,
             AC,
             "Evidencia Aplicación" = Evidencia_Aplicacion,
             EA, calificacion_diseño, ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto,
             Responsable_control, Fecha_inactivacion, Fecha_creacion
      ) %>% 
      mutate(
        Fecha_creacion = format(
          as.POSIXct(Fecha_creacion, tz = "UTC"),
          tz = "America/Bogota",
          format = "%Y-%m-%d %H:%M:%S"
        ),
        Fecha_inactivacion = format(
          as.POSIXct(Fecha_inactivacion, tz = "UTC"),
          tz = "America/Bogota",
          format = "%Y-%m-%d %H:%M:%S"
        )
      )
    
    
    
    # matriz_descarga = tabla_reactiva_riesgos(riesgos, controles, "Inactivo")
    # print(colnames(matriz_descarga))
    wb <- createWorkbook()
    
    addWorksheet(wb, "Riesgos Inactivos")
    writeData(wb, "Riesgos Inactivos", riesgos_completos)
 
    addWorksheet(wb, "Controles Inactivos")
    writeData(wb, "Controles Inactivos", controles)
    
    saveWorkbook(wb, file, overwrite = TRUE)
  }
)


# Cargue de Información ---------------------------------------------------

observeEvent(input$modal_cargue_info, {
  
  showModal(
    modalDialog(
    title = "Cargue de Información",
    size = "m", 
    easyClose = TRUE,
    fluidRow(
      p("Cargue la información requerida, una vez se cargue esta información debera correr un script")
    ),
    fluidRow(
      column(12, fileInput("subida_libro_mayor", p("Cargue Libro Mayor"), accept = ".xlsx"), align = 'center'),
      column(12, fileInput("subida_otror", p("Seleccione el segundo archivo"), accept = ".xlsx"), align = 'center')
    ),
    footer = tagList(
      modalButton("Cerrar"),
      actionButton("confirmar_cargue_modal_ed", "Confirmar Cargue", class = "btn btn-primary")
    )
  ))
})


observeEvent(input$confirmar_cargue_modal_ed, {
  removeModal()
  
  # Variables generales
  path_log_blob <- "Coltefinanciera/SARO/Mayores/Automation/logs"
  log_local_path <- tempfile(fileext = ".json")
  timestamp_now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  
  # Inicializamos variables
  nombre_archivo <- NULL
  nombre_archivo2 <- NULL
  
  # 1️⃣ Cargue libro mayor
  if (!is.null(input$subida_libro_mayor)) {
    path_blob <- "Coltefinanciera/SARO/Mayores/Automation"
    
    archivo_temporal <- input$subida_libro_mayor$datapath
    nombre_archivo <- input$subida_libro_mayor$name
    
    storage_multiupload(cont, src = archivo_temporal, dest = file.path(path_blob, nombre_archivo))
    print(paste("Libro Mayor subido:", nombre_archivo))
  }
  
  # 2️⃣ Cargue segundo archivo
  if (!is.null(input$subida_otror)) {
    path_blob2 <- "Coltefinanciera/SARO/Mayores/OtroArchivo"
    
    archivo_temporal2 <- input$subida_otror$datapath
    nombre_archivo2 <- input$subida_otror$name
    
    storage_multiupload(cont, src = archivo_temporal2, dest = file.path(path_blob2, nombre_archivo2))
    print(paste("Otro archivo subido:", nombre_archivo2))
  }
  
  # 3️⃣ Construcción del log.json
  log_data <- list(
    usuario = persona(),
    hora = timestamp_now,
    archivo1 = ifelse(is.null(nombre_archivo), "", nombre_archivo),
    archivo2 = ifelse(is.null(nombre_archivo2), "", nombre_archivo2),
    path_archivo1 = ifelse(is.null(nombre_archivo), "", paste0("Coltefinanciera/SARO/Mayores/Automation/", nombre_archivo)),
    path_archivo2 = ifelse(is.null(nombre_archivo2), "", paste0("Coltefinanciera/SARO/Mayores/OtroArchivo/", nombre_archivo2))
  )

  # Guardamos log temporalmente
  write_json(log_data, path = log_local_path, pretty = TRUE, auto_unbox = TRUE)

  # Subimos el log.json a Blob Storage
  nombre_log <- paste0("log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".json")
  storage_multiupload(cont, src = log_local_path, dest = file.path(path_log_blob, nombre_log))
  print(paste("Log subido:", nombre_log))

  # 4️⃣ Disparamos el workflow_dispatch de GitHub Actions
  github_repo <- "Pronus-S-A-S/RERO-Coltefinanciera" # por ejemplo "MiEmpresa/mi-repo"
  github_pat <- Sys.getenv("GITHUB_PAT")

  url_dispatch <- paste0("https://api.github.com/repos/", github_repo, "/actions/workflows/correr_bases.yaml/dispatches")

  body_dispatch <- list(
    ref = "main",
    inputs = list(
      usuario = persona(),
      log_file = nombre_log
    )
  )

  res <- POST(
    url = url_dispatch,
    add_headers(Authorization = paste("Bearer", github_pat),
                Accept = "application/vnd.github+json"),
    body = body_dispatch,
    encode = "json"
  )

  if (status_code(res) == 204) {
    showNotification("El workflow de GitHub Actions fue disparado correctamente.", type = "message")
  } else {
    showNotification(paste("Error al disparar workflow:", content(res)$message), type = "error")
    print(content(res))
  }
})

# Conciliacion Contabilidad ----------------------------------------------------

# Ocultar las box

observeEvent(input$tipo_informe_conta, {
  if (input$tipo_informe_conta == 'Reporte de Conciliación de Cuentas SARO Mensual') {
    
    shinyjs::show("conciliacion_mensual_box")
    shinyjs::hide("conciliacion_acumulado_box")
  }
  else {
    shinyjs::hide("conciliacion_mensual_box")
    shinyjs::show("conciliacion_acumulado_box")
  }
})


people_soft <- reactive({
  req(conciliacion_soft)
  
  conciliacion_soft %>%
    rename(Fecha = `F Asnto`) %>%
    mutate(Fecha = as.Date(Fecha))
})


observe({
  req(people_soft())
  req(eros_pendientes())
  req(df_mayores)
  
  ero_ahora = fn_conta_eros(eros_pendientes()) %>% 
    mutate(FechaRegistro = as.Date(FechaRegistro))
  
  años_mayores <- sort(unique(as.integer(format(df_mayores$fecha_corte, "%Y"))), decreasing = TRUE)
  años_people_soft <- sort(unique(as.integer(format(people_soft()$Fecha, "%Y"))), decreasing = TRUE)
  
  updateSelectInput(session, "año_conciliacion_acumulado",
                    choices = años_mayores,
                    selected = años_mayores[1])
  
  updateSelectInput(session, "año_conciliacion",
                    choices = años_people_soft,
                    selected = años_people_soft[1])
})

observeEvent(input$año_conciliacion_acumulado, {
  req(df_mayores, input$año_conciliacion_acumulado)
  
  fechas_disponibles <- df_mayores %>% 
    filter(format(fecha_corte, "%Y") == input$año_conciliacion_acumulado) %>% 
    arrange(fecha_corte) %>% 
    distinct(fecha_corte) %>% 
    pull(fecha_corte)
  
  # vector nombrado: valor = fecha (as.character), label = "YYYY-MM"
  choices_meses <- setNames(
    as.character(fechas_disponibles),
    format(fechas_disponibles, "%Y-%m-%d")
  )
  
  updateSelectInput(
    session,
    "mes_conciliacion_acumulado",
    choices = choices_meses,
    selected = tail(as.character(fechas_disponibles), 1) # último mes disponible del año
  )
})


observeEvent(input$año_conciliacion, {
  # ero_ahora_mes <- fn_conta_eros(eros_pendientes()) %>%
  #   mutate(FechaRegistro = as.Date(FechaRegistro)) %>%      
  #   filter(format(FechaRegistro, "%Y") == input$año_conciliacion)
  
  meses_numericos <- sort(unique(as.integer(format(conciliacion_soft$`F Asnto`, "%m"))), decreasing = TRUE)
  
  meses_string <- sprintf("%02d", meses_numericos)  # 5 → "05", 11 → "11"
  
  nombres_meses <- format(ymd(paste0(input$año_conciliacion, "-", meses_string, "-01")), "%B")
  choices_mes <- setNames(meses_string, nombres_meses)
  
  #mes <- sort(unique(as.integer(format(ero_ahora_mes$FechaRegistro, "%m"))), decreasing = TRUE)
  updateSelectInput(session, "mes_conciliacion", choices = meses_string, selected = meses_string[1])
})

# Rango fecha acumulado
output$rango_fecha_acumulado_conciliacion <- renderText({
  req(input$año_conciliacion_acumulado)
  req(input$mes_conciliacion_acumulado)
  
  # Fecha final = fecha de corte seleccionada (último día del mes)
  fecha_final   <- as.Date(input$mes_conciliacion_acumulado)
  # Fecha inicial = 1 de enero del año seleccionado
  fecha_inicial <- as.Date(paste0(input$año_conciliacion_acumulado, "-01-01"))
  
  paste0(
    "Fecha Inicial: ", format(fecha_inicial, "%Y-%m-%d"),
    "\nFecha Final: ", format(fecha_final, "%Y-%m-%d")
  )
})

# Rango Fecha Mensual

output$rango_fecha_mensual_conciliacion <- renderText({

  people_soft = people_soft() %>%
    filter(format(Fecha, '%Y') == input$año_conciliacion_acumulado, 
           format(Fecha, '%m') == input$mes_conciliacion)
  paste0(
    "Fecha Inicial: ", format(floor_date(min(people_soft$Fecha), "month"), "%Y-%m-%d"),
    "\nFecha Final: ", format(ceiling_date(max(people_soft$Fecha), "month") - 1, "%Y-%m-%d")
  )
})

## Tabla Acumulado ---------------------------------------------------------

output$conciliacion_anual_reporte <- renderDataTable({
  req(input$año_conciliacion_acumulado)
  req(input$mes_conciliacion_acumulado)
  
  # Fecha de corte seleccionada (último día del mes)
  fecha_corte_sel <- as.Date(input$mes_conciliacion_acumulado)
  fecha_inicio_anio <- as.Date(paste0(input$año_conciliacion_acumulado, "-01-01"))
  fecha_inicio_mes <- lubridate::floor_date(fecha_corte_sel, unit = "month")
  fecha_fin_mes    <- fecha_corte_sel  # ya es el último día
  
  
  ero_ahora_todo <- eros_pendientes() %>% 
    mutate(
      FechaRegistro         = as.Date(FechaRegistro),
      FechaRecuperacion     = as.Date(FechaRecuperacion),
      FechaRecuperacionOtros= as.Date(FechaRecuperacionOtros),
      QBruta   = as.numeric(QBruta),
      QSeguros = as.numeric(QSeguros),
      QOtros   = as.numeric(QOtros)
    )
  EROs_conciliacion = eros() %>% 
    mutate(
      FechaRegistro         = as.Date(FechaRegistro),
      FechaRecuperacion     = as.Date(FechaRecuperacion),
      FechaRecuperacionOtros= as.Date(FechaRecuperacionOtros)
    )
  # SOLO el mes seleccionado
  ero_ahora_todo_perdida <- ero_ahora_todo %>% 
    filter(
      FechaRegistro >= fecha_inicio_anio,
      FechaRegistro <= fecha_fin_mes
    ) %>% 
    group_by(CuentaPUCperdida) %>% 
    summarise(Movimiento = sum(QBruta, na.rm = TRUE), .groups = "drop") %>% 
    rename(CuentaPUC = CuentaPUCperdida)
  
  ero_ahora_todo_recup_seguros <- ero_ahora_todo %>% 
    filter(
      FechaRecuperacion >= fecha_inicio_anio,
      FechaRecuperacion <= fecha_fin_mes
    ) %>% 
    group_by(CuentaPUCseguros) %>% 
    summarise(Movimiento = sum(QSeguros, na.rm = TRUE), .groups = "drop") %>% 
    rename(CuentaPUC = CuentaPUCseguros)
  
  ero_ahora_todo_recup_otros <- ero_ahora_todo %>% 
    filter(
      FechaRecuperacionOtros >= fecha_inicio_anio,
      FechaRecuperacionOtros <= fecha_fin_mes
    ) %>% 
    group_by(CuentaPUCotros) %>% 
    summarise(Movimiento = sum(QOtros, na.rm = TRUE), .groups = "drop") %>% 
    rename(CuentaPUC = CuentaPUCotros)
  
  
  ERO_todo_perdida <- EROs_conciliacion %>% 
  filter(
    FechaRegistro >= fecha_inicio_anio,
    FechaRegistro <= fecha_fin_mes
  ) %>% 
    group_by(CuentaPUCperdida) %>% 
    summarise(Movimiento = sum(QBruta, na.rm = TRUE), .groups = "drop") %>% 
    rename(CuentaPUC = CuentaPUCperdida)


ERO_todo_recup_seguros <- EROs_conciliacion %>% 
  filter(
    FechaRecuperacion >= fecha_inicio_anio,
    FechaRecuperacion <= fecha_fin_mes
  ) %>% 
  group_by(CuentaPUCseguros) %>% 
  summarise(Movimiento = sum(QSeguros, na.rm = TRUE), .groups = "drop") %>% 
  rename(CuentaPUC = CuentaPUCseguros)

ERO_todo_recup_otros <- EROs_conciliacion %>% 
  filter(
    FechaRecuperacionOtros >= fecha_inicio_anio,
    FechaRecuperacionOtros <= fecha_fin_mes
  ) %>% 
  group_by(CuentaPUCotros) %>% 
  summarise(Movimiento = sum(QOtros, na.rm = TRUE), .groups = "drop") %>% 
  rename(CuentaPUC = CuentaPUCotros)


  
  
  ero_ahora <- ero_ahora_todo_perdida %>% 
    bind_rows(ero_ahora_todo_recup_seguros) %>% 
    bind_rows(ero_ahora_todo_recup_otros) %>% 
    group_by(CuentaPUC) %>% 
    reframe(Movimiento = sum(Movimiento, na.rm = TRUE)) %>% 
    mutate(CuentaPUC_original = CuentaPUC)
  
  
  ero_antes <- ERO_todo_perdida %>% 
    bind_rows(ERO_todo_recup_seguros) %>% 
    bind_rows(ERO_todo_recup_otros) %>% 
    group_by(CuentaPUC) %>% 
    reframe(Movimiento = sum(Movimiento, na.rm = TRUE)) %>% 
    mutate(CuentaPUC_original = CuentaPUC)
  
  ero_ahora = ero_ahora %>% 
    bind_rows(ero_antes) %>% 
    group_by(CuentaPUC) %>% 
    summarise(Movimiento = sum(Movimiento, na.rm = T)) %>% 
    mutate(CuentaPUC_original = CuentaPUC)
  
  
  nuevas_obs <- ero_ahora %>%
    mutate(Cuenta6 = str_sub(CuentaPUC_original, 1, 6)) %>%      # extraer primeros 6
    group_by(Cuenta6) %>%
    summarise(Movimiento = sum(Movimiento, na.rm = TRUE)) %>%     # sumar movimientos
    mutate(CuentaPUC_original = Cuenta6) %>%                      # renombrar columna
    select(CuentaPUC_original, Movimiento) %>% 
    mutate(CuentaPUC = CuentaPUC_original)
  
  # agregar las nuevas observaciones al df original
  ero_ahora <- ero_ahora %>% 
    bind_rows(nuevas_obs) 
  
  # Mayor solo de ese mes
  mayor_mes <- df_mayores %>% 
    filter(fecha_corte == fecha_corte_sel)
  
  df_reporte2 = mayor_mes %>% 
    filter(Cuenta %in% cuentas_contables$Cuenta)
  
  df_reporte <- mayor_mes %>% 
    filter(Cuenta %in% cuentas_contables$Subcuenta) %>%
    bind_rows(df_reporte2) %>% 
    distinct(Cuenta, .keep_all = TRUE) %>% 
    group_by(Cuenta) %>% 
    reframe(
      `Saldo Mayor` = sum(`Nuevo Saldo`, na.rm = TRUE), 
      Nombre        = unique(Descripción)
    ) %>%
    full_join(ero_ahora, by = c("Cuenta" = "CuentaPUC")) %>% 
    mutate(
      `Saldo Mayor` = abs(coalesce(`Saldo Mayor`, 0)),
      `Saldo SARO`  = abs(coalesce(Movimiento, 0)),
      Diferencia    = `Saldo Mayor` - `Saldo SARO`
    ) %>%
    select(
      `Cuenta Mayor` = Cuenta,
      `Cuenta SARO`  = CuentaPUC_original,
      Nombre,
      `Saldo Mayor`,
      `Saldo SARO`,
      Diferencia
    ) %>% 
      arrange(`Cuenta Mayor`) %>% 
    filter(!( `Saldo Mayor` == 0 & `Saldo SARO` == 0 ))
  
  datatable(
    df_reporte, 
    caption = htmltools::tags$caption(
      style = 'caption-side: top; text-align: center; font-weight: bold; font-size: 18px;',
      paste(
        "Conciliación acumulada SARO ",
        format(fecha_inicio_anio, "%Y-%m-%d"),
        " - ",
        format(fecha_fin_mes, "%Y-%m-%d")
      )
    ),
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv',   filename = paste0("Conciliación_", input$año_conciliacion_acumulado, "_", fecha_fin_mes)),
        list(extend = 'excel', filename = paste0("Conciliación_", input$año_conciliacion_acumulado, "_", fecha_fin_mes))
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact"
  ) %>%
    formatCurrency(columns = c(
      "Saldo SARO",
      "Saldo Mayor",
      "Diferencia"
    ), currency = "$")
}, server = FALSE)

## Tabla mensual ---------------------------------------------------------------

output$conciliacion_mensual_reporte <- renderDataTable({
  #eros_pendientes <- dbReadTable(con_pronus_dg, "CasosEros")
  
  people_soft_2 = people_soft() %>%
    filter(format(Fecha, '%Y') == input$año_conciliacion_acumulado, 
           format(Fecha, '%m') == input$mes_conciliacion)
  
  
  
  ero_ahora_t = eros_pendientes() %>% 
    mutate(
      QBruta = as.numeric(QBruta),
      FechaRegistro = as.Date(FechaRegistro),
      FechaRecuperacion = as.Date(FechaRecuperacion),
      FechaRecuperacionOtros = as.Date(FechaRecuperacionOtros)
    )
  
  EROs_conciliacion = eros() %>% 
    mutate(
      FechaRegistro         = as.Date(FechaRegistro),
      FechaRecuperacion     = as.Date(FechaRecuperacion),
      FechaRecuperacionOtros= as.Date(FechaRecuperacionOtros)
    )
  
  ero_ahora_perdida = ero_ahora_t %>% 
    group_by(ID_Caso, FechaRegistro, CuentaPUCperdida) %>% 
    reframe(Movimiento = sum(QBruta, na.rm = TRUE)) %>% 
    rename(Fecha = FechaRegistro,
           CuentaPUC = CuentaPUCperdida)
  
  ero_ahora_seguros = ero_ahora_t %>% 
    group_by(ID_Caso, FechaRecuperacion, CuentaPUCseguros) %>% 
    reframe(Movimiento = sum(QSeguros, na.rm = TRUE)) %>% 
    rename(Fecha = FechaRecuperacion,
           CuentaPUC = CuentaPUCseguros)
  
  ero_ahora_otros = ero_ahora_t %>% 
    group_by(ID_Caso, FechaRecuperacionOtros, CuentaPUCotros) %>% 
    reframe(Movimiento = sum(QOtros, na.rm = TRUE)) %>% 
    rename(Fecha = FechaRecuperacionOtros,
           CuentaPUC = CuentaPUCotros)
  
  
  
  ero_perdida = EROs_conciliacion %>% 
    group_by(ID_Ero, FechaRegistro, CuentaPUCperdida) %>% 
    reframe(Movimiento = sum(QBruta, na.rm = TRUE)) %>% 
    rename(ID_Caso = ID_Ero,
           Fecha = FechaRegistro,
           CuentaPUC = CuentaPUCperdida) %>% 
    mutate(ID_Caso = as.character(ID_Caso))
  
  ero_seguros = EROs_conciliacion %>% 
    group_by(ID_Ero, FechaRecuperacion, CuentaPUCseguros) %>% 
    reframe(Movimiento = sum(QSeguros, na.rm = TRUE)) %>% 
    rename(ID_Caso = ID_Ero,
           Fecha = FechaRecuperacion,
           CuentaPUC = CuentaPUCseguros) %>% 
    mutate(ID_Caso = as.character(ID_Caso))
  
  ero_otros = EROs_conciliacion %>% 
    group_by(ID_Ero, FechaRecuperacionOtros, CuentaPUCotros) %>% 
    reframe(Movimiento = sum(QOtros, na.rm = TRUE)) %>% 
    rename(ID_Caso = ID_Ero,
           Fecha = FechaRecuperacionOtros,
           CuentaPUC = CuentaPUCotros) %>% 
    mutate(ID_Caso = as.character(ID_Caso))
  
  
  
  
  ero_ahora = ero_ahora_perdida %>% 
    bind_rows(ero_ahora_seguros) %>% 
    bind_rows(ero_ahora_otros) %>% 
    bind_rows(ero_perdida) %>% 
    bind_rows(ero_seguros) %>% 
    bind_rows(ero_otros) %>% 
    group_by(ID_Caso, Fecha, CuentaPUC) %>% 
    reframe(Movimiento = sum(Movimiento, na.rm = TRUE)) %>% 
    filter(Movimiento != 0) %>% 
    filter(format(Fecha, '%Y') == input$año_conciliacion_acumulado, 
           format(Fecha, '%m') == input$mes_conciliacion) %>% 
    mutate(
      ID = ifelse(
        str_detect(ID_Caso, "-[0-9]+-"),
        str_extract(ID_Caso, "(?<=-)[0-9]+(?=-)"),
        ID_Caso
      )
    )
  
  cuentas_contables = cuentas_contables %>% 
    mutate(Subcuenta = as.character(Subcuenta))
  
  conciliacion <- people_soft_2 %>%
    group_by(Fecha, Cuenta, ID) %>%
    reframe(Movimiento_reporte = sum(Impte, na.rm = TRUE),
            ID = unique(ID)) %>% 
    filter(Cuenta %in% cuentas_contables$Subcuenta) %>% 
    full_join(ero_ahora, by = c("Fecha", "ID", "Cuenta" =  "CuentaPUC")) %>% 
    left_join(cuentas_contables, by = c('Cuenta' = 'Subcuenta')) %>% 
    mutate(
      Movimiento_reporte = ifelse(is.na(Movimiento_reporte), 0, Movimiento_reporte),
      Movimiento = ifelse(is.na(Movimiento), 0, Movimiento)
    ) %>%
    mutate(
      Diferencia = abs(Movimiento_reporte) - abs(Movimiento)
    ) %>% 
    rename(
      `Número de caso SARO` = ID,
      `NUMERO CUENTA` = Cuenta,
      `Movimiento reporte contable SARO` = Movimiento,
      `Movimiento consulta` = Movimiento_reporte,
      `NOMBRE CUENTA` = `Nombre cuenta`
    ) %>%
    select(
      `Número de caso SARO`, Fecha, `NUMERO CUENTA`, `NOMBRE CUENTA`,
      `Movimiento consulta`, `Movimiento reporte contable SARO`,
      Diferencia
    )
  
  datatable(
    conciliacion,
    caption = htmltools::tags$caption(
      style = 'caption-side: top; text-align: center; font-weight: bold; font-size: 18px;',
      paste(
        "Conciliación mensual SARO ",
        "Fecha Inicial: ", format(floor_date(min(people_soft_2$Fecha), "month"), "%Y-%m-%d"),
        " - ",
        "Fecha Final: ", format(ceiling_date(max(people_soft_2$Fecha), "month") - 1, "%Y-%m-%d")
      )
    ),
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = paste0("Conciliación_mensual_", input$año_conciliacion, "_", input$mes_conciliacion)),
        list(extend = 'excel', filename = paste0("Conciliación_mensual_", input$año_conciliacion, "_", input$mes_conciliacion))
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact"
  ) %>%
    formatCurrency(columns = c(
      "Movimiento consulta",
      "Movimiento reporte contable SARO",
      "Diferencia"
    ), currency = "$")
}, server = FALSE)


# La conciliacion debe poder descargar 2 archivos excel, el acumulado y el mensual

# Acumulado -> Se compara del reporte contable SARO las cuantias acumuladas con el 
# valor acumulado del libro mayor (nuevo saldo). Esto es desde el comienzo del año hasta
# la fecha de corte (contando hasta diciembre 31 de ese año)
# Por cuenta PUC

# Mensual -> Se compara con el informe de CONSULTA. Esto es mensual
# Este es por caso
# Se cruza el caso del reporte con el de consulta
# Para el campo de fecha cuando lo lleve al nuevo reporte que coincida con la fecha del
# registro de pronus
# Todos los cruces de todas las columnas tienen que coincidir entre los 2 reportes
