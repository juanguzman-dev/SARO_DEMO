# eros_pendientes_todo ahora está definido en main.R

casos_filtrados_reporte <- reactiveVal(data.frame())
datos_caso_base_reporte <- reactiveVal(data.frame())

observeEvent(input$tabsetgestor,{
  selecciones = sort(casos_por_persona_seleccionar_reporte(eros_pendientes_todo()), decreasing = TRUE)
  updateSelectizeInput(session, 'reporte_id_caso', choices = unique(selecciones), server = TRUE)
})

observeEvent(input$reporte_id_caso, {
  
  req(input$reporte_id_caso)
  
  a_num <- function(x) {
    x <- as.character(x)
    x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
    x <- gsub("\\.", "", x)
    x <- gsub(",", ".", x)
    x <- gsub("[^0-9\\.-]", "", x)
    suppressWarnings(as.numeric(x))
  }
  
  datos_caso_base <- eros_pendientes_todo() %>%
    filter(ID_Caso == input$reporte_id_caso) %>%
    mutate(
      Iteracion = suppressWarnings(as.numeric(Iteracion)),
      QBruta = a_num(QBruta),
      QSeguros = a_num(QSeguros),
      QOtros = a_num(QOtros),
      RTotal = a_num(RTotal),
      Pneta = a_num(Pneta)
    )
  
  req(nrow(datos_caso_base) > 0)
  datos_caso_base_reporte(datos_caso_base)
  
  if (substr(input$reporte_id_caso,start = 1, stop = 2) == "CE") {
    
    validos <- datos_caso_base %>%
      filter(!is.na(TipoPerdida)) %>%
      arrange(Iteracion) %>%
      mutate(
        QBruta = coalesce(QBruta, 0),
        QSeguros = coalesce(QSeguros, 0),
        QOtros = coalesce(QOtros, 0),
        `Cuantía Bruta acumulada` = cumsum(QBruta),
        `Cuantía Recuperada por Seguros acumulada` = cumsum(QSeguros),
        `Cuantía Otras Recuperaciones acumulada` = cumsum(QOtros),
        `Cuantía Neta de Recuperaciones acumulada` = `Cuantía Recuperada por Seguros acumulada` + `Cuantía Otras Recuperaciones acumulada`,
        `Perdida Neta acumulada` = `Cuantía Bruta acumulada` - `Cuantía Neta de Recuperaciones acumulada`
      )
    
    casos_filtrados <- datos_caso_base %>%
      left_join(validos %>%
                  select(ID_Caso, Iteracion, 
                         `Cuantía Bruta acumulada`,
                         `Cuantía Recuperada por Seguros acumulada`,
                         `Cuantía Otras Recuperaciones acumulada`,
                         `Cuantía Neta de Recuperaciones acumulada`,
                         `Perdida Neta acumulada`),
                by = c("ID_Caso", "Iteracion")) %>%
      left_join(organigrama, by = c("Proceso" = "ID_Subproceso"))
    
    cols <- c("ID_Caso", "Tipo", "FechaI", "FechaF", "FechaD", "RON1", "RON2", "RON3",
              "Linea1", "Linea2", "ID_Macroproceso", "Macroproceso", "ID_Proceso", "Detalle_Proceso", 
              "Proceso", "Subproceso", "Descripcion_Ero", "Producto", "TipoPerdida", "FechaRegistro",
              "Divisa", "QBruta", "Cuantía Bruta acumulada", "CuentaPUCperdida", "FechaRecuperacion", "QSeguros",
              "Cuantía Recuperada por Seguros acumulada", "CuentaPUCseguros", "FechaRecuperacionOtros", "QOtros", 
              "Cuantía Otras Recuperaciones acumulada", "CuentaPUCotros", "RTotal", "Cuantía Neta de Recuperaciones acumulada",
              "Pneta", "Perdida Neta acumulada", "Departamento", "Municipio", "Prioridad", "Area", "Canal", 
              "Riesgo", "GestorCaso", "Usuario", "Estado", "FechaReportado", "Iteracion")
    
    casos_filtrados = casos_filtrados[, cols] %>% 
      mutate(
        FechaI = format(as.POSIXct(FechaI, tz = "UTC"), "%Y-%m-%d %H:%M", tz = "America/Bogota", usetz = FALSE),
        FechaF = format(as.POSIXct(FechaF, tz = "UTC"), "%Y-%m-%d %H:%M", tz = "America/Bogota", usetz = FALSE),
        FechaD = format(as.POSIXct(FechaD, tz = "UTC"), "%Y-%m-%d %H:%M", tz = "America/Bogota", usetz = FALSE),
        FechaRegistro = format(as.Date(FechaRegistro, tz = "UTC"), "%Y-%m-%d", tz = "America/Bogota"),
        FechaRecuperacionOtros = format(as.Date(FechaRecuperacionOtros, tz = "UTC"), "%Y-%m-%d", tz = "America/Bogota"),
        FechaRecuperacion = format(as.Date(FechaRecuperacion, tz = "UTC"), "%Y-%m-%d", tz = "America/Bogota"),
        FechaReportado = format(as.Date(FechaReportado, tz = "UTC"), "%Y-%m-%d", tz = "America/Bogota"),
        CuentaPUCperdida = ifelse(
          is.na(CuentaPUCperdida),
          CuentaPUCperdida,
          format(as.numeric(CuentaPUCperdida), scientific = FALSE, trim = TRUE)
        ),
        CuentaPUCseguros = ifelse(
          is.na(CuentaPUCseguros),
          CuentaPUCseguros,
          format(as.numeric(CuentaPUCseguros), scientific = FALSE, trim = TRUE)
        ),
        CuentaPUCotros = ifelse(
          is.na(CuentaPUCotros),
          CuentaPUCotros,
          format(as.numeric(CuentaPUCotros), scientific = FALSE, trim = TRUE)
        )
      ) %>% 
      arrange(Iteracion)
    
    colnames(casos_filtrados)[colnames(casos_filtrados) == "ID_Caso"] <- "ID del Caso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaI"] <- "Fecha de Inicio"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaF"] <- "Fecha de Finalización"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaD"] <- "Fecha de Descubrimiento"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RON1"] <- "Nivel 1"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RON2"] <- "Nivel 2"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RON3"] <- "Nivel 3"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Linea1"] <- "Linea Operativa Nivel 1"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Linea2"] <- "Linea Operativa Nivel 2"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Proceso"] <- "ID Subroceso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "TipoPerdida"] <- "Tipo de Perdida"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaRegistro"] <- "Fecha registro contable de Perdida"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QBruta"] <- "Cuantía Bruta"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCseguros"] <- "Cuenta PUC Monto Recuperado por Seguros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QSeguros"] <- "Cuantía Recuperada por Seguros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaRecuperacionOtros"] <- "Fecha registro contable de Otras Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCotros"] <- "Cuenta PUC Monto Recuperado por Otros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QOtros"] <- "Cuantía Otras Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RTotal"] <- "Cuantía Neta de Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Pneta"] <- "Perdida Neta"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Riesgo"] <- "Codigo del Riesgo"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "GestorCaso"] <- "Gestor del Caso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaReportado"] <- "Fecha Reportado"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Usuario"] <- "Registrado por"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCperdida"] <- "Cuenta PUC Monto Perdida"
    
    casos_filtrados_reporte(casos_filtrados)
  }
  
  output$tabla_resumen_reporteria <- renderDataTable({
    
    casos_filtrados <- casos_filtrados_reporte()
    if (is.null(casos_filtrados) || nrow(casos_filtrados) == 0) {
      return(DT::datatable(
        data.frame(Mensaje = "No hay datos para mostrar"),
        options = list(dom = 't'),
        rownames = FALSE
      ))
    }
    
    datatable(
      casos_filtrados %>% select(-Iteracion),
      extensions = 'Buttons',
      options = list(
        dom = 'Bfrtip',
        scrollX = TRUE,
        scrollY = '300px',
        autoWidth = TRUE,
        pageLength = 30,
        buttons = list(
          list(extend = 'csv', filename = paste0("Reporte_", input$reporte_id_caso)),
          list(extend = 'excel', filename = paste0("Reporte_", input$reporte_id_caso))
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
        "Cuantía Bruta",
        "Cuantía Bruta acumulada",
        "Cuantía Recuperada por Seguros",
        "Cuantía Recuperada por Seguros acumulada",
        "Cuantía Otras Recuperaciones",
        "Cuantía Otras Recuperaciones acumulada",
        "Cuantía Neta de Recuperaciones",
        "Cuantía Neta de Recuperaciones acumulada",
        "Perdida Neta",
        "Perdida Neta acumulada"
      ), currency = "$")
  })
})

output$seguimiento_matriz_eventos <- downloadHandler(
  filename = function(){
    paste("Matriz de seguimiento a eventos Pronus.xlsx")
  },
  content = function(file) {
    datos_plan_actualizados <- plan_accion_pendiente()
    casos_filtrados <- casos_filtrados_reporte()
    req(nrow(casos_filtrados) > 0)
    casos_filtrados = casos_filtrados %>% 
      left_join(organigrama, by = c("Proceso" = "ID_Subproceso")) %>% 
      select(-RON1, -RON2, -RON3, -Linea1, -Linea2) %>% 
      arrange(Iteracion) %>%
      arrange(ID_Caso)
    
    colnames(casos_filtrados)[colnames(casos_filtrados) == "ID_Caso"] <- "ID del Caso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaI"] <- "Fecha de Inicio"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaF"] <- "Fecha de Finalización"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaD"] <- "Fecha de Descubrimiento"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Proceso"] <- "ID Proceso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "TipoPerdida"] <- "Tipo de Perdida"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaRegistro"] <- "Fecha registro contable de Perdida"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QBruta"] <- "Cuantía Bruta"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCseguros"] <- "Cuenta PUC Monto Recuperado por Seguros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QSeguros"] <- "Cuantía Recuperada por Seguros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaRecuperacionOtros"] <- "Fecha registro contable de Otras Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCotros"] <- "Cuenta PUC Monto Recuperado por Otros"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "QOtros"] <- "Cuantía Otras Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RTotal"] <- "Cuantía Neta de Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Pneta"] <- "Perdida Neta"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "RTotal"] <- "Cuantía Neta de Recuperaciones"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Riesgo"] <- "Codigo del Riesgo"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "GestorCaso"] <- "Gestor del Caso"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "FechaReportado"] <- "Fecha Reportado"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "Usuario"] <- "Registrado por"
    colnames(casos_filtrados)[colnames(casos_filtrados) == "CuentaPUCperdida"] <- "Cuenta PUC Monto Perdida"
    write.xlsx(casos_filtrados, file)
  }
)

output$seguimiento_matriz_eventos_estructura <- downloadHandler(
  filename = function(){
    paste("Matriz de seguimiento a eventos.xlsx")
  },
  content = function(file) {
    seguimiento <- seguimiento_ero_poll() %>% 
      mutate(FechaReportado = format(as.POSIXct(FechaReportado, tz = "UTC"),
                                     "%Y-%m-%d %H:%M", tz = "America/Bogota")) %>% 
      arrange(ID_Caso) %>% 
      rename("Numero del Evento" = ID_Caso,
             "Fecha" = FechaReportado,
             "Evento Notificado a Contabilidad" = Notificado,
             "Tipo de Información" = Tipo_info,
             "Motivo Cierre" = Motivo_cierre)
    
    write.xlsx(seguimiento,file)
  }
)

# Modal Resumen Ero -------------------------------------------------------

observeEvent(input$modal_ero_reporteria, {
  showModal(
    modalDialog(
      title = "Detalle del ERO",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      fluidRow(
        column(
          12, h2(paste("Información del evento", input$reporte_id_caso), align = 'center')
        )
      ),
      br(),
      fluidRow(
        column(5, htmlOutput("caso_registrado_modal_reporte")),
        column(2),
        column(5, htmlOutput("gestor_caso_modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("numero_caso_modal_reporte")),
        column(2),
        column(5, htmlOutput("Fecha_hora_modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("Subproceso_modal_reporte")),
        column(2),
        column(5, htmlOutput("Tipo_Caso_Modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("linea1_modal_reporte")),
        column(2),
        column(5, htmlOutput("linea2_modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("Departamento_modal_reporte")),
        column(2),
        column(5, htmlOutput("Municipio_modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("Estado_final_modal_reporte")),
        column(2),
        column(5, htmlOutput("Area_modal_reporte"))
      ),
      fluidRow(
        column(5, htmlOutput("Producto_final_modal_reporte")),
        column(2),
        column(5, htmlOutput("Canal_final_modal_reporte"))
      ),
      br(),
      tabsetPanel(
        tabPanel("Información Básica", 
                 fluidRow(
                   column(4, h3('Tipo de perdida'), align = 'center'),
                   column(4, h3('Cuentas PUC afectadas'), align = 'center'),
                   column(4, h3('Perdida total'), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput('modal_tipo_perdida_reporte'), align = 'center'),
                   column(4, textOutput('modal_cuentas_PUC_reporte'), align = 'center'),
                   column(4, textOutput('modal_perdida_total_reporte'), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Fecha Perdida"), align = 'center'),
                   column(4, h3("Fecha Recuperación Seguros"), align = 'center'),
                   column(4, h3("Fecha Recuperación Otros"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("fecha_contable_modal_reporte"), align = 'center'),
                   column(4, textOutput("fecha_recup_seguros_modal_reporte"), align = 'center'),
                   column(4, textOutput("fecha_recup_otros_modal_reporte"), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Mensajes Enviados"), align = 'center'),
                   column(4, h3("Usuarios Escritos"), align = 'center'),
                   column(4, h3("Archivos Enviados"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("men_env_modal_reporte"), align = 'center'),
                   column(4, textOutput("usuarios_env_modal_reporte"), align = 'center'),
                   column(4, textOutput("archivos_env_modal_reporte"), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Fecha Inicio"), align = 'center'),
                   column(4, h3("Fecha Finalización"), align = 'center'),
                   column(4, h3("Fecha Descubrimiento"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("fecha_i_modal_reporte"), align = 'center'),
                   column(4, textOutput("fecha_f_modal_reporte"), align = 'center'),
                   column(4, textOutput("fecha_d_modal_reporte"), align = 'center')
                 ),
                 fluidRow(
                   column(5, h3("Detalle del evento"), align = 'center'),
                   column(1),
                   column(5, h3("Detalle del riesgo"), align = 'center')
                 ),
                 fluidRow(
                   column(5, uiOutput("detalle_evento_modal_reporte"), align = 'center'),
                   column(1),
                   column(5, uiOutput("detalle_riesgo_reporte"), align = 'center')
                 )
        ),
        tabPanel("Contabilidad",
                 br(),
                 fluidRow(
                   column(1),
                   column(
                     10, div(withLoader(
                       dataTableOutput('tabla_informe_contable_individual_modal_reporte'), type = 'image', loader = 'loader.gif'
                     ), style = "font-size:85%")
                   ),
                   column(1)
                 )
        ),
        tabPanel("Seguimiento Mensajes",
                 br(),
                 fluidRow(
                   column(1),
                   column(
                     10, div(withLoader(
                       dataTableOutput('seguimiento_mensajes_modal_reporte'), type = 'image', loader = 'loader.gif'
                     ), style = "font-size:85%")
                   ),
                   column(1)
                 )
        ),
        tabPanel("Seguimiento ERO",
                 br(),
                 fluidRow(
                   column(1),
                   column(
                     10, div(withLoader(
                       dataTableOutput('seguimiento_ERO_modal_reporte'), type = 'image', loader = 'loader.gif'
                     ), style = "font-size:85%")
                   ),
                   column(1)
                 )
        ),
        tabPanel("Plan de Acción",
                 br(),
                 fluidRow(
                   column(1),
                   column(
                     10, div(withLoader(
                       dataTableOutput('plan_accion_modal_reporte'), type = 'image', loader = 'loader.gif'
                     ), style = "font-size:85%")
                   ),
                   column(1)
                 )
        )
      )
    )
  )
})

observeEvent(input$reporte_id_caso, {
  
  datos_caso_base <- datos_caso_base_reporte()
  req(nrow(datos_caso_base) > 0)
  
  contabilidad <- fn_conta_eros_individual(eros_pendientes_todo(), input$reporte_id_caso) %>% 
    arrange(Iteracion)
  
  output$modal_tipo_perdida_reporte <- renderText({
    
    tipo_perdida = "B"
    if (nrow(contabilidad) == 0) {
      tipo_perdida = 'No Tiene'
    }
    if ("A" %in% contabilidad$TipoPerdida) {
      tipo_perdida = "A"
    }
    tipo_perdida
  })
  
  output$modal_cuentas_PUC_reporte <- renderText({
    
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
  
  output$modal_perdida_total_reporte <- renderText({
    
    if (nrow(contabilidad) == 0) {
      perdida = 'No Tiene'
    }
    else {
      perdida = scales::dollar(as.numeric(tail(contabilidad$`Perdida Neta acumulada`, 1)))
    }
  })
  
  output$caso_registrado_modal_reporte <- renderText({
    no_modificado = eros_pendientes_todo() %>% 
      filter(ID_Caso == input$reporte_id_caso) %>% 
      filter(Estado == 'Reportado')
    
    modificado = eros_pendientes_todo() %>% 
      filter(ID_Caso == input$reporte_id_caso) %>% 
      filter(Estado == 'En edición')
    
    if (nrow(no_modificado) != 0) {
      registro <- no_modificado %>%
        distinct(Usuario) %>%
        pull(Usuario) %>%
        first()
    }
    else {
      registro <- modificado %>%
        distinct(Usuario) %>%
        pull(Usuario) %>%
        first()
    }
    if (length(registro) == 0 || is.na(registro)) {
      registro = eros_pendientes_todo() %>%
        filter(ID_Caso == input$reporte_id_caso) %>%
        filter(FechaReportado == min(FechaReportado)) %>%
        distinct(Usuario) %>%
        pull(Usuario) %>%
        first()
    }
    paste0("<b>Registrado por:</b> ", registro)
  })
  
  ultimo_registro_base <- datos_caso_base %>%
    filter(!is.na(Iteracion))
  
  if (nrow(ultimo_registro_base) > 0) {
    ultimo_registro <- ultimo_registro_base %>%
      filter(Iteracion == max(Iteracion, na.rm = TRUE)) %>%
      slice(1)
  } else {
    ultimo_registro <- datos_caso_base %>%
      slice(1)
  }
  
  output$gestor_caso_modal_reporte <- renderText({
    gestor = ultimo_registro %>% pull(GestorCaso)
    HTML(paste0("<b>Gestor del evento:</b> ", gestor))
  })
  
  output$numero_caso_modal_reporte <- renderText({
    id = ultimo_registro %>% 
      pull(ID_Caso) %>% 
      sub(".*-(\\d+)-.*", "\\1", .)
    HTML(paste0("<b>Evento Nro:</b> ", id))
  })
  
  output$Fecha_hora_modal_reporte <- renderText({
    fecha <- eros_pendientes_todo() %>% 
      filter(ID_Caso == input$reporte_id_caso) %>% 
      filter(FechaReportado == min(FechaReportado)) %>% 
      slice(1) %>% 
      pull(FechaReportado)
    HTML(paste0("<b>Fecha y hora del Reporte del Evento:</b> ", format(as.POSIXct(fecha, tz = "UTC"), tz = "America/Bogota", usetz = FALSE)))
  })
  
  output$Subproceso_modal_reporte <- renderText({
    pr = ultimo_registro %>% pull(Proceso)
    sub = organigrama %>% filter(ID_Subproceso == pr) %>% pull(Subproceso)
    HTML(paste0("<b>Subproceso del Riesgo:</b> ", sub))
  })
  
  output$Tipo_Caso_Modal_reporte <- renderText({
    tipo = ultimo_registro %>% pull(Tipo)
    HTML(paste0("<b>Tipo:</b> ", tipo))
  })
  
  output$linea1_modal_reporte <- renderText({
    linea1 = ultimo_registro %>% pull(Linea1)
    HTML(paste0("<b>Linea operativa nivel 1:</b> ", linea1))
  })
  
  output$linea2_modal_reporte <- renderText({
    linea2 = ultimo_registro %>% pull(Linea2)
    HTML(paste0("<b>Linea operativa nivel 2:</b> ", linea2))
  })
  
  output$Departamento_modal_reporte <- renderText({
    departamento = ultimo_registro %>% pull(Departamento)
    HTML(paste0("<b>Departamento:</b> ", departamento))
  })
  
  output$Municipio_modal_reporte <- renderText({
    mun = ultimo_registro %>% pull(Municipio)
    HTML(paste0("<b>Municipio:</b> ", mun))
  })
  
  output$Estado_final_modal_reporte <- renderText({
    estado = ultimo_registro %>% pull(Estado)
    HTML(paste0("<b>Estado:</b> ", estado))
  })
  
  output$Area_modal_reporte <- renderText({
    area = ultimo_registro %>% pull(Area)
    HTML(paste0("<b>Area:</b> ", area))
  })
  
  output$Producto_final_modal_reporte <- renderText({
    Producto = ultimo_registro %>% pull(Producto)
    HTML(paste0("<b>Producto:</b> ", Producto))
  })
  
  output$Canal_final_modal_reporte <- renderText({
    Canal = ultimo_registro %>% pull(Canal)
    HTML(paste0("<b>Canal:</b> ", Canal))
  })
  
  output$men_env_modal_reporte <- renderText({
    men = mensajes_ero() %>%
      filter(ID_Caso == input$reporte_id_caso)
    men = nrow(men)
  })
  
  output$fecha_contable_modal_reporte <- renderText({
    FechaR = contabilidad %>% pull(FechaRegistro)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })
  
  output$fecha_recup_seguros_modal_reporte <- renderText({
    FechaR = contabilidad %>% pull(FechaRecuperacion)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })
  
  output$fecha_recup_otros_modal_reporte <- renderText({
    FechaR = contabilidad %>% pull(FechaRecuperacionOtros)
    if (all(is.na(FechaR))) {
      fecha = 'No Tiene'
    }
    else {
      fecha = paste(na.omit(as.character(FechaR)), collapse = ", ")
    }
    fecha
  })
  
  output$usuarios_env_modal_reporte <- renderText({
    men = mensajes_ero() %>%
      filter(ID_Caso == input$reporte_id_caso)
    if (nrow(men) == 0) {
      usu = "No hay"
    }
    else {
      usuarios = men %>% pull(Receptor)
      usu = paste(unique(usuarios), collapse  = ", ")
    }
    usu
  })
  
  output$archivos_env_modal_reporte <- renderText({
    men <- mensajes_ero() %>%
      filter(ID_Caso == input$reporte_id_caso) %>% 
      filter(!(is.na(Archivo)) & Archivo != "")
    
    if (nrow(men) == 0) {
      archivo <- "No hay"
    } else {
      archivo <- paste("Número de archivos:", nrow(men))
    }
    
    archivo
  })
  
  output$fecha_i_modal_reporte <- renderText({
    fecha <- ultimo_registro %>% pull(FechaI)
    format(as.POSIXct(fecha, tz = "UTC"),
           tz = "America/Bogota",
           usetz = FALSE,
           format = "%Y-%m-%d %H:%M")
  })
  
  output$fecha_f_modal_reporte <- renderText({
    fecha <- ultimo_registro %>% pull(FechaF)
    format(as.POSIXct(fecha, tz = "UTC"),
           tz = "America/Bogota",
           usetz = FALSE,
           format = "%Y-%m-%d %H:%M")
  })
  
  output$fecha_d_modal_reporte <- renderText({
    fecha <- ultimo_registro %>% pull(FechaD)
    format(as.POSIXct(fecha, tz = "UTC"),
           tz = "America/Bogota",
           usetz = FALSE,
           format = "%Y-%m-%d %H:%M")
  })
  
  output$detalle_evento_modal_reporte <- renderUI({
    tags$div(
      style = "white-space: pre-wrap; word-break: break-word;",
      ultimo_registro %>% slice(1) %>% pull(Descripcion_Ero)
    )
  })
  
  output$detalle_riesgo_reporte <- renderUI({
    riesgo <- ultimo_registro %>% pull(Riesgo)
    detalle <- riesgos_colte_poll() %>% 
      filter(ID_Riesgo_Subproceso == riesgo) %>% 
      pull(Detalle)
    
    tags$div(
      style = "white-space: pre-wrap; word-break: break-word;",
      detalle
    )
  })
  
  output$tabla_informe_contable_individual_modal_reporte <- renderDataTable(
    fn_tabla_conta_modal(eros_pendientes_todo(), input$reporte_id_caso)
  )
  
  output$seguimiento_mensajes_modal_reporte <- renderDataTable(
    fn_tabla_seguimiento_modal(mensajes_ero(), input$reporte_id_caso)
  )
  
  output$seguimiento_ERO_modal_reporte <- renderDataTable(
    fn_tabla_seguimiento_eros_modal(seguimiento_ero_poll(), input$reporte_id_caso)
  )
  
  output$plan_accion_modal_reporte <- renderDataTable({
    plan_actualizado_trigger()
    
    datos_plan_actualizados <- plan_accion_pendiente()
    fn_tabla_plan_modal(datos_plan_actualizados, input$reporte_id_caso)
  })
})

