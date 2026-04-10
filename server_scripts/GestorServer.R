
# Ocultar y/o mostrar campos ----------------------------------------------

## Creacion ---------------------------------------------------------------

observeEvent(input$gestor_id_caso,{
  if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CR"){
    shinyjs::show(id = "gestionar_riesgos")
    shinyjs::hide(id = "gestionar_controles")
    shinyjs::hide(id= "asociar_controles")
    shinyjs::hide(id = "gestionar_eros")
    shinyjs::hide(id = "informacion_general")
    shinyjs::hide(id = "gestor_cambiar_responsable")
    shinyjs::hide(id = "creador_ero")
    shinyjs::hide(id = "guardar_gestion_ero")
    
  } else if (substr(input$gestor_id_caso,start = 1, stop = 2) == "AC"){
    shinyjs::hide(id = "gestionar_riesgos")
    shinyjs::hide(id = "gestionar_controles")
    shinyjs::show(id= "asociar_controles")
    shinyjs::hide(id = "gestionar_eros")
    shinyjs::hide(id = "informacion_general")
    shinyjs::hide(id = "gestor_cambiar_responsable")
    shinyjs::hide(id = "creador_ero")
    shinyjs::hide(id = "guardar_gestion_ero")
    
  } #else if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE" & persona() != "Pedro Ocampo") { #ESTO ES PARA OCULTAR A PEDRO
    else if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE") {
    shinyjs::hide(id = "gestionar_riesgos")
    shinyjs::hide(id = "gestionar_controles")
    shinyjs::hide(id= "asociar_controles")
    shinyjs::show(id = "gestionar_eros")
    shinyjs::hide(id = "informacion_general")
    shinyjs::show(id = "creador_ero")
    shinyjs::show(id = "guardar_gestion_ero")
    if (director_val() != 0) {
      shinyjs::show(id = "gestor_cambiar_responsable")
    }
  } else if(substr(input$gestor_id_caso,start = 1, stop = 2) == "CC"){
    shinyjs::hide(id = "gestionar_riesgos")
    shinyjs::show(id = "gestionar_controles")
    shinyjs::hide(id= "asociar_controles")
    shinyjs::hide(id = "gestionar_eros")
    shinyjs::hide(id = "informacion_general")
    shinyjs::hide(id = "gestor_cambiar_responsable")
    shinyjs::hide(id = "creador_ero")
    shinyjs::hide(id = "guardar_gestion_ero")
    
  } else if(is.null(input$gestor_id_caso )){
    shinyjs::hide(id = "gestionar_riesgos")
    shinyjs::hide(id = "gestionar_controles")
    shinyjs::hide(id= "asociar_controles")
    shinyjs::hide(id = "gestionar_eros")
    shinyjs::hide(id = "informacion_general")
    shinyjs::hide(id = "gestor_cambiar_responsable")
    shinyjs::hide(id = "creador_ero")
    shinyjs::hide(id = "guardar_gestion_ero")
  }
  else if (input$gestor_id_caso == "-") {
    shinyjs::hide(id = "gestionar_riesgos")
    shinyjs::hide(id = "gestionar_controles")
    shinyjs::hide(id= "asociar_controles")
    shinyjs::hide(id = "gestionar_eros")
    shinyjs::show(id = "informacion_general")
    shinyjs::hide(id = "gestor_cambiar_responsable")
    shinyjs::hide(id = "creador_ero")
    shinyjs::hide(id = "guardar_gestion_ero")
  }   

  #print(input$gestor_id_caso)
  
})

## Modificacion ----------------------------------------------------------------

observeEvent(input$gestor_modificar_id_caso, {
  if(startsWith(input$gestor_modificar_id_caso, "MR-")) {
    shinyjs::show(id = "gestionar_todos_casos_modificar")
    shinyjs::show(id = "gestionar_riesgos_modificar")
    shinyjs::show(id = "inhabilitar_mod")
    shinyjs::hide(id = "gestionar_controles_general_modificar")
    shinyjs::hide(id = "gestionar_riesgos_sub_modificar")
    shinyjs::hide(id = "no_casos_modificar")
  }
  else if (startsWith(input$gestor_modificar_id_caso, "MRS-")) {
    shinyjs::show(id = "gestionar_todos_casos_modificar")
    shinyjs::show(id = "gestionar_riesgos_sub_modificar")
    shinyjs::show(id = "inhabilitar_mod")
    shinyjs::hide(id = "gestionar_riesgos_modificar")
    shinyjs::hide(id = "gestionar_controles_general_modificar")
    shinyjs::hide(id = "no_casos_modificar")
  }
  else if (startsWith(input$gestor_modificar_id_caso, "MC-")) {
    shinyjs::show(id = "gestionar_todos_casos_modificar")
    shinyjs::show(id = "gestionar_controles_general_modificar")
    shinyjs::show(id = "inhabilitar_mod")
    shinyjs::hide(id = "gestionar_riesgos_modificar")
    shinyjs::hide(id = "gestionar_riesgos_sub_modificar")
    shinyjs::hide(id = "no_casos_modificar")
  }
  else if (input$gestor_modificar_id_caso == "-") {
    shinyjs::hide(id = "gestionar_todos_casos_modificar")
    shinyjs::hide(id = "inhabilitar_mod")
    shinyjs::show(id = "no_casos_modificar")
  }
})


# Ocultar tabs  -----------------------------------------------------------


observeEvent(persona(), {
  req(persona())
  if (persona() %in% organigramaSARO$NOMBRE) {
    showTab(inputId = 'tabsetgestor', target = 'casos_aprobacion')
    showTab(inputId = 'tabsetgestor', target = 'gestionar_casos')
    showTab(inputId = 'tabsetgestor', target = 'seguimiento_gestor')
    showTab(inputId = 'tabsetgestor', target = 'contabilidad_gestor')
    showTab(inputId = 'tabsetgestor', target = 'plan_de_accion_tab')
    showTab(inputId = 'tabsetgestor', target = 'reporteria_tab')
    
    # showTab(inputId = "full_page", target = "RiesgosUI")
    # showTab(inputId = "full_page", target = "ControlesUI")
    # showTab(inputId = "full_page", target = "EstadisticasDescrivasUI")
  }
  else {
    
    # hideTab(inputId = "full_page", target = "RiesgosUI")
    # hideTab(inputId = "full_page", target = "ControlesUI")
    # hideTab(inputId = "full_page", target = "EstadisticasDescrivasUI")
    
    aprobador_val <- organigramaCOLTE %>% filter(NOMBRE == persona()) %>% pull(APROBADOR)
    if (length(aprobador_val) > 0 && aprobador_val[1] == 1) {
      
      showTab(inputId = 'tabsetgestor', target = 'casos_aprobacion')
      showTab(inputId = 'tabsetgestor', target = 'gestionar_casos')
      showTab(inputId = 'tabsetgestor', target = 'seguimiento_gestor')
      hideTab(inputId = 'tabsetgestor', target = 'contabilidad_gestor')
      hideTab(inputId = 'tabsetgestor', target = 'plan_de_accion_tab')
      hideTab(inputId = 'tabsetgestor', target = 'reporteria_tab')
    }
    else {
      hideTab(inputId = 'tabsetgestor', target = 'casos_aprobacion')
      hideTab(inputId = 'tabsetgestor', target = 'gestionar_casos')
      showTab(inputId = 'tabsetgestor', target = 'seguimiento_gestor')
      hideTab(inputId = 'tabsetgestor', target = 'contabilidad_gestor')
      hideTab(inputId = 'tabsetgestor', target = 'plan_de_accion_tab')
      hideTab(inputId = 'tabsetgestor', target = 'reporteria_tab')
    }
  }
})

# Para mostrar si cerrar el caso -----------------------------------------------

observeEvent(input$gestor_id_caso, {
  
  if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE") {
    tabla_gestor <- casos_activos() %>% 
      filter(ID_Caso == input$gestor_id_caso)
    
    if (all(tabla_gestor$Aprobacion == 1) & director_val() != 0) {
      shinyjs::hide(id = "informacion_general_subir")
      shinyjs::show(id = "cerrar_ero")
      # shinyjs::show(id = "gestor_comentario")
      updateSelectInput(session, "gestor_cambiar_responsable", selected = tabla_gestor$Nombre)
    }
    else {
      shinyjs::show(id = "informacion_general_subir")
      shinyjs::hide(id = "cerrar_ero")
      # shinyjs::hide(id = "gestor_comentario")
    }
  }
  else {
    shinyjs::show(id = "informacion_general_subir")
    shinyjs::hide(id = "cerrar_ero")
    shinyjs::hide(id = "cerrar_ero")
  }
})

# Mostrar comentario

# observeEvent(input$gestor_comentario, {
#   if (input$gestor_comentario == 'Sí') {
#     shinyjs::show(id = "comentario_gestor")
#   }
#   else {
#     shinyjs::hide(id = "comentario_gestor")
#   }
# })


# creador del ero ---------------------------------------------------------

observeEvent(input$gestor_id_caso, {
  if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE") {
    modificado_actual <- casos_activos() %>%
      filter(ID_Caso == input$gestor_id_caso) %>%
      filter(Iteracion == max(as.numeric(Iteracion))) %>%
      slice(1) %>%
      pull(Modificado)
    if (modificado_actual == 0) { # No es un caso para modificar
      output$ero_creator <- renderText({
        registro <- eros_pendientes() %>%
          filter(ID_Caso == input$gestor_id_caso) %>%
          filter(Estado == 'Reportado') %>% 
          pull(Usuario)
      })
    }
    else {
      output$ero_creator <- renderText({
        registro <- eros_pendientes() %>%
          filter(ID_Caso == input$gestor_id_caso) %>%
          filter(Estado == 'En edición') %>% 
          pull(Usuario)
      })
    }
  }
})

# Cambiar boton aprobación ------------------------------------------------

observeEvent(input$aprobacion_gestor, {
  if(input$aprobacion_gestor == 'No') {
    shinyjs::hide(id = "gestionar_todos_casos")
    shinyjs::hide(id = "cerra_ero_tipo_cierre")
    
    if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE" & director_val() == 0) {
      
      # Si no es el director y es caso CE y no se aprueba se delega
      
      shinyjs::show(id = "gestor_cambiar_responsable")
      
      output$submit.button <- renderUI({
        actionButton("subir_gestion", "Delegar caso", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")})
    }
    else {
      output$submit.button <- renderUI({
        actionButton("subir_gestion", "No aprobar caso", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")})
    }
  }
  else {
    shinyjs::show(id = "gestionar_todos_casos")
    shinyjs::show(id = "cerra_ero_tipo_cierre")
    
    output$submit.button <- renderUI({
      actionButton("subir_gestion", "Aprobar caso", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")
    })
    if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE" & director_val() == 0) {
      
      # Si no es el director y es caso CE y se aprueba se oculta
      
      shinyjs::hide(id = "gestor_cambiar_responsable")
    }
  }
})



# Cambia la probabilidad e impacto de riesgo --------------------------------------

observeEvent(input$cambiar_probabilidad_riesgo, {
  if(!is.na(input$cambiar_probabilidad_riesgo)) {
    if(input$cambiar_probabilidad_riesgo > 5) {
      updateNumericInput(session, "cambiar_probabilidad_riesgo", value = 5)
    } else if (input$cambiar_probabilidad_riesgo < 1){
      updateNumericInput(session, "cambiar_probabilidad_riesgo", value = 1)
    }
  } else {
    updateNumericInput(session, "cambiar_probabilidad_riesgo", value = 1)
  }
})

observeEvent(input$cambiar_impacto_riesgo, {
  if(!is.na(input$cambiar_impacto_riesgo)) {
    if(input$cambiar_impacto_riesgo > 5) {
      updateNumericInput(session, "cambiar_impacto_riesgo", value = 5)
    } else if (input$cambiar_impacto_riesgo < 1){
      updateNumericInput(session, "cambiar_impacto_riesgo", value = 1)
    }
  } else {
    updateNumericInput(session, "cambiar_impacto_riesgo", value = 1)
  }
})

output$cc_alaga_control_putaje = renderText({
  fn_calificacion_control(input$cambiar_colte_tipo_control, input$cambiar_colte_clase_control, input$cambiar_colte_documentacion_control,
                          input$cambiar_colte_evidencia_control, input$cambiar_colte_complejidad_control,input$cambiar_colte_autoevaluacion, 
                          input$cambiar_colte_responsable_control)
})

observeEvent(input$tabsetgestor,{
  
  selecciones = c(casos_por_persona_seleccionar(casos_activos(),persona()), "-")
  updateSelectInput(session, 'gestor_id_caso', choices = unique(selecciones), selected = '-')
  
})




observeEvent(input$gestor_id_caso, {
  req(input$gestor_id_caso)
  if (substr(input$gestor_id_caso,start = 1, stop = 2) == "CE") {
    ID = fn_informacion_ero(input$gestor_id_caso, eros_pendientes())[[10]]
    fila = which(organigrama$ID_Subproceso == ID)
    SUB = organigrama[fila, 'Subproceso']
    req(SUB)
    lista_riesgo <- riesgos_colte %>% 
      filter(riesgos_colte$Subproceso == SUB)
    lista_riesgo <- lista_riesgo$ID_Riesgo_Subproceso %>% 
      `names<-`(lista_riesgo$Detalle)
    
    if (length(lista_riesgo) == 0) {
      updateSelectInput(session, "cambiar_riesgo_casos", choices = "NA")
    } else {
      updateSelectInput(session, "cambiar_riesgo_casos", choices = lista_riesgo) 
    } 
  }
  
  output$id_riesgo_escogido_gestor = renderText({
    as.character(input$cambiar_riesgo_casos)
  })
})


# observeEvent(input$cambiar_proceso_asociado,{
#   
#   selected_proceso <-input$cambiar_proceso_asociado
#   update_choices <- organigrama %>%
#     filter(Detalle_Proceso == selected_proceso)
# 
#   respuesta = unique(update_choices$Subproceso)
#   updateSelectInput(session, "cambiar_subproceso_asociado", choices = respuesta)
# 
# })


output$gestor_riesgo_actual <- renderText({
  as.character(round(as.numeric(input$cambiar_probabilidad_riesgo)* as.numeric(input$cambiar_impacto_riesgo), 2))
})

output$cambiar_gestor_nivel_actual_riesgo <- renderUI({
  
  tryCatch({
  severidad = calculo_severidad(input$cambiar_probabilidad_riesgo, input$cambiar_impacto_riesgo)
  r_nivel = severidad[[1]]
  color = severidad[[2]]
  
  tag <- tags$span(style = paste0("color:", color, "; font-weight: bold;"), r_nivel)
  tag
  }, error = function(e) {
    return('')
  })
})


# Tabla de casos por aprobación -------------------------------------------

output$director_eros <- renderUI({
  req(persona())
  req(director_val())
  
  if (director_val() != 0) {
    tagList(
      fluidRow(
        align = "center",
        column(
          3,
          radioButtons(
            inputId = "acciones_eros", label = NULL, 
            choices = c("Asignar", "Aprobar", "Cerrar"),
            selected = "Asignar",
            inline = TRUE
          )
        ),
        column(3),
        column(3)
      ),
      fluidRow(
        align = "center",
        withLoader(
          reactableOutput("tabla_gestor_casos_eros"),
          type = 'image',
          loader = 'loader.gif'
        )
      )
    )
  } else {
    fluidRow(
      align = "center",
      withLoader(
        reactableOutput("tabla_gestor_casos_eros_no_lider"),
        type = 'image',
        loader = 'loader.gif'
      )
    )
  }
})

output$tabla_gestor_casos_riesgo <- renderReactable({
  fn_crear_tabla_gestor(casos_activos(), persona(), "CR-MR")
})

output$tabla_gestor_casos_controles <- renderReactable({
  fn_crear_tabla_gestor(casos_activos(), persona(), "CC-AC-MC")
})

output$tabla_gestor_casos_eros <- renderReactable({
  fn_crear_tabla_gestor(casos_activos(), persona(), "CE", input$acciones_eros)
})

output$tabla_gestor_casos_eros_no_lider <- renderReactable({
  fn_crear_tabla_gestor(casos_activos(), persona(), "CE", "Aprobar")
})


output$persona3 = renderText({ 
  paste("¡Bienvenid@:",persona(), "al Módulo de Gestor de Riesgo Operativo!", sep = " ")
})

observe({
  Evento_de_riesgo_operacional1 = Evento_de_riesgo_operacional %>%
    filter(Evento_de_riesgo_operacional_1 %in% input$gestor_cambiar_riesgo_operacional1)

  EDRO_2_choices=as.character(unique(
    Evento_de_riesgo_operacional1$Evento_de_riesgo_operacional_2))

  updateSelectInput(session,"gestor_cambiar_riesgo_operacional2",choices = EDRO_2_choices)

  observe({
    Evento_de_riesgo_operacional2 = Evento_de_riesgo_operacional1 %>%
      filter(Evento_de_riesgo_operacional_2 %in% input$gestor_cambiar_riesgo_operacional2)

    EDRO_3_choices=as.character(unique(
      Evento_de_riesgo_operacional2$Evento_de_riesgo_operacional_3))

    updateSelectInput(session,"gestor_cambiar_riesgo_operacional3",choices = EDRO_3_choices)

  })
})

# Ajustar lo de impacto en gestor controles ----------------------------

observeEvent(input$cambiar_control_mitigacion_ocurrencia, {
  if(!is.na(input$cambiar_control_mitigacion_ocurrencia)) {
    if(input$cambiar_control_mitigacion_ocurrencia != 0) {
      updateNumericInput(session, "cambiar_control_mitigacion_impacto", label = 'Mitigación Impacto', value = 0)
    }
    if (input$cambiar_control_mitigacion_ocurrencia < 0 | input$cambiar_control_mitigacion_ocurrencia > 100) {
      updateNumericInput(session, "cambiar_control_mitigacion_ocurrencia", label = 'Mitigación Ocurrencia', value = 0)
    }
  }
}
)

# Ajustar Mitigación --------------------------------------------


observeEvent(input$cambiar_control_mitigacion_impacto, {
  if(!is.na(input$cambiar_control_mitigacion_impacto)) {
    if(input$cambiar_control_mitigacion_impacto != 0) {
      updateNumericInput(session, "cambiar_control_mitigacion_ocurrencia", label = 'Mitigación Ocurrencia', value = 0)
    }
    if (input$cambiar_control_mitigacion_impacto < 0 | input$cambiar_control_mitigacion_impacto > 100) {
      updateNumericInput(session, "cambiar_control_mitigacion_impacto", label = 'Mitigación Impacto', value = 0)
    }
  }
}
)

# Modal ERO --------------------------------------------------------------------

observeEvent(input$modal_ero, {
  showModal(
    modalDialog(
      title = "Detalle del ERO",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      fluidRow(
        column(
          12, h2(paste("Información del evento", input$gestor_id_caso), align = 'center')
        )
      ),
      br(),
      fluidRow(
        column(5, htmlOutput("caso_registrado_modal")),
        column(2),
        column(5, htmlOutput("gestor_caso_modal"))
      ),
      fluidRow(
        column(5, htmlOutput("numero_caso_modal")),
        column(2),
        column(5, htmlOutput("Fecha_hora_modal"))
      ),
      fluidRow(
        column(5, htmlOutput("Subproceso_modal")),
        column(2),
        column(5, htmlOutput("Tipo_Caso_Modal"))
      ),
      fluidRow(
        column(5, htmlOutput("linea1_modal")),
        column(2),
        column(5, htmlOutput("linea2_modal"))
      ),
      fluidRow(
        column(5, htmlOutput("Departamento_modal")),
        column(2),
        column(5, htmlOutput("Municipio_modal"))
      ),
      fluidRow(
        column(5, htmlOutput("Estado_final_modal")),
        column(2),
        column(5, htmlOutput("Area_modal"))
      ),
      fluidRow(
        column(5, htmlOutput("Producto_final_modal")),
        column(2),
        column(5, htmlOutput("Canal_final_modal"))
      ),
      br(),
      #fluidRow(column(12, hr())),
      tabsetPanel(
        tabPanel("Información Básica", 
                 fluidRow(
                   column(4, h3('Tipo de perdida'), align = 'center'),
                   column(4, h3('Cuentas PUC afectadas'), align = 'center'),
                   column(4, h3('Perdida total'), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput('modal_tipo_perdida'), align = 'center'),
                   column(4, textOutput('modal_cuentas_PUC'), align = 'center'),
                   column(4, textOutput('modal_perdida_total'), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Fecha Perdida"), align = 'center'),
                   column(4, h3("Fecha Recuperación Seguros"), align = 'center'),
                   column(4, h3("Fecha Recuperación Otros"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("fecha_contable_modal"), align = 'center'),
                   column(4, textOutput("fecha_recup_seguros_modal"), align = 'center'),
                   column(4, textOutput("fecha_recup_otros_modal"), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Mensajes Enviados"), align = 'center'),
                   column(4, h3("Usuarios Escritos"), align = 'center'),
                   column(4, h3("Archivos Enviados"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("men_env_modal"), align = 'center'),
                   column(4, textOutput("usuarios_env_modal"), align = 'center'),
                   column(4, textOutput("archivos_env_modal"), align = 'center')
                 ),
                 fluidRow(
                   column(4, h3("Fecha Inicio"), align = 'center'),
                   column(4, h3("Fecha Finalización"), align = 'center'),
                   column(4, h3("Fecha Descubrimiento"), align = 'center')
                 ),
                 fluidRow(
                   column(4, textOutput("fecha_i_modal"), align = 'center'),
                   column(4, textOutput("fecha_f_modal"), align = 'center'),
                   column(4, textOutput("fecha_d_modal"), align = 'center')
                 ),
                 fluidRow(
                   column(5, h3("Detalle del evento"), align = 'center'),
                   column(1),
                   column(5, h3("Detalle del riesgo"), align = 'center')
                 ),
                 fluidRow(
                   column(5, uiOutput("detalle_evento_modal"), align = 'center'),
                   column(1),
                   column(5, uiOutput("detalle_riesgo_modal"), align = 'center')
                 )
        ),
        tabPanel("Contabilidad",
                 br(),
                 fluidRow(
                   column(1),
                   column(
                     10, div(withLoader(
                       dataTableOutput('tabla_informe_contable_individual_modal'), type = 'image', loader = 'loader.gif'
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
                       dataTableOutput('seguimiento_mensajes_modal'), type = 'image', loader = 'loader.gif'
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
                       dataTableOutput('seguimiento_ERO_modal'), type = 'image', loader = 'loader.gif'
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
                       dataTableOutput('plan_accion_modal'), type = 'image', loader = 'loader.gif'
                     ), style = "font-size:85%")
                   ),
                   column(1)
                 )
        )
      )
    )
  )
})


# Modificar casos ---------------------------------------------------------

output$botones_para_jefes <- renderUI({
  req(persona())
  
  if (persona() %in% organigramaSARO$NOMBRE) {
    tagList(
      fluidRow(
        column(12, h3('Modificación de Casos'), align = 'center')
      ),
      fluidRow(
        column(
          6, actionButton("modificar_caso_aprobado", 'Modificar caso consolidado'), align = 'center'
        ),
        column(
          6, actionButton("eliminar_caso_proceso", "Eliminar caso en aprobación"), align = 'center'
        )
      )
    )
  } else {
    NULL
  }
})




observeEvent(input$modificar_caso_aprobado, {
  showModal(
    modalDialog(
      title = "Modificación de casos",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      fluidRow(
        h3('Información'), align = 'center'
      ),
      fluidRow(
        p("Este apartado tiene como finalidad modificar casos de riesgo, controles o eventos de riesgo. Inicialmente
            se debe seleccionar el caso donde posteriormente se selecciona el ID especifico que se desea modificar, una vez se envie
            esta información el caso se recuperará y se podra modificar sus campos en la pestaña 'Gestionar Casos'."), align = 'center'
      ),
      fluidRow(
        h3('Selección del caso a modificar'), align = 'center'
      ),
      br(),
      fluidRow(
        column(4),
        column(
          4, selectInput("RCE_modificar", "Seleccione el tipo de caso", choices = c('','Riesgo' , 'Riesgo por subproceso', 'Control', 'Evento'), selected = ''), align = 'center'
        ),
        column(4)
      ),
      fluidRow(
        column(2),
        column(
          8, selectInput("seleccion_caso_modificar", 'Seleccione el caso', choices = NULL), align = 'center'
        ),
        column(2)
      ),
      br(),
      fluidRow(
        column(4),
        column(
          4, actionButton("modificar_caso_ya_seleccionado", 'Enviar'), align = 'center'
        ),
        column(4)
      )
    )
  )
})


# Fechas gestión ERO ------------------------------------------------------

observeEvent(input$cambiar_fecha_inicio, {
  req(input$cambiar_fecha_inicio)
  
  updateAirDateInput(session, "cambiar_fecha_finalizacion", options = list(minDate = input$cambiar_fecha_inicio))
  updateAirDateInput(session, "cambiar_fecha_descubrimiento", options = list(minDate = input$cambiar_fecha_inicio))
})




# Botón Guardar ERO -------------------------------------------------------

observeEvent(input$guardar_gestion_ero, ignoreInit = TRUE, {
  id_caso_input <- input$gestor_id_caso
  tipo_nuevo    <- input$cambiar_tipo_ero  # "Potencial" o "Materializado"
  
  tipo_actual <- if (grepl("Materializado$", id_caso_input)) {
    "Materializado"
  } else if (grepl("Potencial$", id_caso_input)) {
    "Potencial"
  } else {
    NA_character_
  }
  
  cambio_tipo <- !is.na(tipo_actual) && tipo_actual != tipo_nuevo
  id_caso_final <- if (cambio_tipo) {
    sub("(Materializado|Potencial)$", tipo_nuevo, id_caso_input)
  } else {
    id_caso_input
  }
  
  id_para_iter <- if (cambio_tipo) id_caso_input else id_caso_final
  
  ultimo_caso <- eros_pendientes() %>% 
    dplyr::filter(ID_Caso == id_para_iter) %>% 
    dplyr::filter(Iteracion == max(as.numeric(Iteracion)))
  
  risk_class_ <- riesgos_colte %>%
    dplyr::filter(riesgos_colte$ID_Riesgo_Subproceso == input$cambiar_riesgo_casos)
  
  RON1 <- risk_class_$N1
  RON2 <- risk_class_$N2
  RON3 <- risk_class_$N3
  
  informacion_ero <- fn_informacion_ero(id_para_iter, eros_pendientes())
  ID_subproceso   <- fn_id_sub(organigrama, input$cambiar_Subproceso_gestor)
  
  Fecha_inicio         <- input$cambiar_fecha_inicio
  Fecha_finalizacion   <- input$cambiar_fecha_finalizacion
  Fecha_descubrimiento <- input$cambiar_fecha_descubrimiento
  
  gestor <- if (director_val() != 0) "NA" else persona()
  Estado <- if (informacion_ero[["Estado"]] == "Reportado") "Guardado" else informacion_ero[["Estado"]]
  
  # --- Construir tabla_casos primero ---
  tabla_casos <- data.frame(
    ID_Caso        = id_caso_final,
    Tipo           = tipo_nuevo,
    FechaI         = Fecha_inicio,
    FechaF         = Fecha_finalizacion,
    FechaD         = Fecha_descubrimiento,
    RON1           = RON1,
    RON2           = RON2,
    RON3           = RON3,
    Linea1         = input$cambiar_linea1_ero,
    Linea2         = input$cambiar_linea2_ero,
    Proceso        = ID_subproceso,
    Descripcion_Ero= input$cambiar_ero_descripcion,
    Producto       = input$cambiar_producto_ero,
    Iteracion      = as.numeric(ultimo_caso$Iteracion) + 1,
    Departamento   = input$cambiar_departamento_ero_gest,
    Municipio      = input$cambiar_municipio_ero_gest,
    Prioridad      = input$cambiar_prioridad_ero,
    Area           = input$cambiar_ero_area,
    Canal          = input$cambiar_ero_canal, 
    Riesgo         = input$cambiar_riesgo_casos,
    GestorCaso     = gestor,
    Usuario        = persona(),
    Estado         = Estado,
    FechaReportado = Sys.time()
  )
  print(str(tabla_casos))
  
  # --- Luego: renombrar en SQL (CasosEros y Gestor) ---
  if (cambio_tipo) {
    DBI::dbExecute(
      con_pronus_dg,
      "UPDATE dbo.CasosEros SET ID_Caso = ? WHERE ID_Caso = ?",
      params = list(id_caso_final, id_caso_input)
    )
    DBI::dbExecute(
      con_pronus_dg,
      "UPDATE dbo.Gestor SET ID_Caso = ? WHERE ID_Caso = ?",
      params = list(id_caso_final, id_caso_input)
    )
    
    # --- Y actualizar el selectInput con tu forma ---
    selecciones <- c(casos_por_persona_seleccionar(casos_activos(), persona()), "-")
    updateSelectInput(session, "gestor_id_caso",
                      choices = unique(selecciones),
                      selected = "-")
  }
  
  # Insertar el nuevo registro (ya con ID_Caso final)
  DBI::dbWriteTable(con_pronus_dg, "CasosEros", tabla_casos, append = TRUE, encoding = "latin1")

  # Logging: Guardar caso ERO con comparación de cambios
  tryCatch({
    # Crear vectores con valores antiguos y nuevos para comparación
    old_values <- c(
      Tipo = as.character(informacion_ero$Tipo),
      FechaI = as.character(informacion_ero$FechaI),
      FechaF = as.character(informacion_ero$FechaF),
      FechaD = as.character(informacion_ero$FechaD),
      RON1 = as.character(informacion_ero$RON1),
      RON2 = as.character(informacion_ero$RON2),
      RON3 = as.character(informacion_ero$RON3),
      Linea1 = as.character(informacion_ero$Linea1),
      Linea2 = as.character(informacion_ero$Linea2),
      Proceso = as.character(informacion_ero$Proceso),
      Descripcion_Ero = as.character(informacion_ero$Descripcion_Ero),
      Producto = as.character(informacion_ero$Producto),
      Departamento = as.character(informacion_ero$Departamento),
      Municipio = as.character(informacion_ero$Municipio),
      Prioridad = as.character(informacion_ero$Prioridad),
      Area = as.character(informacion_ero$Area),
      Canal = as.character(informacion_ero$Canal),
      Riesgo = as.character(informacion_ero$Riesgo)
    )

    new_values <- c(
      Tipo = as.character(tabla_casos$Tipo),
      FechaI = as.character(tabla_casos$FechaI),
      FechaF = as.character(tabla_casos$FechaF),
      FechaD = as.character(tabla_casos$FechaD),
      RON1 = as.character(tabla_casos$RON1),
      RON2 = as.character(tabla_casos$RON2),
      RON3 = as.character(tabla_casos$RON3),
      Linea1 = as.character(tabla_casos$Linea1),
      Linea2 = as.character(tabla_casos$Linea2),
      Proceso = as.character(tabla_casos$Proceso),
      Descripcion_Ero = as.character(tabla_casos$Descripcion_Ero),
      Producto = as.character(tabla_casos$Producto),
      Departamento = as.character(tabla_casos$Departamento),
      Municipio = as.character(tabla_casos$Municipio),
      Prioridad = as.character(tabla_casos$Prioridad),
      Area = as.character(tabla_casos$Area),
      Canal = as.character(tabla_casos$Canal),
      Riesgo = as.character(tabla_casos$Riesgo)
    )

    # Generar detalle de modificación
    detalle_modificacion <- generar_detalle_modificacion(old_values, new_values)

    # Registrar log con detalle
    log_action(
      conn = con_pronus_dg,
      caso = "Evento",
      id_referencia = id_caso_final,
      accion = "modificación",
      detalle_accion = detalle_modificacion,
      usuario = auth_output()$correo,
      usuario_nombre = persona()
    )
  }, error = function(e) {
    warning(paste("Error al registrar log de guardado de evento:", e$message))
  })

  showNotification("Se guardó el caso correctamente", duration = 5, type = "message")
})



# USUARIO MICROSOFT ------------------------------------------------------------

output$usuario_microsoft <- renderText({
  paste0("El correo es: ",as.character(input$user_email))
})
