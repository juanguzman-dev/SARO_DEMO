observeEvent(input$RCE_modificar, {
  selection <- switch(input$RCE_modificar,
                      "Riesgo" = unique(riesgos_colte_poll()$ID_Riesgo),
                      "Riesgo por subproceso" = unique(riesgos_colte_poll()$ID_Riesgo_Subproceso),
                      #"Control por subproceso" = paste0(controles_colte_poll()$ID_Control, "-", controles_colte_poll()$ID_Riesgo_Subproceso),
                      "Control" = unique(controles_colte_poll()$ID_Control),
                      "Evento" = unique(eros()$ID_Ero),
                      character(0))
  
  updateSelectInput(session, "seleccion_caso_modificar", choices = selection)
})


# Traer el caso -----------------------------------------------------------



observeEvent(input$modificar_caso_ya_seleccionado, {
  shinyjs::disable("modificar_caso_ya_seleccionado")
  
  shinyalert(
    size = "s",
    paste0("Esta acción hara posible modificar el caso ", input$seleccion_caso_modificar, ". Desea continuar"),
    type='info',
    showCancelButton = TRUE,
    cancelButtonText = "Cancelar",
    confirmButtonText = "Envíar",
    confirmButtonCol = "#A21824",
    closeOnClickOutside = TRUE,
    callbackR = function(x) {
      if (x == TRUE) {
        

## Riesgos -----------------------------------------------------------------

        ### Riesgo por subproceso ----------------------------------------------
        
        if (input$RCE_modificar == 'Riesgo por subproceso') {
          #print(input$seleccion_caso_modificar)
          informacion_caso <- fn_riesgo_consolidado(input$seleccion_caso_modificar, riesgos_colte_poll())
          #print(informacion_caso)
          
          id_tabla = paste0("R", informacion_caso$ID_Riesgo)
          id_caso = paste0("MRS-",informacion_caso$ID_Riesgo_Subproceso)

          if(id_caso %in% casos_pendientes()$ID_Caso) {
            caso = casos_pendientes() %>% 
              filter(ID_Riesgo == id_tabla) %>% 
              filter(Iteracion == max(Iteracion)) %>%
              distinct(ID_Caso, .keep_all = TRUE) 
            
            iteracion = caso %>% 
              pull(Iteracion)
          }
          else {
            iteracion = 0
          }
          
          lista_agentes = c('Recurso Humano', 'Tecnología', 'Procesos', 'Infraestructura', 'Eventos Externos')
                            #'Persona Maliciosa', 'Cliente', 'Producto', 'Canal', 'Jurisdicción')
          #texto = "Procesos: Falata de controles en los procesos, Recurso Humano: Descuido del empleado en el manejo de información"
          base_recuperada <- extraer_base_agentes(informacion_caso$Generador, lista_agentes)
          #print(informacion_caso)
          
          tabla_casos_pendientes <- data.frame(ID_Caso = id_caso,
                                               ID_Riesgo = id_tabla,
                                               Materializado = informacion_caso$Materializado,
                                               Proceso = informacion_caso$ID_Subproceso,
                                               Subproceso = informacion_caso$Subproceso,
                                               Detalle = informacion_caso$Detalle,
                                               Responsable = informacion_caso$Responsable_riesgo,
                                               N1 = informacion_caso$N1,
                                               N2 = informacion_caso$N2,
                                               N3 = informacion_caso$N3,
                                               Tipo_Impacto = informacion_caso$Tipo_Impacto,
                                               Generador = paste(base_recuperada$AgenteGeneradorDesc, collapse = ","),
                                               Prob_Ocurrencia = as.numeric(informacion_caso$Prob_Ocurrencia),
                                               Impacto = as.numeric(informacion_caso$Impacto),
                                               Riesgo_Inherente = as.numeric(informacion_caso$Riesgo_Inherente),
                                               Severidad = informacion_caso$Severidad,
                                               Tratamiento = informacion_caso$Tratamiento,
                                               ID_Control = as.character(NA),
                                               Controln = as.character(NA),
                                               Detalle_Control = as.character(NA),
                                               Clase_Control = as.character(NA),
                                               Tipo_Control = as.character(NA),
                                               Doc_Control = as.character(NA),
                                               Resp_Control = as.character(NA),
                                               Complejidad_Control = as.character(NA),
                                               Autoev_Control = as.character(NA),
                                               Evidencia_Aplicacion = as.character(NA),
                                               ID_Riesgo_Subproceso = as.character(NA),
                                               Mitigacion_Ocurrencia = as.character(NA),
                                               Mitigacion_Impacto = as.character(NA),
                                               Iteracion = as.numeric(iteracion) + 1,
                                               TipoAgente = paste(base_recuperada$AgenteGeneradorLista, collapse = ","),
                                               RelacionadoCon =  ifelse(is.na(informacion_caso$RelacionadoCon), NA, informacion_caso$RelacionadoCon),
                                               fecha_creacion = as.character(NA)
          )
          #print('se guardo df')
          print(str(tabla_casos_pendientes))
          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          
          
          tabla_gestor <- data.frame(
            ID_Caso = id_caso,
            Responsable = "Editor",
            Nombre = persona(),
            Aprobacion = 0,
            Iteracion = as.numeric(iteracion) + 1,
            Modificado = 1
          )
          
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')
          showNotification("Riesgo recuperado exitosamente.", type = "message")
        }


### Riesgos Generales -------------------------------------------------------

        else if (input$RCE_modificar == 'Riesgo') {
          informacion_caso <- fn_riesgo_consolidado_general(input$seleccion_caso_modificar, riesgos_colte_poll())
          
          id_tabla = paste0("R", informacion_caso$ID_Riesgo)
          id_caso = paste0("MR-", id_tabla)
          
          if(id_tabla %in% casos_pendientes()$ID_Riesgo) {
            caso = casos_pendientes() %>% 
              filter(ID_Riesgo == id_tabla) %>% 
              filter(Iteracion == max(Iteracion))
            
            iteracion = caso %>% 
              pull(Iteracion)
          }
          else {
            iteracion = 0
          }
          
          tabla_casos_pendientes <- data.frame(ID_Caso = id_caso,
                                               ID_Riesgo = id_tabla,
                                               Materializado = informacion_caso$Materializado,
                                               Proceso = as.character(NA),
                                               Subproceso = as.character(NA),
                                               Detalle = informacion_caso$Detalle,
                                               Responsable = as.character(NA),
                                               N1 = informacion_caso$N1,
                                               N2 = informacion_caso$N2,
                                               N3 = informacion_caso$N3,
                                               Tipo_Impacto = as.character(NA),
                                               Generador = as.character(NA),
                                               Prob_Ocurrencia = as.numeric(NA),
                                               Impacto = as.numeric(NA),
                                               Riesgo_Inherente = as.numeric(NA),
                                               Severidad = as.character(NA),
                                               Tratamiento = as.character(NA),
                                               ID_Control = as.character(NA),
                                               Controln = as.character(NA),
                                               Detalle_Control = as.character(NA),
                                               Clase_Control = as.character(NA),
                                               Tipo_Control = as.character(NA),
                                               Doc_Control = as.character(NA),
                                               Resp_Control = as.character(NA),
                                               Complejidad_Control = as.character(NA),
                                               Autoev_Control = as.character(NA),
                                               Evidencia_Aplicacion = as.character(NA),
                                               ID_Riesgo_Subproceso = as.character(NA),
                                               Mitigacion_Ocurrencia = as.numeric(NA),
                                               Mitigacion_Impacto = as.numeric(NA),
                                               Iteracion = as.numeric(iteracion) + 1,
                                               TipoAgente = as.character(NA),
                                               RelacionadoCon = ifelse(is.na(informacion_caso$RelacionadoCon), NA, informacion_caso$RelacionadoCon),
                                               fecha_creacion = as.POSIXct(NA)
          )
          print(str(tabla_casos_pendientes))
          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          
          
          tabla_gestor <- data.frame(
            ID_Caso = id_caso,
            Responsable = "Editor",
            Nombre = persona(),
            Aprobacion = 0,
            Iteracion = as.numeric(iteracion) + 1,
            Modificado = 1
          )
          
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')
          showNotification("Riesgo recuperado exitosamente.", type = "message")
        }
        

## Controles --------------------------------------------------------------
        
### Control por subroceso ------------------------------------------------------
        
        # else if (input$RCE_modificar == 'Control por subproceso') {
        #   
        #   valor <- input$seleccion_caso_modificar
        #   
        #   partes <- strsplit(valor, "-", fixed = TRUE)[[1]]
        #   
        #   control <- partes[1]
        #   riesgo <- paste(partes[-1], collapse = "-")
        # 
        #   informacion_caso <- fn_control_consolidado(control, controles_colte_poll(), riesgo)
        #   
        #   id_tabla = paste0("C", informacion_caso$ID_Control)
        #   id_caso = paste0("CC-",id_tabla, "-", informacion_caso$ID_Riesgo_Subproceso)
        #   
        #   print(id_caso)
        #   if(id_caso %in% casos_pendientes()$ID_Caso) {
        #     caso = casos_pendientes() %>% 
        #       filter(ID_Control == id_tabla) %>% 
        #       filter(Iteracion == max(Iteracion)) %>%
        #       distinct(ID_Caso, .keep_all = TRUE) 
        #     
        #     iteracion = caso %>% 
        #       pull(Iteracion)
        #     
        #     # id_caso = caso %>% 
        #     #   pull(ID_Caso)
        #   }
        #   else {
        #     iteracion = 0
        #     # id_caso = paste0("CC-",id_tabla, "-", informacion_caso$ID_Riesgo_Subproceso)
        #   }
        #   #print(id_tabla)
        #   print(iteracion)
        #   
        #   tabla_casos_pendientes <- data.frame(ID_Caso = id_caso,
        #                                        ID_Riesgo = NA,
        #                                        Materializado = NA,
        #                                        Proceso = NA,
        #                                        Subproceso = NA,
        #                                        Detalle = NA,
        #                                        Responsable = NA,
        #                                        N1 = NA,
        #                                        N2 = NA,
        #                                        N3 = NA,
        #                                        Tipo_Impacto = NA,
        #                                        Generador = NA,
        #                                        Prob_Ocurrencia = NA,
        #                                        Impacto = NA,
        #                                        Riesgo_Inherente = NA,
        #                                        Severidad = NA,
        #                                        Tratamiento = NA,
        #                                        ID_Control = id_tabla,
        #                                        Controln = informacion_caso$Controln,
        #                                        Detalle_Control = informacion_caso$Detalle_Control,
        #                                        Clase_Control = informacion_caso$Clase_Control,
        #                                        Tipo_Control = informacion_caso$Tipo_Control,
        #                                        Doc_Control = informacion_caso$Doc_Control,
        #                                        Resp_Control = informacion_caso$Resp_Control,
        #                                        Complejidad_Control = informacion_caso$Complejidad_Control,
        #                                        Autoev_Control = informacion_caso$Autoev_Control,
        #                                        Evidencia_Aplicacion = informacion_caso$Evidencia_Aplicacion,
        #                                        ID_Riesgo_Subproceso = informacion_caso$ID_Riesgo_Subproceso,
        #                                        Mitigacion_Ocurrencia = informacion_caso$Mitigacion_Ocurrencia,
        #                                        Mitigacion_Impacto = informacion_caso$Mitigacion_Impacto,
        #                                        Iteracion = as.numeric(iteracion) + 1,
        #                                        TipoAgente = NA,
        #                                        Responsable_control = ifelse(is.na(informacion_caso$Responsable_control), NA, informacion_caso$Responsable_control),
        #                                        RelacionadoCon = NA,
        #                                        fecha_creacion = informacion_caso$fecha_creacion
        #   )
        #   #print('se guardo df')
        #   print(str(tabla_casos_pendientes))
        #   dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
        #   
        #   tabla_gestor <- data.frame(
        #     ID_Caso = id_caso,
        #     Responsable = "Editor",
        #     Nombre = persona(),
        #     Aprobacion = 0,
        #     Iteracion = as.numeric(iteracion) + 1,
        #     Modificado = 1
        #   )
        #   
        #   dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')
        #   
        #   query <- sprintf(
        #     "DELETE FROM Controles1 WHERE ID_Control = '%s' AND ID_Riesgo_Subproceso = '%s'",
        #     control,
        #     riesgo
        #   )
        # 
        #   tryCatch({
        #     dbExecute(con_pronus_dg, query)
        #     showNotification("Control recuperado exitosamente.", type = "message")
        #   }, error = function(e) {
        #     showNotification(paste("Error al eliminar:", e$message), type = "error")
        #   })
        # }

### Controles Generales --------------------------------------------------------
        
        else if (input$RCE_modificar == 'Control') {
          
          informacion_caso <- fn_control_consolidado_general(input$seleccion_caso_modificar, controles_colte_poll())
          
          id_tabla = paste0("C", informacion_caso$ID_Control)
          id_caso = paste0("MC-", id_tabla)
          
          if(id_tabla %in% casos_pendientes()$ID_Control) {
            caso = casos_pendientes() %>% 
              filter(ID_Control == id_tabla) %>% 
              filter(Iteracion == max(Iteracion)) %>%
              distinct(ID_Caso, .keep_all = TRUE) 
            
            iteracion = caso %>% 
              pull(Iteracion)
          }
          else {
            iteracion = 0
          }
          tabla_casos_pendientes <- data.frame(ID_Caso = id_caso,
                                               ID_Riesgo = as.character(NA),
                                               Materializado = as.character(NA),
                                               Proceso = as.character(NA),
                                               Subproceso = as.character(NA),
                                               Detalle = as.character(NA),
                                               Responsable = as.character(NA),
                                               N1 = as.character(NA),
                                               N2 = as.character(NA),
                                               N3 = as.character(NA),
                                               Tipo_Impacto = as.character(NA),
                                               Generador = as.character(NA),
                                               Prob_Ocurrencia = as.numeric(NA),
                                               Impacto = as.numeric(NA),
                                               Riesgo_Inherente = as.numeric(NA),
                                               Severidad = as.character(NA),
                                               Tratamiento = as.character(NA),
                                               ID_Control = id_tabla,
                                               Controln = informacion_caso$Controln,
                                               Detalle_Control = informacion_caso$Detalle_Control,
                                               Clase_Control = informacion_caso$Clase_Control,
                                               Tipo_Control = informacion_caso$Tipo_Control,
                                               Doc_Control = informacion_caso$Doc_Control,
                                               Resp_Control = informacion_caso$Resp_Control,
                                               Complejidad_Control = informacion_caso$Complejidad_Control,
                                               Autoev_Control = informacion_caso$Autoev_Control,
                                               Evidencia_Aplicacion = informacion_caso$Evidencia_Aplicacion,
                                               ID_Riesgo_Subproceso = as.character(NA),
                                               Mitigacion_Ocurrencia = as.numeric(NA),
                                               Mitigacion_Impacto = as.numeric(NA),
                                               Iteracion = as.numeric(iteracion) + 1,
                                               TipoAgente = as.character(NA),
                                               Responsable_control = ifelse(is.na(informacion_caso$Responsable_control), NA, informacion_caso$Responsable_control),
                                               RelacionadoCon = as.character(NA),
                                               fecha_creacion = as.character(NA)
          )
          print(str(tabla_casos_pendientes))
          dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
          
          tabla_gestor <- data.frame(
            ID_Caso = id_caso,
            Responsable = "Editor",
            Nombre = persona(),
            Aprobacion = 0,
            Iteracion = as.numeric(iteracion) + 1,
            Modificado = 1
          )
          
          dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')
          showNotification("Control recuperado exitosamente.", type = "message")
        }

# Eventos -----------------------------------------------------------------

        
        else {
          
          informacion_caso <- fn_evento_consolidado(input$seleccion_caso_modificar, eros())
          #print(informacion_caso)
          id_tabla = paste0("CE-", informacion_caso$ID_Ero, "-", informacion_caso$Tipo)
          print(id_tabla)
          if(id_tabla %in% eros_pendientes()$ID_Caso) {
            caso = eros_pendientes() %>% 
              filter(ID_Caso == id_tabla) %>% 
              filter(Iteracion == max(Iteracion)) %>%
              distinct(ID_Caso, .keep_all = TRUE) 
            
            iteracion = caso %>% 
              pull(Iteracion)
            
            id_caso = caso %>% 
              pull(ID_Caso)
          }
          else {
            iteracion = 0
            id_caso = id_tabla
          }
          print(id_caso)
          print(iteracion)
          
          subproceso = organigrama %>% 
            filter(Subproceso == informacion_caso$nombre_subproceso) %>% 
            pull(ID_Subproceso)
          
          municipio = informacion_caso$Zona_geografica
          
          if (informacion_caso$Zona_geografica == "BOGOTA D.C., SANTAFE DE") {
            municipio = "BOGOTA D.C."
          }
          
          departamento = catalogo_sacE %>% 
            filter(Nombre.Municipio == municipio) %>% 
            pull(Nombre.Departamento)
          
            print(subproceso)
            print(departamento)
            
            
            safe_extract <- function(x) if (is.null(x) || length(x) == 0) NA else x
            
            tabla_casos_pendientes <- data.frame(
              ID_Caso = safe_extract(id_caso),
              Tipo = safe_extract(informacion_caso$Tipo),
              FechaI = safe_extract(informacion_caso$FechaI),
              FechaF = safe_extract(informacion_caso$FechaF),
              FechaD = safe_extract(informacion_caso$FechaD),
              RON1 = safe_extract(informacion_caso$RON1),
              RON2 = safe_extract(informacion_caso$RON2),
              RON3 = safe_extract(informacion_caso$RON3),
              Linea1 = safe_extract(informacion_caso$Linea1),
              Linea2 = safe_extract(informacion_caso$Linea2),
              Proceso = safe_extract(subproceso),
              Descripcion_Ero = safe_extract(informacion_caso$Descripcion_Ero),
              Producto = safe_extract(informacion_caso$Producto),
              TipoPerdida = safe_extract(informacion_caso$TipoPerdida),
              FechaRegistro = safe_extract(informacion_caso$FechaRegistro),
              Divisa = safe_extract(informacion_caso$Divisa),
              QBruta = safe_extract(informacion_caso$QBruta),
              Recup = safe_extract(informacion_caso$Recup),
              FechaRecuperacion = safe_extract(informacion_caso$FechaRecuperacion),
              QSeguros = safe_extract(informacion_caso$QSeguros),
              QOtros = safe_extract(informacion_caso$QOtros),
              RTotal = safe_extract(informacion_caso$RTotal),
              Pneta = safe_extract(informacion_caso$Pneta),
              Iteracion = safe_extract(as.numeric(iteracion) + 1),
              Departamento = safe_extract(departamento),
              Municipio = safe_extract(municipio),
              Prioridad = safe_extract(informacion_caso$Prioridad),
              Area = safe_extract(informacion_caso$Area),
              Canal = safe_extract(informacion_caso$Canal),
              Riesgo = safe_extract(informacion_caso$Codigo_riesgo),
              CuentaPUCperdida = safe_extract(as.character(informacion_caso$CuentaPUCperdida)),
              Divisa_Seguros = safe_extract(informacion_caso$Divisa),
              CuentaPUCseguros = safe_extract(as.character(informacion_caso$CuentaPUCseguros)),
              FechaRecuperacionOtros = safe_extract(informacion_caso$FechaRecuperacionOtros),
              Divisa_otros = safe_extract(informacion_caso$Divisa),
              CuentaPUCotros = safe_extract(as.character(informacion_caso$CuentaPUCotros)),
              GestorCaso = safe_extract(informacion_caso$Nombre), 
              Usuario = safe_extract(as.character(informacion_caso$RegistradoPor)),
              Estado = "En edición",
              FechaReportado = safe_extract(informacion_caso$FechaReportado)
            )
            
            print(str(tabla_casos_pendientes))
            
            
            tabla_gestor <- data.frame(
              ID_Caso = id_caso,
              Responsable = "Delegado",
              Nombre = persona(),
              Aprobacion = 0,
              Iteracion = as.numeric(iteracion) + 1,
              Modificado = 1
            )
            
            dbWriteTable(con_pronus_dg, 'Gestor', tabla_gestor, append = TRUE, encoding = 'latin1')
            
            Sys.sleep(1)
            
            dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')

            # Hacer backup del evento antes de eliminarlo (para poder restaurar si se cancela)
            tryCatch({
              # Copiar registro a backup antes de eliminar
              query_backup <- sprintf("
                INSERT INTO EROS_Backup
                SELECT *, '%s' as ID_Caso_Recuperado, '%s' as Usuario_Recupero, GETDATE() as Fecha_Backup
                FROM EROS
                WHERE ID_Ero = '%s'
              ", id_caso, persona(), input$seleccion_caso_modificar)

              dbExecute(con_pronus_dg, query_backup)

              # Ahora eliminar de EROS
              query_delete <- sprintf("DELETE FROM EROS WHERE ID_Ero = '%s'", input$seleccion_caso_modificar)
              dbExecute(con_pronus_dg, query_delete)

              # Logging: Eliminación de evento (recuperación para edición)
              tryCatch({
                log_action(
                  conn = con_pronus_dg,
                  caso = "Evento",
                  id_referencia = input$seleccion_caso_modificar,
                  accion = "eliminación",
                  detalle_accion = paste0("Evento ", input$seleccion_caso_modificar, " recuperado para edición - Respaldado en EROS_Backup y eliminado de EROS"),
                  usuario = auth_output()$correo,
                  usuario_nombre = persona()
                )
              }, error = function(e) {
                warning(paste("Error al registrar log de eliminación/recuperación de evento:", e$message))
              })

              showNotification("Evento recuperado exitosamente.", type = "message")

            }, error = function(e) {
              showNotification(paste("Error al procesar el evento:", e$message), type = "error")
            })
        }
      }
      shinyjs::enable("modificar_caso_ya_seleccionado")
    }
  )
})



# Actualizar ID -----------------------------------------------------------

observeEvent(input$tabsetgestor,{
  selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
  updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
})



# Modal riesgo ------------------------------------------------------------


observeEvent(input$calificacion_riesgo_modal, {
  showModal(
    modalDialog(
      title = "Detalle Riesgo",
      size = "m",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      fluidRow(
        column(12, align = 'center', p("Esta pestaña muestra las caracteristicas actuales del riesgo, antes y despues
                                       de la aplicación de sus respectivos controles."))
      ),
      fluidRow(
        column(4, h3("Probabilidad Inherente"), align = 'center'),
        column(4, h3("Impacto Inherente"), align = 'center'),
        column(4, h3("Riesgo Inherente"), align = 'center')
      ),
      fluidRow(
        column(4, textOutput("prob_inherente_riesgo_sub_mod"), align = 'center'),
        column(4, textOutput("imp_inherente_riesgo_sub_mod"), align = 'center'),
        column(4, textOutput("riesgo_inherente_riesgo_sub_mod"), align = 'center')
      ),
      fluidRow(
        column(12, h3("Severidad Inherente"), align = 'center')
      ),
      fluidRow(
        column(12, uiOutput("severidad_inherente_riesgo_sub_mod"), align = 'center')
      ),
      fluidRow(
        column(4, h3("Probabilidad Residual"), align = 'center'),
        column(4, h3("Impacto Residual"), align = 'center'),
        column(4, h3("Severidad Residual"), align = 'center')
      ),
      fluidRow(
        column(4, textOutput("prob_residual_riesgo_sub_mod"), align = 'center'),
        column(4, textOutput("imp_residual_riesgo_sub_mod"), align = 'center'),
        column(4, textOutput("riesgo_residual_riesgo_sub_mod"), align = 'center')
      ),
      fluidRow(
        column(12, h3("Severidad Residual"), align = 'center')
      ),
      fluidRow(
        column(12, uiOutput("severidad_residual_riesgo_sub_mod"), align = 'center')
      )
    )
  )
})


# Cancelar Recuperación ---------------------------------------------------

observeEvent(input$cancelar_recuperacion_mod, {
  req(input$gestor_modificar_id_caso)

  id_caso <- input$gestor_modificar_id_caso

  if (id_caso == '-' || is.null(id_caso) || id_caso == '') {
    showNotification("Seleccione un caso para cancelar la recuperación.", type = "warning")
    return()
  }

  # Verificar que el caso existe en la tabla Gestor y tiene Modificado=1
  query_verificar <- sprintf(
    "SELECT * FROM Gestor WHERE ID_Caso = '%s' AND Modificado = 1 AND Aprobacion = 0 ORDER BY Iteracion DESC",
    id_caso
  )

  tryCatch({
    caso_gestor <- dbGetQuery(con_pronus_dg, query_verificar)

    if (nrow(caso_gestor) == 0) {
      showNotification("Este caso no puede ser cancelado. Solo se pueden cancelar casos recuperados que no han sido aprobados.", type = "warning")
      return()
    }

    # Verificar que el usuario actual es quien recuperó el caso
    # Para eventos, verificar en EROS_Backup (por si Nombre="NA" en Gestor)
    usuario_que_recupero <- caso_gestor$Nombre[1]

    if (startsWith(id_caso, "CE-") && (is.na(usuario_que_recupero) || usuario_que_recupero == "NA")) {
      # Para eventos con Nombre="NA", buscar en EROS_Backup
      query_backup_user <- sprintf("
        SELECT Usuario_Recupero
        FROM EROS_Backup
        WHERE ID_Caso_Recuperado = '%s'
      ", id_caso)

      backup_user <- tryCatch({
        dbGetQuery(con_pronus_dg, query_backup_user)$Usuario_Recupero[1]
      }, error = function(e) {
        NA
      })

      if (!is.na(backup_user)) {
        usuario_que_recupero <- backup_user
      }
    }

    if (usuario_que_recupero != persona()) {
      showNotification(paste0("Solo el usuario que recuperó el caso (", usuario_que_recupero, ") puede cancelar la recuperación."), type = "warning")
      return()
    }

    iteracion_actual <- caso_gestor$Iteracion[1]

    # Mostrar confirmación
    shinyalert(
      title = "Confirmar Cancelación",
      text = paste0("¿Está seguro que desea cancelar la recuperación del caso ", id_caso, "?\n\nEsta acción eliminará todos los cambios realizados después de la recuperación y no se puede deshacer."),
      type = "warning",
      showCancelButton = TRUE,
      cancelButtonText = "No, mantener caso",
      confirmButtonText = "Sí, cancelar recuperación",
      confirmButtonCol = "#A21824",
      closeOnClickOutside = FALSE,
      callbackR = function(x) {
        if (x == TRUE) {

          # Eliminar de tabla Gestor
          query_delete_gestor <- sprintf(
            "DELETE FROM Gestor WHERE ID_Caso = '%s' AND Iteracion = %d AND Modificado = 1",
            id_caso,
            iteracion_actual
          )

          # Eliminar de tabla Casos1 (para Riesgos y Controles)
          query_delete_casos <- sprintf(
            "DELETE FROM Casos1 WHERE ID_Caso = '%s' AND Iteracion = %d",
            id_caso,
            iteracion_actual
          )

          # Eliminar de tabla CasosEros (para Eventos)
          query_delete_eros <- sprintf(
            "DELETE FROM CasosEros WHERE ID_Caso = '%s' AND Iteracion = %d",
            id_caso,
            iteracion_actual
          )

          tryCatch({
            # Ejecutar eliminaciones
            rows_gestor <- dbExecute(con_pronus_dg, query_delete_gestor)
            rows_casos <- dbExecute(con_pronus_dg, query_delete_casos)
            rows_eros <- dbExecute(con_pronus_dg, query_delete_eros)

            # Restaurar evento desde backup si es un evento (ID_Caso empieza con CE-)
            rows_restaurados <- 0
            if (startsWith(id_caso, "CE-")) {
              tryCatch({
                # Verificar si existe backup para este caso
                query_check_backup <- sprintf("
                  SELECT COUNT(*) as count FROM EROS_Backup
                  WHERE ID_Caso_Recuperado = '%s'
                ", id_caso)

                backup_exists <- dbGetQuery(con_pronus_dg, query_check_backup)$count > 0

                if (!backup_exists) {
                  showNotification(
                    "Advertencia: No se encontró backup para este evento. No se puede restaurar.",
                    type = "warning",
                    duration = 10
                  )
                } else {
                  # Obtener columnas de EROS desde INFORMATION_SCHEMA (SQL Server)
                  columnas_eros <- dbGetQuery(con_pronus_dg, "
                    SELECT COLUMN_NAME
                    FROM INFORMATION_SCHEMA.COLUMNS
                    WHERE TABLE_NAME = 'EROS'
                    ORDER BY ORDINAL_POSITION
                  ")$COLUMN_NAME

                  columnas_str <- paste(columnas_eros, collapse = ", ")

                  # Restaurar de EROS_Backup a EROS
                  query_restore <- sprintf("
                    INSERT INTO EROS (%s)
                    SELECT %s
                    FROM EROS_Backup
                    WHERE ID_Caso_Recuperado = '%s'
                  ", columnas_str, columnas_str, id_caso)

                  rows_restaurados <- dbExecute(con_pronus_dg, query_restore)
                }

                # Limpiar backup después de restaurar
                if (rows_restaurados > 0) {
                  query_clean_backup <- sprintf("
                    DELETE FROM EROS_Backup
                    WHERE ID_Caso_Recuperado = '%s'
                  ", id_caso)
                  dbExecute(con_pronus_dg, query_clean_backup)
                }

              }, error = function(e) {
                showNotification(
                  paste0("Advertencia: No se pudo restaurar el evento original. Error: ", e$message),
                  type = "warning",
                  duration = 10
                )
              })
            }

            total_rows <- rows_gestor + rows_casos + rows_eros

            if (total_rows > 0) {
              mensaje <- paste0("Recuperación cancelada exitosamente.")
              if (rows_restaurados > 0) {
                mensaje <- paste0(mensaje, " Se restauró el evento original a la tabla EROS.")
              }

              showNotification(
                mensaje,
                type = "message",
                duration = 5
              )

              # Recargar la lista de casos desde la base de datos
              casos_actualizados <- dbReadTable(con_pronus_dg, 'Gestor')
              selecciones <- sort(casos_por_persona_seleccionar_modificar(casos_actualizados, persona()), decreasing = TRUE)

              # Actualizar dropdown con la lista actualizada
              updateSelectInput(session, "gestor_modificar_id_caso",
                              choices = c(unique(selecciones), '-'),
                              selected = "-")

            } else {
              showNotification("No se encontraron registros para eliminar.", type = "warning")
            }

          }, error = function(e) {
            showNotification(
              paste0("Error al cancelar la recuperación: ", e$message),
              type = "error",
              duration = 10
            )
          })
        }
      }
    )

  }, error = function(e) {
    showNotification(
      paste0("Error al verificar el caso: ", e$message),
      type = "error",
      duration = 10
    )
  })
})

