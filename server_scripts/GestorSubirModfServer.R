
# Subir Modificar ---------------------------------------------------------

observeEvent(input$boton_modificar_caso, ignoreInit = TRUE, {
  shinyjs::disable("boton_modificar_caso")
  
## Riesgo General ------------------------------------------------------------
  
  if (startsWith(input$gestor_modificar_id_caso, "MR-")) {
    if (nzchar(input$materializado_mod) ||
        nzchar(input$cambiar_descripcion_riesgo_mod) ||
        nzchar(input$gestor_cambiar_riesgo_operacional1_mod) ||
        nzchar(input$gestor_cambiar_riesgo_operacional_2_mod) ||
        nzchar(input$gestor_cambiar_riesgo_operacional_3_mod) ||
        #length(input$cambiar_tipo_impacto_mod) > 0 |
        length(input$relacionado_con_gestor_riesgo_mod) > 0) {
      
      shinyalert(
        paste0("Esta acción modificara el riesgo ",str_remove(input$gestor_modificar_id_caso, "MR-R"), " de forma general ¿Está seguro de que desea continuar?"),
        type='info',
        showCancelButton = TRUE,
        cancelButtonText = "Cancelar",
        confirmButtonText = "Envíar",
        confirmButtonCol = "#FE4902",
        closeOnClickOutside = TRUE,
        callbackR = function(x) {
          if (x == TRUE) {

            # Primero filtrar por ID_Caso
            casos_filtrados_mr <- casos_pendientes() %>%
              filter(ID_Caso == input$gestor_modificar_id_caso)

            # Verificar si hay registros antes de calcular max
            if (nrow(casos_filtrados_mr) == 0) {
              showNotification("No se encontró el caso en los registros pendientes.", type = "error", duration = 5)
              shinyjs::enable("boton_modificar_caso")
              return()
            }

            iteracion <- casos_filtrados_mr %>%
              filter(Iteracion == max(Iteracion)) %>%
              slice(1) %>%
              pull(Iteracion)

            tabla_casos <- data.frame(ID_Caso = input$gestor_modificar_id_caso,
                                                 ID_Riesgo = str_remove(input$gestor_modificar_id_caso, "MR-"),
                                                 Materializado = input$materializado_mod,
                                                 Proceso = as.character(NA),
                                                 Subproceso = as.character(NA),
                                                 Detalle = input$cambiar_descripcion_riesgo_mod,
                                                 Responsable = as.character(NA),
                                                 N1 = input$gestor_cambiar_riesgo_operacional1_mod,
                                                 N2 = input$gestor_cambiar_riesgo_operacional_2_mod,
                                                 N3 = input$gestor_cambiar_riesgo_operacional_3_mod,
                                                 Tipo_Impacto = as.character(NA),#paste(input$cambiar_tipo_impacto_mod, collapse = ','),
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
                                                 RelacionadoCon = paste(input$relacionado_con_gestor_riesgo_mod, collapse = ','),
                                                 fecha_creacion = as.POSIXct(NA)
            )
            print(str(tabla_casos))
            dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos, append = TRUE, encoding = 'latin1')
            
            # Preparar valores (escaparlos si es necesario)
            materializado_val <- tabla_casos$Materializado
            n1_val <- tabla_casos$N1
            n2_val <- tabla_casos$N2
            n3_val <- tabla_casos$N3
            relacionado_con_val <- tabla_casos$RelacionadoCon
            Detalle_r <- tabla_casos$Detalle
            fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
            
            id_riesgo_general <- str_remove(input$gestor_modificar_id_caso, "MR-R")
            
            # Construir la query
            query_update <- glue::glue_sql("
  UPDATE Riesgos1
  SET
    Materializado = {materializado_val},
    N1 = {n1_val},
    N2 = {n2_val},
    N3 = {n3_val},
    Detalle = {Detalle_r},
    RelacionadoCon = {relacionado_con_val},
    fecha_modificacion = {fecha_mod}
  WHERE
    ID_Riesgo = {id_riesgo_general}
", .con = con_pronus_dg)
            
            # Obtener valores actuales ANTES de actualizar
            informacion_actual <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

            # Crear vectores con valores antiguos y nuevos para comparación
            old_values <- c(
              Materializado = as.character(informacion_actual$materializado),
              Detalle = as.character(informacion_actual$descripcion_r),
              N1 = as.character(informacion_actual$n1),
              N2 = as.character(informacion_actual$n2),
              N3 = as.character(informacion_actual$n3),
              RelacionadoCon = as.character(informacion_actual$relacionado_con)
            )

            new_values <- c(
              Materializado = as.character(materializado_val),
              Detalle = as.character(Detalle_r),
              N1 = as.character(n1_val),
              N2 = as.character(n2_val),
              N3 = as.character(n3_val),
              RelacionadoCon = as.character(relacionado_con_val)
            )

            # Generar detalle de modificación
            detalle_modificacion <- generar_detalle_modificacion(old_values, new_values)

            # Ejecutar UPDATE
            DBI::dbExecute(con_pronus_dg, query_update)

            # Logging: Modificación de riesgo general con detalle
            tryCatch({
              log_action(
                conn = con_pronus_dg,
                caso = "Riesgo",
                id_referencia = paste0("R", id_riesgo_general),
                accion = "modificación",
                detalle_accion = detalle_modificacion,
                usuario = auth_output()$correo,
                usuario_nombre = persona()
              )
            }, error = function(e) {
              warning(paste("Error al registrar log de modificación de riesgo general:", e$message))
            })


            showNotification("Riesgo modificado con exito.", type = "message", duration = 5)
            
            Iteracion_val = as.numeric(iteracion) + 1
            id_caso_val = input$gestor_modificar_id_caso
            
            query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1,
    Iteracion = {Iteracion_val}
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)
            
            DBI::dbExecute(con_pronus_dg, query)
          }
          shinyjs::enable("boton_modificar_caso")
          selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
          updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
        }
      )
    }
    else {
      shinyjs::enable("boton_modificar_caso")
      shinyalert(
        "Hay campos incompletos, por favor verifique los campos.",
        type='warning')
    }
  }
  
  # Riesgo por subproceso ---------------------------------------------------
  
  
  else if (startsWith(input$gestor_modificar_id_caso, "MRS-")) {
    if (nzchar(input$responsable_mod_riesgo_sub) ||
        length(input$cambiar_tipo_impacto_mod_sub) > 0 ||
        nzchar(input$cambiar_probabilidad_riesgo_mod_sub) ||
        nzchar(input$cambiar_impacto_riesgo_mod_sub)) {
      
      shinyalert(
        paste0("Esta acción modificara el riesgo ",str_remove(input$gestor_modificar_id_caso, "MRS-"), " ¿Está seguro de que desea continuar?"),
        type='info',
        showCancelButton = TRUE,
        cancelButtonText = "Cancelar",
        confirmButtonText = "Envíar",
        confirmButtonCol = "#FE4902",
        closeOnClickOutside = TRUE,
        callbackR = function(x) {
          if (x == TRUE) {

            # Primero filtrar por ID_Caso
            casos_filtrados <- casos_pendientes() %>%
              filter(ID_Caso == input$gestor_modificar_id_caso)

            # Verificar si hay registros antes de calcular max
            if (nrow(casos_filtrados) == 0) {
              showNotification("No se encontró el caso en los registros pendientes.", type = "error", duration = 5)
              shinyjs::enable("boton_modificar_caso")
              return()
            }

            casos <- casos_filtrados %>%
              filter(Iteracion == max(Iteracion)) %>%
              slice(1) # Tomar solo la primera fila para evitar duplicados

            iteracion <- casos %>%
              pull(Iteracion)
            
            total_selectors <- selector_count_gestor_mod_sub()
            print(paste("Total en guardar:", total_selectors))
            
            if (total_selectors > 0) {
              
              listas <- sapply(1:total_selectors, function(i) {
                input[[paste0("agente_generador_list_gestor_mod_sub", i)]]
              })
              
              textos <- sapply(1:total_selectors, function(i) {
                input[[paste0("agente_generador_gestor_mod_sub", i)]]
              })
              
              BaseAgentes <- data.frame(
                AgenteGeneradorLista = listas,
                AgenteGeneradorDesc = textos,
                stringsAsFactors = FALSE
              ) %>%
                filter(AgenteGeneradorLista != '' & AgenteGeneradorDesc != '')
              
              Generador <- paste(BaseAgentes$AgenteGeneradorDesc, collapse = ",")
              TipoAgente <- paste(BaseAgentes$AgenteGeneradorLista, collapse = ",")
            }
            else {
              Generador <- ""
              TipoAgente <- ""
            }
            
            tabla_casos <- data.frame(ID_Caso = input$gestor_modificar_id_caso,
                                      ID_Riesgo = casos %>% pull(ID_Riesgo),
                                      Materializado = casos %>% pull(Materializado),
                                      Proceso = casos %>% pull(Proceso),
                                      Subproceso = casos %>% pull(Subproceso),
                                      Detalle = casos %>% pull(Detalle),
                                      Responsable = input$responsable_mod_riesgo_sub,
                                      N1 = casos %>% pull(N1),
                                      N2 = casos %>% pull(N2),
                                      N3 = casos %>% pull(N3),
                                      Tipo_Impacto = paste(input$cambiar_tipo_impacto_mod_sub, collapse = ','),
                                      Generador = Generador,
                                      Prob_Ocurrencia = as.numeric(input$cambiar_probabilidad_riesgo_mod_sub),
                                      Impacto = as.numeric(input$cambiar_impacto_riesgo_mod_sub),
                                      Riesgo_Inherente = as.numeric(as.numeric(input$cambiar_probabilidad_riesgo_mod_sub) * as.numeric(input$cambiar_impacto_riesgo_mod_sub)),
                                      Severidad = calculo_severidad(input$cambiar_probabilidad_riesgo_mod_sub, input$cambiar_impacto_riesgo_mod_sub)[1],
                                      Tratamiento = determinar_tratamiento(as.numeric(input$cambiar_probabilidad_riesgo_mod_sub), as.numeric(input$cambiar_impacto_riesgo_mod_sub)),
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
                                      TipoAgente = TipoAgente,
                                      RelacionadoCon = casos %>% pull(RelacionadoCon),
                                      fecha_creacion = as.POSIXct(NA)
            )
            print(str(tabla_casos))
            dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos, append = TRUE, encoding = 'latin1')
            
            # Convertir a vectores
            tipos <- unlist(strsplit(tabla_casos$TipoAgente, ","))
            generadores <- unlist(strsplit(tabla_casos$Generador, ","))
            
            if (length(tipos) == length(generadores)) {
              resultado <- paste0(tipos, ": ", generadores)
              texto_final <- paste(resultado, collapse = ", ")
            } else {
              warning("Los vectores tienen diferente longitud")
            }

            responsable <- tabla_casos$Responsable
            tipo_impacto <- tabla_casos$Tipo_Impacto
            probabilidad <- tabla_casos$Prob_Ocurrencia
            impacto <- tabla_casos$Impacto
            riesgo_i <- tabla_casos$Riesgo_Inherente
            severidad <- tabla_casos$Severidad
            tratamiento <- tabla_casos$Tratamiento
            generador <- texto_final

            fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")

            id_riesgo_sub <- str_remove(input$gestor_modificar_id_caso, "MRS-")
            
            
            query_update <- glue::glue_sql("
  UPDATE Riesgos1
  SET
    Responsable_riesgo = {responsable},
    Tipo_Impacto = {tipo_impacto},
    Prob_Ocurrencia = {probabilidad},
    Impacto = {impacto},
    Riesgo_Inherente = {riesgo_i},
    Severidad = {severidad},
    Tratamiento = {tratamiento},
    Generador = {generador},
    fecha_modificacion = {fecha_mod}
  WHERE
    ID_Riesgo_Subproceso = {id_riesgo_sub}
", .con = con_pronus_dg)
            
            # Obtener valores actuales ANTES de actualizar
            informacion_actual <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

            # Crear vectores con valores antiguos y nuevos para comparación
            old_values <- c(
              Responsable = as.character(informacion_actual$responsable_r),
              Tipo_Impacto = as.character(informacion_actual$tipo_impacto),
              Generador = as.character(informacion_actual$generador),
              Prob_Ocurrencia = as.character(informacion_actual$prob),
              Impacto = as.character(informacion_actual$imp),
              Riesgo_Inherente = as.character(informacion_actual$riesgoi),
              Severidad = as.character(informacion_actual$nivel),
              Tratamiento = as.character(informacion_actual$tratamiento)
            )

            new_values <- c(
              Responsable = as.character(responsable),
              Tipo_Impacto = as.character(tipo_impacto),
              Generador = as.character(generador),
              Prob_Ocurrencia = as.character(probabilidad),
              Impacto = as.character(impacto),
              Riesgo_Inherente = as.character(riesgo_i),
              Severidad = as.character(severidad),
              Tratamiento = as.character(tratamiento)
            )

            # Generar detalle de modificación
            detalle_modificacion <- generar_detalle_modificacion(old_values, new_values)

            # Ejecutar UPDATE
            DBI::dbExecute(con_pronus_dg, query_update)

            # Logging: Modificación de riesgo por subproceso con detalle
            tryCatch({
              log_action(
                conn = con_pronus_dg,
                caso = "Riesgo",
                id_referencia = id_riesgo_sub,
                accion = "modificación",
                detalle_accion = detalle_modificacion,
                usuario = auth_output()$correo,
                usuario_nombre = persona()
              )
            }, error = function(e) {
              warning(paste("Error al registrar log de modificación de riesgo por subproceso:", e$message))
            })

            informacion_casos <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

#             if (
#               probabilidad != informacion_casos[['prob']] |     ESTO FUE POR ERROR DE DAYANA
#               impacto != informacion_casos[['imp']]
#             ) {
#               query_update2 <- glue::glue_sql("
#   UPDATE Controles1
#   SET
#     fecha_modificacion = {fecha_mod}
#   WHERE
#     ID_Riesgo_Subproceso = {id_riesgo_sub}
# ", .con = con_pronus_dg)
#               
#               DBI::dbExecute(con_pronus_dg, query_update2)
#             }
           
            showNotification("Riesgo modificado con exito.", type = "message", duration = 5)

            Iteracion_val = as.numeric(iteracion) + 1
            id_caso_val = input$gestor_modificar_id_caso

            query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1,
    Iteracion = {Iteracion_val}
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)

            DBI::dbExecute(con_pronus_dg, query)
          }
          shinyjs::enable("boton_modificar_caso")
          selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
          updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
        }
      )
      
    }
  }
  
# Control general -----------------------------------------------------------
  
  
  else if (startsWith(input$gestor_modificar_id_caso, "MC-")) {
    if (nzchar(input$cambiar_nombre_control_mod) ||
        nzchar(input$cambiar_responsable_control_mod) ||
        nzchar(input$cambiar_descripcion_control_mod) ||
        nzchar(input$cambiar_colte_clase_control_mod) ||
        nzchar(input$cambiar_colte_tipo_control_mod) ||
        nzchar(input$cambiar_colte_documentacion_control_mod) ||
        nzchar(input$cambiar_colte_responsable_control_mod) ||
        nzchar(input$cambiar_colte_complejidad_control_mod) ||
        nzchar(input$cambiar_colte_autoevaluacion_mod) ||
        nzchar(input$cambiar_colte_evidencia_control_mod)) {
      
      shinyalert(
        paste0("Esta acción modificara el control ",str_remove(input$gestor_modificar_id_caso, "MC-C"), " de forma general ¿Está seguro de que desea continuar?"),
        type='info',
        showCancelButton = TRUE,
        cancelButtonText = "Cancelar",
        confirmButtonText = "Envíar",
        confirmButtonCol = "#FE4902",
        closeOnClickOutside = TRUE,
        callbackR = function(x) {
          if (x == TRUE) {

            # Primero filtrar por ID_Caso
            casos_filtrados_mc <- casos_pendientes() %>%
              filter(ID_Caso == input$gestor_modificar_id_caso)

            # Verificar si hay registros antes de calcular max
            if (nrow(casos_filtrados_mc) == 0) {
              showNotification("No se encontró el caso en los registros pendientes.", type = "error", duration = 5)
              shinyjs::enable("boton_modificar_caso")
              return()
            }

            iteracion <- casos_filtrados_mc %>%
              filter(Iteracion == max(Iteracion)) %>%
              slice(1) %>%
              pull(Iteracion)

            tabla_casos <- data.frame(ID_Caso = input$gestor_modificar_id_caso,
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
                                                 ID_Control = str_remove(input$gestor_modificar_id_caso, "MC-"),
                                                 Controln = input$cambiar_nombre_control_mod,
                                                 Detalle_Control = input$cambiar_descripcion_control_mod,
                                                 Clase_Control = input$cambiar_colte_clase_control_mod,
                                                 Tipo_Control = input$cambiar_colte_tipo_control_mod,
                                                 Doc_Control = input$cambiar_colte_documentacion_control_mod,
                                                 Resp_Control = input$cambiar_colte_responsable_control_mod,
                                                 Complejidad_Control = input$cambiar_colte_complejidad_control_mod,
                                                 Autoev_Control = input$cambiar_colte_autoevaluacion_mod,
                                                 Evidencia_Aplicacion = input$cambiar_colte_evidencia_control_mod,
                                                 ID_Riesgo_Subproceso = as.character(NA),
                                                 Mitigacion_Ocurrencia = as.numeric(NA),
                                                 Mitigacion_Impacto = as.numeric(NA),
                                                 Iteracion = as.numeric(iteracion) + 1,
                                                 TipoAgente = as.character(NA),
                                                 Responsable_control = input$cambiar_responsable_control_mod,
                                                 RelacionadoCon = as.character(NA),
                                                 fecha_creacion = as.character(NA)
            )
            
            print(str(tabla_casos))
            dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos, append = TRUE, encoding = 'latin1')
            
            
            nombre_con = stringi::stri_trans_nfc(input$cambiar_nombre_control_mod)
            resss = input$cambiar_responsable_control_mod
            descr_control = stringi::stri_trans_nfc(input$cambiar_descripcion_control_mod)
            clase_control = input$cambiar_colte_clase_control_mod
            tipo_control = input$cambiar_colte_tipo_control_mod
            documenta_control = input$cambiar_colte_documentacion_control_mod
            responsable_control = input$cambiar_colte_responsable_control_mod
            comple_control = input$cambiar_colte_complejidad_control_mod
            auto_control = input$cambiar_colte_autoevaluacion_mod
            evide_control = input$cambiar_colte_evidencia_control_mod
            fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
            
            id_control_general <- str_remove(input$gestor_modificar_id_caso, "MC-C")
            
            # Construir la query
            query_update <- glue::glue_sql("
  UPDATE Controles1
  SET
    Controln = {nombre_con},
    Responsable_control = {resss},
    Detalle_Control = {descr_control},
    Clase_Control = {clase_control},
    Tipo_Control = {tipo_control},
    Doc_Control = {documenta_control},
    Resp_Control = {responsable_control},
    Complejidad_Control = {comple_control},
    Autoev_Control = {auto_control},
    Evidencia_Aplicacion = {evide_control},
    fecha_modificacion = {fecha_mod}
  WHERE
    ID_Control = {id_control_general}
", .con = con_pronus_dg)
            
            # Obtener valores actuales ANTES de actualizar
            informacion_actual <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

            # Crear vectores con valores antiguos y nuevos para comparación
            old_values <- c(
              Nombre_Control = as.character(informacion_actual$controln),
              Responsable_Control = as.character(informacion_actual$responsable_control),
              Descripcion_Control = as.character(informacion_actual$descripcion_c),
              Clase_Control = as.character(informacion_actual$clase),
              Tipo_Control = as.character(informacion_actual$tipo),
              Doc_Control = as.character(informacion_actual$documentacion),
              Resp_Control = as.character(informacion_actual$responsable),
              Complejidad_Control = as.character(informacion_actual$complejidad),
              Autoev_Control = as.character(informacion_actual$autoevaluacion),
              Evidencia_Aplicacion = as.character(informacion_actual$evidencia)
            )

            new_values <- c(
              Nombre_Control = as.character(nombre_con),
              Responsable_Control = as.character(resss),
              Descripcion_Control = as.character(descr_control),
              Clase_Control = as.character(clase_control),
              Tipo_Control = as.character(tipo_control),
              Doc_Control = as.character(documenta_control),
              Resp_Control = as.character(responsable_control),
              Complejidad_Control = as.character(comple_control),
              Autoev_Control = as.character(auto_control),
              Evidencia_Aplicacion = as.character(evide_control)
            )

            # Generar detalle de modificación
            detalle_modificacion <- generar_detalle_modificacion(old_values, new_values)

            # Ejecutar UPDATE
            DBI::dbExecute(con_pronus_dg, query_update)

            # Logging: Modificación de control general con detalle
            tryCatch({
              log_action(
                conn = con_pronus_dg,
                caso = "Control",
                id_referencia = paste0("C", id_control_general),
                accion = "modificación",
                detalle_accion = detalle_modificacion,
                usuario = auth_output()$correo,
                usuario_nombre = persona()
              )
            }, error = function(e) {
              warning(paste("Error al registrar log de modificación de control general:", e$message))
            })

            informacion_casos <- fn_informacion_caso(input$gestor_modificar_id_caso, casos_pendientes())

            if (any(
              clase_control != informacion_casos[['clase']] |
              tipo_control != informacion_casos[['tipo']] |
              documenta_control != informacion_casos[['documentacion']] |
              responsable_control != informacion_casos[['responsable']] |
              comple_control != informacion_casos[['complejidad']] |
              auto_control != informacion_casos[['autoevaluacion']] |
              evide_control != informacion_casos[['evidencia']]
            )) {
              # Construir la query
              query_update <- glue::glue_sql("
  UPDATE Riesgos1
  SET
    fecha_modificacion = {fecha_mod}
  WHERE ID_Riesgo_Subproceso IN (SELECT ID_Riesgo_Subproceso FROM Controles1 WHERE ID_Control = {id_control_general})
", .con = con_pronus_dg)
              
              DBI::dbExecute(con_pronus_dg, query_update)
            }
            
            
            showNotification("Control modificado con exito.", type = "message", duration = 5)
            
            Iteracion_val = as.numeric(iteracion) + 1
            id_caso_val = input$gestor_modificar_id_caso
            
            query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1,
    Iteracion = {Iteracion_val}
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)
            
            DBI::dbExecute(con_pronus_dg, query)
          }
          shinyjs::enable("boton_modificar_caso")
          selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
          updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
        }
      )
    }
    else {
      shinyjs::enable("boton_modificar_caso")
      shinyalert(
        "Hay campos incompletos, por favor verifique los campos.",
        type='warning')
    }
  }
})



# Inhabilitar -------------------------------------------------------------


observeEvent(input$inhabilitar_mod, ignoreInit = TRUE, {

## Riesgo General ----------------------------------------------------------

  if (startsWith(input$gestor_modificar_id_caso, "MR-")) {
    shinyalert(
      paste0("Esta acción inhabilitara el riesgo ",str_remove(input$gestor_modificar_id_caso, "MR-R"), " de forma general y sus controles asociados
             ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          fecha_actual <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
          
          riesgo_general = riesgos_colte_poll() %>% 
            filter(ID_Riesgo == str_remove(input$gestor_modificar_id_caso, "MR-R")) %>% 
            mutate(Fecha_inactivacion = fecha_actual) %>% 
            select(ID_Riesgo_Subproceso, Detalle, N1, N2, N3, Fecha_inactivacion, ID_Riesgo,
                   Materializado, Tipo_Impacto, Generador, Prob_Ocurrencia, Impacto, 
                   Riesgo_Inherente, Severidad, Tratamiento, RelacionadoCon, Responsable_riesgo,
                   fecha_creacion)
          
          # control_subproceso = controles_colte_poll() %>% 
          #   filter(ID_Riesgo_Subproceso %in% riesgo_general$ID_Riesgo_Subproceso) %>% 
          #   mutate(Fecha_inactivacion = fecha_actual) %>% 
          #   rename(Nombre_Control = Controln) %>% 
          #   select(-fecha_modificacion, ID_Control, Nombre_Control, Detalle_Control, Clase_Control,
          #          Tipo_Control,Doc_Control,Resp_Control, Complejidad_Control,Autoev_Control,
          #          Evidencia_Aplicacion,ID_Riesgo_Subproceso,Mitigacion_Ocurrencia,Mitigacion_Impacto,
          #          Responsable_control, Fecha_inactivacion, fecha_creacion) 
          
          print(str(riesgo_general))
          # print(str(control_subproceso))
          
          dbWriteTable(con_pronus_dg, 'RiesgosInactivos', riesgo_general, append = TRUE, encoding = 'latin1')
          # dbWriteTable(con_pronus_dg, 'ControlesInactivos', control_subproceso, append = TRUE, encoding = 'latin1')
          
          id_riesgo = str_remove(input$gestor_modificar_id_caso, "MR-R")
          
          # Construir la query
          query_delete <- glue::glue_sql("
  DELETE FROM Riesgos1
  WHERE
    ID_Riesgo = {id_riesgo}
", .con = con_pronus_dg)
          
#           query_delete2 <- glue::glue_sql("
#   DELETE FROM Controles1
#   WHERE ID_Riesgo_Subproceso IN ({riesgo_general$ID_Riesgo_Subproceso*})
# ", .con = con_pronus_dg)

          DBI::dbExecute(con_pronus_dg, query_delete)
          # DBI::dbExecute(con_pronus_dg, query_delete2)

          # Logging: Inactivación de riesgo general
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Riesgo",
              id_referencia = paste0("R", id_riesgo),
              accion = "inactivación",
              detalle_accion = paste0("Inactivación general del riesgo R", id_riesgo, " y movido a RiesgosInactivos"),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de inactivación de riesgo general:", e$message))
          })


          showNotification("Riesgo inactivado con exito.", type = "message", duration = 5)

          id_caso_val = input$gestor_modificar_id_caso
          
          query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)

          DBI::dbExecute(con_pronus_dg, query)
        }
        shinyjs::enable("boton_modificar_caso")
        selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
        updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
      }
    )
    
  }

# Riesgo por subproceso ---------------------------------------------------

  
  else if (startsWith(input$gestor_modificar_id_caso, "MRS-")) {
    shinyalert(
      paste0("Esta acción inhabilitara el riesgo ",str_remove(input$gestor_modificar_id_caso, "MRS-"), " ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          fecha_actual <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
          
          riesgo_subproceso = riesgos_colte_poll() %>% 
            filter(ID_Riesgo_Subproceso == str_remove(input$gestor_modificar_id_caso, "MRS-")) %>% 
            mutate(Fecha_inactivacion = fecha_actual) %>%
            select(ID_Riesgo_Subproceso, Detalle, N1, N2, N3, Fecha_inactivacion, ID_Riesgo,
                   Materializado, Tipo_Impacto, Generador, Prob_Ocurrencia, Impacto, 
                   Riesgo_Inherente, Severidad, Tratamiento, RelacionadoCon, Responsable_riesgo,
                   fecha_creacion)
          
          # control_subproceso = controles_colte_poll() %>% 
          #   filter(ID_Riesgo_Subproceso %in% riesgo_subproceso$ID_Riesgo_Subproceso) %>% 
          #   mutate(Fecha_inactivacion = fecha_actual) %>% 
          #   rename(Nombre_Control = Controln) %>% 
          #   select(-fecha_modificacion, ID_Control, Nombre_Control, Detalle_Control, Clase_Control,
          #          Tipo_Control,Doc_Control,Resp_Control, Complejidad_Control,Autoev_Control,
          #          Evidencia_Aplicacion,ID_Riesgo_Subproceso,Mitigacion_Ocurrencia,Mitigacion_Impacto,
          #          Responsable_control, Fecha_inactivacion, fecha_creacion)
          
          
          print(str(riesgo_subproceso))
          # print(str(control_subproceso))

          dbWriteTable(con_pronus_dg, 'RiesgosInactivos', riesgo_subproceso, append = TRUE, encoding = 'latin1')
          # dbWriteTable(con_pronus_dg, 'ControlesInactivos', control_subproceso, append = TRUE, encoding = 'latin1')
          
          
          id_riesgo_sub <- str_remove(input$gestor_modificar_id_caso, "MRS-")
          
                    # Construir la query
                    query_delete <- glue::glue_sql("
            DELETE FROM Riesgos1
            WHERE
              ID_Riesgo_Subproceso = {id_riesgo_sub}
          ", .con = con_pronus_dg)
                    
          #           query_delete2 <- glue::glue_sql("
          #   DELETE FROM Controles1
          #   WHERE ID_Riesgo_Subproceso IN ({riesgo_subproceso$ID_Riesgo_Subproceso*})
          # ", .con = con_pronus_dg)

                    DBI::dbExecute(con_pronus_dg, query_delete)
                    # DBI::dbExecute(con_pronus_dg, query_delete2)

          # Logging: Inactivación de riesgo por subproceso
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Riesgo",
              id_referencia = id_riesgo_sub,
              accion = "inactivación",
              detalle_accion = paste0("Inactivación del riesgo ", id_riesgo_sub, " para subproceso y movido a RiesgosInactivos"),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de inactivación de riesgo por subproceso:", e$message))
          })


          showNotification("Riesgo inhabilitado con exito.", type = "message", duration = 5)


          id_caso_val = input$gestor_modificar_id_caso

          query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)

          DBI::dbExecute(con_pronus_dg, query)
        }
        shinyjs::enable("boton_modificar_caso")
        selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
        updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
      }
    )
    
  }

# Control general ---------------------------------------------------------

  
  else if (startsWith(input$gestor_modificar_id_caso, "MC-")) {
    shinyalert(
      paste0("Esta acción inhabilitara el control ",str_remove(input$gestor_modificar_id_caso, "MC-C"), " de forma general ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {

          fecha_actual <- format(lubridate::with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
          #controles_colte_poll = dbReadTable(con_pronus_dg, "Controles1")
          
          control_general_inac <- controles_colte_poll() %>% 
            filter(ID_Control == str_remove(input$gestor_modificar_id_caso, "MC-C")) %>%
            mutate(Fecha_inactivacion = fecha_actual) %>% 
            rename(Nombre_Control = Controln) %>% 
            select(-fecha_modificacion, ID_Control, Nombre_Control, Detalle_Control, Clase_Control,
                   Tipo_Control, Doc_Control, Resp_Control, Complejidad_Control, Autoev_Control,
                   Evidencia_Aplicacion, ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto,
                   Responsable_control, Fecha_inactivacion, fecha_creacion) %>% 
            mutate(fecha_creacion = format(lubridate::with_tz(as.POSIXct(fecha_creacion), "UTC"), "%Y-%m-%d %H:%M:%S"))
          
          # riesgo_general = riesgos_colte_poll() %>%
          #   filter(ID_Riesgo_Subproceso %in% control_general$ID_Riesgo_Subproceso) %>%
          #   mutate(Fecha_inactivacion = fecha_actual) %>%
          #   select(ID_Riesgo_Subproceso, Detalle, N1, N2, N3, Fecha_inactivacion, ID_Riesgo,
          #          Materializado, Tipo_Impacto, Generador, Prob_Ocurrencia, Impacto,
          #          Riesgo_Inherente, Severidad, Tratamiento, RelacionadoCon, Responsable_riesgo,
          #          fecha_creacion)
          
          print(str(control_general_inac))
          # print(str(riesgo_general))
          
          # dbWriteTable(con_pronus_dg, 'RiesgosInactivos', riesgo_general, append = TRUE, encoding = "latin1")
          dbWriteTable(con_pronus_dg, 'ControlesInactivos', control_general_inac, append = TRUE, encoding = "latin1")

          id_control = str_remove(input$gestor_modificar_id_caso, "MC-C")

          # Construir la query
          query_delete <- glue::glue_sql("
  DELETE FROM Controles1
  WHERE
    ID_Control = {id_control}
", .con = con_pronus_dg)

#           query_delete2 <- glue::glue_sql("
#   DELETE FROM Riesgos1
#   WHERE ID_Riesgo_Subproceso IN ({riesgo_general$ID_Riesgo_Subproceso*})
# ", .con = con_pronus_dg)
          
          query_update <- glue::glue_sql("
  UPDATE Riesgos1
  SET fecha_modificacion = {fecha_actual}
  WHERE ID_Riesgo_Subproceso IN ({control_general_inac$ID_Riesgo_Subproceso*})
", .con = con_pronus_dg)

          DBI::dbExecute(con_pronus_dg, query_delete)
          DBI::dbExecute(con_pronus_dg, query_update)
          # DBI::dbExecute(con_pronus_dg, query_delete2)

          # Logging: Inactivación de control general
          tryCatch({
            log_action(
              conn = con_pronus_dg,
              caso = "Control",
              id_referencia = paste0("C", id_control),
              accion = "inactivación",
              detalle_accion = paste0("Inactivación general del control C", id_control, " y movido a ControlesInactivos"),
              usuario = auth_output()$correo,
              usuario_nombre = persona()
            )
          }, error = function(e) {
            warning(paste("Error al registrar log de inactivación de control general:", e$message))
          })


          showNotification("Control inactivado con exito.", type = "message", duration = 5)

          id_caso_val = input$gestor_modificar_id_caso

          query <- glue::glue_sql("
  UPDATE Gestor
  SET
    Aprobacion = 1
  WHERE
    ID_Caso = {id_caso_val}
", .con = con_pronus_dg)

          DBI::dbExecute(con_pronus_dg, query)
        }
        shinyjs::enable("boton_modificar_caso")
        selecciones = sort(casos_por_persona_seleccionar_modificar(casos_activos(),persona()), decreasing = TRUE)
        updateSelectInput(session, 'gestor_modificar_id_caso', choices = c(unique(selecciones), '-'), selected = '-')
      }
    )
  }
})
