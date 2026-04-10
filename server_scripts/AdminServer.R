organigramaSARO_r <- reactiveVal(OrganigramaSARO)

observe({
  organigramaSARO_r(organigramaSARO_poll())
})

# Selectores dinámicos que se actualizan con los polls
output$admin_a_delegar <- renderUI({
  req(organigramaSARO_poll())
  saro_data <- organigramaSARO_poll()
  choices <- saro_data %>% filter(DIRECTOR == 0) %>% pull(NOMBRE)
  selectInput("admin_a_delegar", label = "Equipo SARO", choices = choices)
})

output$admin_a_remover <- renderUI({
  req(organigramaSARO_poll())
  saro_data <- organigramaSARO_poll()
  choices <- saro_data %>% filter(DIRECTOR == 2) %>% pull(NOMBRE)
  selectInput("admin_a_remover", label = "Equipo SARO", choices = choices)
})

output$eliminar_usuario_select <- renderUI({
  creds <- credenciales
  req(!is.null(creds), nrow(creds) > 0)
  selectInput('eliminar_usuario_select', label = 'Seleccione Usuario', 
              choices = c(creds$Nombre, ''), selected = '')
})

output$usuario_cambio_perfil <- renderUI({
  req(organigramaCOLTE_poll())
  req(organigramaSARO_poll())
  colte_data <- organigramaCOLTE_poll()
  saro_data <- organigramaSARO_poll()
  selectInput('usuario_cambio_perfil', label = 'Seleccione Usuario',
              choices = c(unique(c(colte_data$NOMBRE, saro_data$NOMBRE)), ''),
              selected = '')
})


observeEvent(input$admin_upload, {
  shinyjs::disable("admin_upload")
  
  shinyalert(
    size = "s",
    paste0("Esta acción añadirá el perfil de director a ", input$admin_a_delegar),
    type='info',
    showCancelButton = TRUE,
    cancelButtonText = "Cancelar",
    confirmButtonText = "Envíar",
    confirmButtonCol = "#A21824",
    closeOnClickOutside = TRUE,
    callbackR = function(x) {
      if (x == TRUE) {
        query1 <- sprintf(
          "UPDATE OrganigramaSARO SET DIRECTOR = 2 WHERE NOMBRE = '%s'",
          input$admin_a_delegar
        )
        dbExecute(con_pronus_dg, query1)
        organigramaSARO <- dbReadTable(con_pronus_dg, "OrganigramaSARO")
        showNotification("El perfil de director se actualizo con éxito.", type = "message", duration = 5)
      }
      shinyjs::enable("admin_upload")
      organigramaSARO <<- dbReadTable(con_pronus_dg, "OrganigramaSARO")
      organigramaSARO_r(dbReadTable(con_pronus_dg, "OrganigramaSARO"))
      organigramaSARO = dbReadTable(con_pronus_dg, "OrganigramaSARO")
    }
  )
})


output$directores_actuales <- renderUI({
  organigramaSARO_r() %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE) %>% 
    paste(collapse = ", ")
})

output$numero_directores_actuales <- renderUI({
  director = organigramaSARO_r() %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  length(director)
})


observeEvent(input$admin_upload_remover, {
  shinyjs::disable("admin_upload_remover")
  
  shinyalert(
    size = "s",
    paste0("Esta acción removerá el perfil de director a ", input$admin_a_remover),
    type='info',
    showCancelButton = TRUE,
    cancelButtonText = "Cancelar",
    confirmButtonText = "Envíar",
    confirmButtonCol = "#A21824",
    closeOnClickOutside = TRUE,
    callbackR = function(x) {
      if (x == TRUE) {
        query1 <- sprintf(
          "UPDATE OrganigramaSARO SET DIRECTOR = 0 WHERE NOMBRE = '%s'",
          input$admin_a_remover
        )
        dbExecute(con_pronus_dg, query1)
        organigramaSARO <- dbReadTable(con_pronus_dg, "OrganigramaSARO")
        showNotification("El perfil de director se removió con éxito.", type = "message", duration = 5)
      }
      shinyjs::enable("admin_upload_remover")
      organigramaSARO <<- dbReadTable(con_pronus_dg, "OrganigramaSARO")
      organigramaSARO_r(dbReadTable(con_pronus_dg, "OrganigramaSARO"))
      organigramaSARO = dbReadTable(con_pronus_dg, "OrganigramaSARO")
    }
  )
})

output$directores_actuales_remover <- renderText({
  organigramaSARO_r() %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE) %>% 
    paste(collapse = ", ")
})

output$numero_directores_actuales_remover <- renderText({
  director = organigramaSARO_r() %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  length(director)
})


# TAB Credenciales --------------------------------------------------------

observeEvent(input$enviar_credenciales, {
  if (!is.null(input$nombre_credencial) && input$nombre_credencial != "" &&
      !is.null(input$correo_credencial) && input$correo_credencial != "" &&
      !is.null(input$cedula_credencial) && input$cedula_credencial != "" &&
      !is.null(input$documento_tipo) && input$documento_tipo != "" &&
      !is.null(input$cargo_agregar_cred) && input$cargo_agregar_cred != "" &&
      !is.null(input$agregar_lider) && input$agregar_lider != "" &&
      !is.null(input$agregar_equipo_saro) && input$agregar_equipo_saro != "") {
    shinyalert(
      paste0("Esta acción subirá a credenciales la persona ", input$nombre_credencial, " ¿Está seguro de que desea continuar?"),
      type='info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Envíar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          
          # Normalizar correo y extraer usuario
          correo_limpio <- iconv(trimws(input$correo_credencial), to = "UTF-8", sub = "")
          correo_limpio <- tolower(correo_limpio)
          user_extraido <- sub("@.*", "", correo_limpio)
          
          # Dataframe de credenciales SIN columna perfil
          creden <- data.frame(
            Nombre  = trimws(input$nombre_credencial),
            Correo  = correo_limpio,
            Usera   = user_extraido,
            Passwor = as.character(trimws(input$cedula_credencial)),
            stringsAsFactors = FALSE
          )
          
          if (input$agregar_lider == 'Sí') {
            aprob = 1
          } else {
            aprob = 0
          }
          
          colte_org <- data.frame(
            TIPO.DOC  = trimws(input$documento_tipo),
            DOCUMENTO = trimws(input$cedula_credencial),
            NOMBRE    = trimws(input$nombre_credencial),
            CORREO    = correo_limpio,
            CARGO     = trimws(input$cargo_agregar_cred),
            APROBADOR = aprob,
            stringsAsFactors = FALSE
          )
          colnames(colte_org) <- c("TIPO DOC", "DOCUMENTO", "NOMBRE", "CORREO", "CARGO", "APROBADOR")
          
          if (input$agregar_equipo_saro == 'Sí') {
            saro <- data.frame(
              CARGO    = trimws(input$cargo_agregar_cred),
              NOMBRE   = trimws(input$nombre_credencial),
              CORREO   = correo_limpio,
              DIRECTOR = 0,
              ANALISTA = 1,
              stringsAsFactors = FALSE
            )
            dbWriteTable(con_pronus_dg,
                         'OrganigramaSARO',
                         value = saro,
                         append = TRUE,
                         row.names = FALSE)
          }
          
          dbWriteTable(con_pronus_dg,
                       'credenciales_rero',
                       value = creden,
                       append = TRUE,
                       row.names = FALSE)
          
          dbWriteTable(con_pronus_dg,
                       'OrganigramaCOLTE',
                       value = colte_org,
                       append = TRUE,
                       row.names = FALSE)
          
          showNotification("Usuario agregado con éxito.", type = "message")
          
          # Actualizar selectores con los nuevos datos
          nuevas_credenciales <- dbReadTable(con_pronus_dg, "credenciales_rero")
          nuevo_colte         <- dbReadTable(con_pronus_dg, "OrganigramaCOLTE")
          nuevo_saro          <- dbReadTable(con_pronus_dg, "OrganigramaSARO")
          
          updateTextInput(session, "nombre_credencial", value = '')
          updateTextInput(session, "correo_credencial", value = '')
          updateTextInput(session, "cedula_credencial", value = '')
          updateSelectInput(session, 'documento_tipo', selected = '')
          updateTextInput(session, "cargo_agregar_cred", value = '')
          updateSelectInput(session, 'agregar_lider', selected = '')
          updateSelectInput(session, 'agregar_equipo_saro', selected = '')
        }
      }
    )
  }
})


observeEvent(input$eliminar_usuario, {
  if (!is.null(input$eliminar_usuario_select) && input$eliminar_usuario_select != "") {
    shinyalert(
      paste0("Esta acción eliminará las credenciales de la persona ", input$eliminar_usuario_select, " ¿Está seguro de que desea continuar?"),
      type = 'info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Enviar",
      confirmButtonCol = "#FE4902",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          tryCatch({
            DBI::dbExecute(con_pronus_dg, 
                           "DELETE FROM credenciales_rero WHERE Nombre = ?", 
                           params = list(input$eliminar_usuario_select))
            DBI::dbExecute(con_pronus_dg, 
                           "DELETE FROM OrganigramaCOLTE WHERE NOMBRE = ?", 
                           params = list(input$eliminar_usuario_select))
            DBI::dbExecute(con_pronus_dg, 
                           "DELETE FROM OrganigramaSARO WHERE NOMBRE = ?", 
                           params = list(input$eliminar_usuario_select))
            showNotification("Usuario eliminado con éxito.", type = "message")
            
            # Actualizar selectores tras eliminación
            nuevas_credenciales <- dbReadTable(con_pronus_dg, "credenciales_rero")
            nuevo_colte         <- dbReadTable(con_pronus_dg, "OrganigramaCOLTE")
            nuevo_saro          <- dbReadTable(con_pronus_dg, "OrganigramaSARO")
            
          }, error = function(e) {
            showNotification(paste("Error al eliminar:", e$message), type = "error")
          })
        }
      }
    )
  }
})


# Gestión de perfiles Líder y SARO ----------------------------------------

output$estado_usuario_actual <- renderUI({
  req(input$usuario_cambio_perfil)
  if (input$usuario_cambio_perfil != "") {
    usuario <- input$usuario_cambio_perfil
    
    es_lider <- FALSE
    existe_colte <- FALSE
    if (usuario %in% organigramaCOLTE_poll()$NOMBRE) {
      existe_colte <- TRUE
      es_lider <- organigramaCOLTE_poll() %>% filter(NOMBRE == usuario) %>% pull(APROBADOR) == 1
    }
    
    es_analista_saro <- FALSE
    existe_saro <- FALSE
    if (usuario %in% organigramaSARO_poll()$NOMBRE) {
      existe_saro <- TRUE
      es_analista_saro <- organigramaSARO_poll() %>% filter(NOMBRE == usuario) %>% pull(ANALISTA) == 1
    }
    
    estado_lider <- if (existe_colte) {
      if (es_lider) "✅ ES LÍDER" else "❌ NO ES LÍDER"
    } else { "❌ NO ESTÁ EN OrganigramaCOLTE" }
    
    estado_saro <- if (existe_saro) {
      if (es_analista_saro) "✅ ES ANALISTA SARO" else "❌ NO ES ANALISTA SARO"
    } else { "❌ NO ESTÁ EN OrganigramaSARO" }
    
    div(
      style = "background-color: #f8f9fa; padding: 10px; border-radius: 5px; border: 1px solid #dee2e6;",
      h5(paste("Estado actual de:", usuario), style = "margin-top: 0;"),
      p(strong("Perfil Líder: "), estado_lider),
      p(strong("Perfil Analista SARO: "), estado_saro)
    )
  }
})

observeEvent(input$usuario_cambio_perfil, {
  if (!is.null(input$usuario_cambio_perfil) && input$usuario_cambio_perfil != "") {
    usuario <- input$usuario_cambio_perfil
    
    es_lider <- FALSE
    if (usuario %in% organigramaCOLTE_poll()$NOMBRE) {
      es_lider <- organigramaCOLTE_poll() %>% filter(NOMBRE == usuario) %>% pull(APROBADOR) == 1
    }
    
    es_analista_saro <- FALSE
    if (usuario %in% organigramaSARO_poll()$NOMBRE) {
      es_analista_saro <- organigramaSARO_poll() %>% filter(NOMBRE == usuario) %>% pull(ANALISTA) == 1
    }
    
    updateCheckboxInput(session, "es_lider", value = es_lider)
    updateCheckboxInput(session, "es_saro", value = es_analista_saro)
  } else {
    updateCheckboxInput(session, "es_lider", value = FALSE)
    updateCheckboxInput(session, "es_saro", value = FALSE)
  }
})

observeEvent(input$aplicar_cambio_perfil, {
  if (!is.null(input$usuario_cambio_perfil) && input$usuario_cambio_perfil != "") {
    
    usuario <- input$usuario_cambio_perfil
    
    es_lider_actual <- FALSE
    if (usuario %in% organigramaCOLTE_poll()$NOMBRE) {
      es_lider_actual <- organigramaCOLTE_poll() %>% filter(NOMBRE == usuario) %>% pull(APROBADOR) == 1
    }
    
    es_saro_actual <- FALSE
    if (usuario %in% organigramaSARO_poll()$NOMBRE) {
      es_saro_actual <- organigramaSARO_poll() %>% filter(NOMBRE == usuario) %>% pull(ANALISTA) == 1
    }
    
    mensaje_acciones <- c()
    
    if (!is.null(input$es_lider)) {
      if (input$es_lider && !es_lider_actual) {
        mensaje_acciones <- c(mensaje_acciones, "Asignar perfil Líder")
      } else if (!input$es_lider && es_lider_actual) {
        mensaje_acciones <- c(mensaje_acciones, "Remover perfil Líder")
      }
    }
    
    if (!is.null(input$es_saro)) {
      if (input$es_saro && !es_saro_actual) {
        mensaje_acciones <- c(mensaje_acciones, "Asignar perfil Analista SARO")
      } else if (!input$es_saro && es_saro_actual) {
        mensaje_acciones <- c(mensaje_acciones, "Remover perfil Analista SARO")
      }
    }
    
    if (length(mensaje_acciones) > 0) {
      mensaje <- paste0("Se realizarán las siguientes acciones para ", usuario, ":\n",
                        paste(mensaje_acciones, collapse = "\n"),
                        "\n\n¿Desea continuar?")
    } else {
      showNotification("No hay cambios que aplicar.", type = "warning")
      return()
    }
    
    shinyalert(
      mensaje,
      type = 'info',
      showCancelButton = TRUE,
      cancelButtonText = "Cancelar",
      confirmButtonText = "Confirmar",
      confirmButtonCol = "#A21824",
      closeOnClickOutside = TRUE,
      callbackR = function(x) {
        if (x == TRUE) {
          tryCatch({
            
            # Gestión del perfil Líder
            if (!is.null(input$es_lider)) {
              if (input$es_lider && !es_lider_actual) {
                existe_colte <- dbGetQuery(con_pronus_dg,
                                           "SELECT COUNT(*) as count FROM OrganigramaCOLTE WHERE NOMBRE = ?",
                                           params = list(usuario))$count > 0
                if (existe_colte) {
                  dbExecute(con_pronus_dg,
                            "UPDATE OrganigramaCOLTE SET APROBADOR = 1 WHERE NOMBRE = ?",
                            params = list(usuario))
                } else {
                  showNotification(paste("El usuario", usuario, "no existe en OrganigramaCOLTE."), type = "warning")
                }
              } else if (!input$es_lider && es_lider_actual) {
                dbExecute(con_pronus_dg,
                          "UPDATE OrganigramaCOLTE SET APROBADOR = 0 WHERE NOMBRE = ?",
                          params = list(usuario))
              }
            }
            
            # Gestión del perfil Analista SARO
            if (!is.null(input$es_saro)) {
              if (input$es_saro && !es_saro_actual) {
                existe_colte <- dbGetQuery(con_pronus_dg,
                                           "SELECT COUNT(*) as count FROM OrganigramaCOLTE WHERE NOMBRE = ?",
                                           params = list(usuario))$count > 0
                if (existe_colte) {
                  existe_saro <- dbGetQuery(con_pronus_dg,
                                            "SELECT COUNT(*) as count FROM OrganigramaSARO WHERE NOMBRE = ?",
                                            params = list(usuario))$count > 0
                  if (existe_saro) {
                    dbExecute(con_pronus_dg,
                              "UPDATE OrganigramaSARO SET ANALISTA = 1 WHERE NOMBRE = ?",
                              params = list(usuario))
                  } else {
                    usuario_data <- dbGetQuery(con_pronus_dg,
                                               "SELECT * FROM OrganigramaCOLTE WHERE NOMBRE = ?",
                                               params = list(usuario))
                    if (nrow(usuario_data) > 0) {
                      saro_data <- data.frame(
                        CARGO    = usuario_data$CARGO[1],
                        NOMBRE   = usuario_data$NOMBRE[1],
                        CORREO   = usuario_data$CORREO[1],
                        DIRECTOR = 0,
                        ANALISTA = 1,
                        stringsAsFactors = FALSE
                      )
                      dbWriteTable(con_pronus_dg,
                                   'OrganigramaSARO',
                                   value = saro_data,
                                   append = TRUE,
                                   row.names = FALSE)
                    }
                  }
                } else {
                  showNotification(paste("El usuario", usuario, "no existe en OrganigramaCOLTE."), type = "warning")
                }
              } else if (!input$es_saro && es_saro_actual) {
                dbExecute(con_pronus_dg,
                          "DELETE FROM OrganigramaSARO WHERE NOMBRE = ?",
                          params = list(usuario))
              }
            }
            
            # Actualizar datos en memoria
            organigramaCOLTE <<- dbReadTable(con_pronus_dg, "OrganigramaCOLTE")
            organigramaSARO  <<- dbReadTable(con_pronus_dg, "OrganigramaSARO")
            
            showNotification("Cambios aplicados con éxito.", type = "message")
            
            updateCheckboxInput(session, "es_lider", value = FALSE)
            updateCheckboxInput(session, "es_saro", value = FALSE)
            
          }, error = function(e) {
            showNotification(paste("Error al aplicar cambios:", e$message), type = "error")
          })
        }
      }
    )
  } else {
    showNotification("Por favor seleccione un usuario.", type = "warning")
  }
})


# Creación macro pro subprocesos ------------------------------------------

observeEvent(input$crear_organigrama, {
  if (input$crear_organigrama == 'Macroproceso') {
    shinyjs::show(id = 'crear_macroproceso')
    shinyjs::hide(id = 'crear_proceso')
    shinyjs::hide(id = 'crear_subproceso')
  } else if (input$crear_organigrama == 'Proceso') {
    shinyjs::hide(id = 'crear_macroproceso')
    shinyjs::show(id = 'crear_proceso')
    shinyjs::hide(id = 'crear_subproceso')
  } else {
    shinyjs::hide(id = 'crear_macroproceso')
    shinyjs::hide(id = 'crear_proceso')
    shinyjs::show(id = 'crear_subproceso')
  }
})

output$macroprocesos_incluidos <- renderText({
  macros <- unique(organigrama_poll()$ID_Macroproceso)
  macros_ordenados <- macros[order(as.numeric(str_extract(macros, "\\d+")))]
  paste(macros_ordenados, collapse = ", ")
})

output$tipo_organigrama <- renderUI({
  req(input$crear_organigrama)
  label_btn <- switch(input$crear_organigrama,
                      "Macroproceso" = "Crear Macroproceso",
                      "Proceso" = "Crear Proceso",
                      "Subproceso" = "Crear Subproceso")
  actionButton("subir_organigrama", label = label_btn)
})

output$procesos_incluidos <- renderText({
  paste(unique(organigrama_poll() %>%
                 filter(ID_Macroproceso == input$seleccion_macro_crear_proceso) %>%
                 pull(ID_Proceso)),
        collapse = ", ")
})

observeEvent(input$crear_organigrama, {
  macroprocesos <- unique(organigrama_poll()$ID_Macroproceso)
  macroprocesos_ordenados <- macroprocesos[order(as.numeric(gsub("M", "", macroprocesos)))]
  if (input$crear_organigrama == 'Proceso') {
    updateSelectInput(session, "seleccion_macro_crear_proceso", choices = c(macroprocesos_ordenados, ''), selected = '')
  } else if (input$crear_organigrama == 'Subproceso') {
    updateSelectInput(session, "seleccion_macro_crear_subproceso", choices = c(macroprocesos_ordenados, ''), selected = '')
  }
})

observeEvent(input$seleccion_macro_crear_subproceso, {
  id_proceso = organigrama_poll() %>%
    filter(ID_Macroproceso == input$seleccion_macro_crear_subproceso) %>%
    pull(ID_Proceso)
  updateSelectInput(session, "seleccion_pro_crear_subproceso", choices = unique(id_proceso))
})

output$subprocesos_incluidos <- renderText({
  paste(unique(organigrama_poll() %>%
                 filter(ID_Proceso == input$seleccion_pro_crear_subproceso) %>%
                 pull(ID_Subproceso)),
        collapse = ", ")
})

observeEvent(input$subir_organigrama, ignoreInit = T, {

  if (input$crear_organigrama == "Macroproceso") {
    id_input = toupper(input$nombre_id_macroproceso_crear)
    org_macroproceso = toupper(unique(organigrama_poll()$ID_Macroproceso))
    if (!(id_input %in% org_macroproceso) &&
        startsWith(id_input, "M") &&
        startsWith(toupper(input$id_proceso_crear), "P") &&
        all(trimws(input$nombre_id_macroproceso_crear) != "",
            trimws(input$nombre_macroproceso_crear) != "",
            trimws(input$nombre_proceso_crear) != "",
            trimws(input$nombre_subproceso_crear) != "",
            trimws(input$id_proceso_crear) != "",
            trimws(input$id_subproceso_crear) != "")) {
      shinyalert(size = "s",
                 paste0("Esta acción subirá el macroproceso: ", id_input, " al sistema, el subproceso completo es ",
                        paste0("PR-",id_input,"-", toupper(input$id_proceso_crear), "-", input$id_subproceso_crear),
                        " ¿desea continuar?"),
                 type='info', showCancelButton = TRUE, cancelButtonText = "Cancelar",
                 confirmButtonText = "Envíar", confirmButtonCol = "#FE4902", closeOnClickOutside = TRUE,
                 callbackR = function(x) {
                   if (x == TRUE) {
                     organigrama_df <- data.frame(
                       ID_Macroproceso = id_input,
                       Macroproceso = toupper(input$nombre_macroproceso_crear),
                       ID_Proceso = paste0(id_input,"-", toupper(input$id_proceso_crear)),
                       Detalle_Proceso = toupper(input$nombre_proceso_crear),
                       ID_Subproceso = paste0("PR-",id_input,"-", toupper(input$id_proceso_crear), "-", input$id_subproceso_crear),
                       Subproceso = toupper(input$nombre_subproceso_crear))
                     dbWriteTable(con_pronus_dg, 'Organigrama', organigrama_df, append = TRUE)
                     updateTextInput(session, "nombre_id_macroproceso_crear", value = '')
                     updateTextInput(session, "nombre_macroproceso_crear", value = '')
                     updateTextInput(session, "nombre_proceso_crear", value = '')
                     updateTextInput(session, "nombre_subproceso_crear", value = '')
                     updateTextInput(session, "id_proceso_crear", value = '')
                     updateTextInput(session, "id_subproceso_crear", value = '')
                     showNotification("El macroproceso se creo con exito.", type = "message", duration = 5)
                   }
                 })
    } else {
      if (id_input %in% org_macroproceso) shinyalert(paste0("El ID del Macroproceso ya se encuentra registrado"), type='warning')
      else if (!(startsWith(id_input, "M"))) shinyalert(paste0("El ID del Macroproceso no sigue la estructura M#"), type='warning')
      else if (!(startsWith(toupper(input$id_proceso_crear), "P"))) shinyalert(paste0("El ID del Proceso no sigue la estructura P#"), type='warning')
      else shinyalert(paste0("Falta completar campos"), type='warning')
    }
  }

  else if (input$crear_organigrama == "Proceso") {
    id_input = paste0(input$seleccion_macro_crear_proceso,"-",toupper(input$nombre_id_proceso_crear_pro))
    org_proceso = toupper(unique(organigrama_poll() %>% filter(ID_Macroproceso == input$seleccion_macro_crear_proceso) %>% pull(ID_Proceso)))
    if (!(id_input %in% org_proceso) &&
        startsWith(toupper(input$nombre_id_proceso_crear_pro), "P") &&
        all(trimws(input$nombre_id_proceso_crear_pro) != "",
            trimws(input$nombre_proceso_crear_pro) != "",
            trimws(input$nombre_subproceso_crear_pro) != "",
            trimws(input$nombre_id_subproceso_crear_pro) != "")) {
      shinyalert(size = "s",
                 paste0("Esta acción subirá el proceso: ", id_input, " al sistema, el subproceso completo es ",
                        paste0("PR-",id_input, "-", input$nombre_id_subproceso_crear_pro), " ¿desea continuar?"),
                 type='info', showCancelButton = TRUE, cancelButtonText = "Cancelar",
                 confirmButtonText = "Envíar", confirmButtonCol = "#FE4902", closeOnClickOutside = TRUE,
                 callbackR = function(x) {
                   if (x == TRUE) {
                     nombre_macro <- organigrama_poll() %>%
                       filter(ID_Macroproceso == input$seleccion_macro_crear_proceso) %>%
                       distinct(Macroproceso) %>% pull(Macroproceso)
                     organigrama_df <- data.frame(
                       ID_Macroproceso = input$seleccion_macro_crear_proceso,
                       Macroproceso = nombre_macro,
                       ID_Proceso = id_input,
                       Detalle_Proceso = toupper(input$nombre_proceso_crear_pro),
                       ID_Subproceso = paste0("PR-",id_input, "-", input$nombre_id_subproceso_crear_pro),
                       Subproceso = toupper(input$nombre_subproceso_crear_pro))
                     dbWriteTable(con_pronus_dg, 'Organigrama', organigrama_df, append = TRUE)
                     updateTextInput(session, "nombre_id_proceso_crear_pro", value = '')
                     updateTextInput(session, "nombre_id_subproceso_crear_pro", value = '')
                     updateTextInput(session, "nombre_proceso_crear_pro", value = '')
                     updateTextInput(session, "nombre_subproceso_crear_pro", value = '')
                     updateSelectInput(session, "seleccion_macro_crear_proceso", selected = '')
                     showNotification("El proceso se creo con exito.", type = "message", duration = 5)
                   }
                 })
    } else {
      if (id_input %in% org_proceso) shinyalert(paste0("El ID del Proceso ya se encuentra registrado"), type='warning')
      else if (!(startsWith(toupper(input$nombre_id_proceso_crear_pro), "P"))) shinyalert(paste0("El ID del Proceso no sigue la estructura P#"), type='warning')
      else shinyalert(paste0("Falta completar campos"), type='warning')
    }
  }

  else {
    id_input = paste0("PR-",input$seleccion_pro_crear_subproceso, "-", input$nombre_id_subproceso_crear_subpro)
    org_subproceso = toupper(unique(organigrama_poll() %>% filter(ID_Proceso == input$seleccion_pro_crear_subproceso) %>% pull(ID_Subproceso)))
    if (!(id_input %in% org_subproceso) &&
        !(startsWith(toupper(input$nombre_id_subproceso_crear_subpro), "P")) &&
        !(startsWith(toupper(input$nombre_id_subproceso_crear_subpro), "M")) &&
        all(trimws(input$nombre_id_subproceso_crear_subpro) != "",
            trimws(input$nombre_subproceso_crear_subpro) != "")) {
      shinyalert(size = "s",
                 paste0("Esta acción subirá el subproceso: ", id_input, " al sistema, ¿desea continuar?"),
                 type='info', showCancelButton = TRUE, cancelButtonText = "Cancelar",
                 confirmButtonText = "Envíar", confirmButtonCol = "#FE4902", closeOnClickOutside = TRUE,
                 callbackR = function(x) {
                   if (x == TRUE) {
                     nombre_macro <- organigrama_poll() %>%
                       filter(ID_Macroproceso == input$seleccion_macro_crear_subproceso) %>%
                       distinct(Macroproceso) %>% pull(Macroproceso)
                     nombre_proceso <- organigrama_poll() %>%
                       filter(ID_Proceso == input$seleccion_pro_crear_subproceso) %>%
                       distinct(Detalle_Proceso) %>% pull(Detalle_Proceso)
                     organigrama_df <- data.frame(
                       ID_Macroproceso = input$seleccion_macro_crear_subproceso,
                       Macroproceso = nombre_macro,
                       ID_Proceso = input$seleccion_pro_crear_subproceso,
                       Detalle_Proceso = nombre_proceso,
                       ID_Subproceso = id_input,
                       Subproceso = toupper(input$nombre_subproceso_crear_subpro))
                     dbWriteTable(con_pronus_dg, 'Organigrama', organigrama_df, append = TRUE)
                     updateTextInput(session, "nombre_id_subproceso_crear_subpro", value = '')
                     updateTextInput(session, "nombre_subproceso_crear_subpro", value = '')
                     updateSelectInput(session, "seleccion_pro_crear_subproceso", selected = '')
                     updateSelectInput(session, "seleccion_macro_crear_subproceso", selected = '')
                     showNotification("El subproceso se creo con exito.", type = "message", duration = 5)
                   }
                 })
    } else {
      if (id_input %in% org_subproceso) shinyalert(paste0("El ID del Subproceso ya se encuentra registrado"), type='warning')
      else if (startsWith(toupper(input$nombre_id_subproceso_crear_subpro), "P") ||
               startsWith(toupper(input$nombre_id_subproceso_crear_subpro), "M")) shinyalert(paste0("El ID del Subproceso no sigue la estructura"), type='warning')
      else shinyalert(paste0("Falta completar campos"), type='warning')
    }
  }
})


# Funcionalidad de Modificación y Eliminación ----------------------------

observeEvent(input$tipo_modificacion, {
  if (input$tipo_modificacion == 'Editar') {
    shinyjs::show(id = 'editar_organigrama')
    shinyjs::hide(id = 'eliminar_organigrama')
  } else if (input$tipo_modificacion == 'Eliminar') {
    shinyjs::hide(id = 'editar_organigrama')
    shinyjs::show(id = 'eliminar_organigrama')
  } else {
    shinyjs::hide(id = 'editar_organigrama')
    shinyjs::hide(id = 'eliminar_organigrama')
  }
})

organigrama_trigger <- reactiveVal(0)

get_organigrama_safe <- reactive({
  organigrama_trigger()
  tryCatch({
    if (exists("con_pronus_dg") && DBI::dbIsValid(con_pronus_dg)) {
      return(dbReadTable(con_pronus_dg, "Organigrama"))
    }
    if (exists("organigrama") && is.data.frame(organigrama) && nrow(organigrama) > 0) {
      return(organigrama)
    }
    return(data.frame())
  }, error = function(e) {
    cat("Error al cargar organigrama:", e$message, "\n")
    return(data.frame())
  })
})

actualizar_selectores_macroprocesos <- function() {
  tryCatch({
    organigrama_data <- get_organigrama_safe()
    if (nrow(organigrama_data) > 0) {
      macroprocesos <- unique(organigrama_data$ID_Macroproceso)
      macroprocesos <- macroprocesos[!is.na(macroprocesos) & macroprocesos != ""]
      if (length(macroprocesos) > 0) {
        nums <- suppressWarnings(as.numeric(gsub("M", "", macroprocesos)))
        macroprocesos_ordenados <- macroprocesos[order(nums, na.last = TRUE)]
        updateSelectInput(session, "macro_editar", choices = c("", macroprocesos_ordenados))
        updateSelectInput(session, "macro_eliminar", choices = c("", macroprocesos_ordenados))
      }
    } else {
      updateSelectInput(session, "macro_editar", choices = c(""))
      updateSelectInput(session, "macro_eliminar", choices = c(""))
    }
  }, error = function(e) {
    updateSelectInput(session, "macro_editar", choices = c(""))
    updateSelectInput(session, "macro_eliminar", choices = c(""))
  })
}

observeEvent(input$tipo_modificacion, {
  if (input$tipo_modificacion %in% c("Editar", "Eliminar")) actualizar_selectores_macroprocesos()
})

observeEvent(organigrama_trigger(), {
  if (!is.null(input$tipo_modificacion) && input$tipo_modificacion %in% c("Editar", "Eliminar")) {
    actualizar_selectores_macroprocesos()
  }
})

observeEvent(input$macro_editar, {
  if (input$macro_editar != "") {
    tryCatch({
      organigrama_data <- get_organigrama_safe()
      procesos <- organigrama_data %>% filter(ID_Macroproceso == input$macro_editar) %>% pull(ID_Proceso) %>% unique()
      procesos <- procesos[!is.na(procesos) & procesos != ""]
      updateSelectInput(session, "proceso_editar", choices = c("", procesos), selected = "")
    }, error = function(e) { updateSelectInput(session, "proceso_editar", choices = c(""), selected = "") })
  } else {
    updateSelectInput(session, "proceso_editar", choices = c(""), selected = "")
  }
  updateSelectInput(session, "subproceso_editar", choices = c(""), selected = "")
  updateCheckboxInput(session, "habilitar_edicion_organigrama", value = FALSE)
})

observeEvent(input$proceso_editar, {
  if (input$proceso_editar != "") {
    tryCatch({
      organigrama_data <- get_organigrama_safe()
      subprocesos <- organigrama_data %>% filter(ID_Proceso == input$proceso_editar) %>% pull(ID_Subproceso) %>% unique()
      subprocesos <- subprocesos[!is.na(subprocesos) & subprocesos != ""]
      updateSelectInput(session, "subproceso_editar", choices = c("", subprocesos), selected = "")
    }, error = function(e) { updateSelectInput(session, "subproceso_editar", choices = c(""), selected = "") })
  } else {
    updateSelectInput(session, "subproceso_editar", choices = c(""), selected = "")
  }
  updateCheckboxInput(session, "habilitar_edicion_organigrama", value = FALSE)
})

observeEvent(input$subproceso_editar, {
  updateCheckboxInput(session, "habilitar_edicion_organigrama", value = FALSE)
})

get_elemento_seleccionado <- reactive({
  macro_val      <- input$macro_editar
  proceso_val    <- input$proceso_editar
  subproceso_val <- input$subproceso_editar
  tryCatch({
    organigrama_data <- get_organigrama_safe()
    if (nrow(organigrama_data) == 0) return(NULL)
    if (!is.null(subproceso_val) && subproceso_val != "" && subproceso_val != "NULL") {
      elemento <- organigrama_data %>% filter(ID_Subproceso == subproceso_val) %>% slice(1)
      if (nrow(elemento) > 0) return(list(tipo="Subproceso", id=elemento$ID_Subproceso, nombre=elemento$Subproceso, id_campo="ID_Subproceso", nombre_campo="Subproceso"))
    }
    if (!is.null(proceso_val) && proceso_val != "" && proceso_val != "NULL") {
      elemento <- organigrama_data %>% filter(ID_Proceso == proceso_val) %>% slice(1)
      if (nrow(elemento) > 0) return(list(tipo="Proceso", id=elemento$ID_Proceso, nombre=elemento$Detalle_Proceso, id_campo="ID_Proceso", nombre_campo="Detalle_Proceso"))
    }
    if (!is.null(macro_val) && macro_val != "" && macro_val != "NULL") {
      elemento <- organigrama_data %>% filter(ID_Macroproceso == macro_val) %>% slice(1)
      if (nrow(elemento) > 0) return(list(tipo="Macroproceso", id=elemento$ID_Macroproceso, nombre=elemento$Macroproceso, id_campo="ID_Macroproceso", nombre_campo="Macroproceso"))
    }
    return(NULL)
  }, error = function(e) { return(NULL) })
})

output$id_elemento_readonly <- renderText({
  input$macro_editar; input$proceso_editar; input$subproceso_editar
  elemento <- get_elemento_seleccionado()
  if (!is.null(elemento)) elemento$id else "Seleccione un elemento"
})

output$nombre_elemento_readonly <- renderText({
  input$macro_editar; input$proceso_editar; input$subproceso_editar
  elemento <- get_elemento_seleccionado()
  if (!is.null(elemento)) elemento$nombre else "Seleccione un elemento"
})

observeEvent(input$habilitar_edicion_organigrama, {
  if (input$habilitar_edicion_organigrama) {
    elemento <- get_elemento_seleccionado()
    if (!is.null(elemento)) {
      updateTextInput(session, "edit_id_elemento", value = elemento$id)
      updateTextInput(session, "edit_nombre_elemento", value = elemento$nombre)
    } else {
      shinyalert("Debe seleccionar el campo para editar", type = "warning")
      updateCheckboxInput(session, "habilitar_edicion_organigrama", value = FALSE)
    }
  }
})

observeEvent(c(input$macro_editar, input$proceso_editar, input$subproceso_editar), {
  if (!is.null(input$habilitar_edicion_organigrama) && input$habilitar_edicion_organigrama) {
    elemento <- get_elemento_seleccionado()
    if (!is.null(elemento)) {
      updateTextInput(session, "edit_id_elemento", value = elemento$id)
      updateTextInput(session, "edit_nombre_elemento", value = elemento$nombre)
    } else {
      updateTextInput(session, "edit_id_elemento", value = "")
      updateTextInput(session, "edit_nombre_elemento", value = "")
    }
  }
}, ignoreInit = TRUE)

observeEvent(input$confirmar_edicion, {
  req(input$edit_id_elemento, input$edit_nombre_elemento)
  elemento <- get_elemento_seleccionado()
  if (is.null(elemento)) { shinyalert("Debe seleccionar un elemento para editar", type = "warning"); return() }
  nuevo_id     <- trimws(input$edit_id_elemento)
  nuevo_nombre <- trimws(input$edit_nombre_elemento)
  if (nuevo_id == "" || nuevo_nombre == "") { shinyalert("Debe completar todos los campos", type = "warning"); return() }

  organigrama_query <- ""
  riesgos_queries <- controles_queries <- casos1_queries <- casosEROS_queries <- c()
  historiaEROS_queries <- EROS_queries <- EROS_queries2 <- EROS_queries3 <- plan_accion_queries <- c()

  if (elemento$tipo == "Macroproceso") {
    if (!grepl("^M", nuevo_id)) { shinyalert("Error: El ID del macroproceso debe empezar con M", type = "error"); return() }
    organigrama_query <- sprintf("UPDATE Organigrama SET ID_Macroproceso='%s', Macroproceso='%s', ID_Proceso=REPLACE(ID_Proceso,'%s-','%s-'), ID_Subproceso=REPLACE(ID_Subproceso,'PR-%s-','PR-%s-') WHERE ID_Macroproceso='%s'", nuevo_id, nuevo_nombre, elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id)
    riesgos_queries   <- c(riesgos_queries,   sprintf("UPDATE Riesgos1 SET ID_Macroproceso='%s', Macroproceso='%s', ID_Proceso=REPLACE(ID_Proceso,'%s-','%s-'), ID_Subproceso=REPLACE(ID_Subproceso,'PR-%s-','PR-%s-'), ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-PR-%s-','-PR-%s-') WHERE ID_Macroproceso='%s'", nuevo_id, nuevo_nombre, elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id))
    casos1_queries    <- c(casos1_queries,    sprintf("UPDATE Casos1 SET ID_Caso=REPLACE(ID_Caso,'-PR-%s-','-PR-%s-'), Proceso=REPLACE(Proceso,'PR-%s-','PR-%s-'), ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'PR-%s-','PR-%s-') WHERE (Proceso LIKE '%%-%s-%%' OR ID_Riesgo_Subproceso LIKE '%%-%s-%%')", elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id, elemento$id))
    controles_queries <- c(controles_queries, sprintf("UPDATE Controles1 SET ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-PR-%s-','-PR-%s-') WHERE ID_Riesgo_Subproceso LIKE '%%-%s-%%'", elemento$id, nuevo_id, elemento$id))
    casosEROS_queries <- c(casosEROS_queries, sprintf("UPDATE CasosEROS SET Proceso=REPLACE(Proceso,'PR-%s-','PR-%s-'), Riesgo=REPLACE(Riesgo,'-PR-%s-','-PR-%s-') WHERE Proceso LIKE 'PR-%s-%%'", elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id))
    historiaEROS_queries <- c(historiaEROS_queries, sprintf("UPDATE HistoriaColteEROS SET Proceso=REPLACE(Proceso,'PR-%s-','PR-%s-'), Riesgo=REPLACE(Riesgo,'-PR-%s-','-PR-%s-') WHERE Proceso LIKE 'PR-%s-%%'", elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id))
    EROS_queries  <- c(EROS_queries,  sprintf("UPDATE EROS SET Proceso=STUFF(Proceso,CHARINDEX('%s',Proceso),LEN('%s'),'%s'), Codigo_riesgo=REPLACE(Codigo_riesgo,'-PR-%s-','-PR-%s-') WHERE Codigo_riesgo LIKE '%%-PR-%s-%%'", elemento$id, elemento$id, nuevo_id, elemento$id, nuevo_id, elemento$id))
    EROS_queries2 <- c(EROS_queries2, sprintf("UPDATE EROS SET subproceso_plan=REPLACE(Codigo_riesgo,'PR-%s-','PR-%s-') WHERE subproceso_plan LIKE 'PR-%s-%%'", elemento$id, nuevo_id, elemento$id))
    EROS_queries3 <- c(EROS_queries3, sprintf("UPDATE EROS SET riesgo_materializado=REPLACE(riesgo_materializado,'-PR-%s-','-PR-%s-') WHERE riesgo_materializado LIKE '-PR-%s-%%'", elemento$id, nuevo_id, elemento$id))
    plan_accion_queries <- c(plan_accion_queries, sprintf("UPDATE PlanAccionEROS SET Riesgo=REPLACE(Riesgo,'-PR-%s-','-PR-%s-') WHERE Riesgo LIKE '%%-PR-%s-%%'", elemento$id, nuevo_id, elemento$id))

  } else if (elemento$tipo == "Proceso") {
    if (!grepl("^P", nuevo_id)) { shinyalert("Error: El ID del proceso debe empezar con P", type = "error"); return() }
    if (grepl("-", nuevo_id))   { shinyalert("Error: Solo la parte del proceso (ej: P1)", type = "error"); return() }
    macro_actual <- sub("-.*", "", elemento$id)
    nuevo_id_proceso_completo <- paste0(macro_actual, "-", nuevo_id)
    organigrama_query <- sprintf("UPDATE Organigrama SET ID_Proceso='%s', Detalle_Proceso='%s', ID_Subproceso=REPLACE(ID_Subproceso,'%s-','%s-') WHERE ID_Proceso='%s'", nuevo_id_proceso_completo, nuevo_nombre, elemento$id, nuevo_id_proceso_completo, elemento$id)
    riesgos_queries   <- c(riesgos_queries,   sprintf("UPDATE Riesgos1 SET ID_Proceso='%s', Detalle_Proceso='%s', ID_Subproceso=REPLACE(ID_Subproceso,'%s-','%s-'), ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s-','-%s-') WHERE ID_Proceso='%s'", nuevo_id_proceso_completo, nuevo_nombre, elemento$id, nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id))
    controles_queries <- c(controles_queries, sprintf("UPDATE Controles1 SET ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s-','-%s-') WHERE ID_Riesgo_Subproceso LIKE '%%-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id))
    casos1_queries    <- c(casos1_queries,    sprintf("UPDATE Casos1 SET ID_Caso=REPLACE(ID_Caso,'-%s-','-%s-'), Proceso=REPLACE(Proceso,'%s-','%s-'), ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s-','-%s-') WHERE (Proceso LIKE '%%-%s-%%' OR ID_Riesgo_Subproceso LIKE '%%-%s-%%')", elemento$id, nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id, elemento$id))
    casosEROS_queries <- c(casosEROS_queries, sprintf("UPDATE CasosEROS SET Proceso=REPLACE(Proceso,'%s-','%s-'), Riesgo=REPLACE(Riesgo,'-%s-','-%s-') WHERE Proceso LIKE '%%-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id))
    historiaEROS_queries <- c(historiaEROS_queries, sprintf("UPDATE HistoriaColteEROS SET Proceso=REPLACE(Proceso,'PR-%s-','PR-%s-'), Riesgo=REPLACE(Riesgo,'-PR-%s-','-PR-%s-') WHERE Proceso LIKE 'PR-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id))
    EROS_queries  <- c(EROS_queries,  sprintf("UPDATE EROS SET Proceso='%s', Codigo_riesgo=REPLACE(Codigo_riesgo,'-PR-%s-','-PR-%s-') WHERE Codigo_riesgo LIKE '%%-PR-%s-%%'", nuevo_id_proceso_completo, elemento$id, nuevo_id_proceso_completo, elemento$id))
    EROS_queries2 <- c(EROS_queries2, sprintf("UPDATE EROS SET subproceso_plan=REPLACE(Codigo_riesgo,'PR-%s-','PR-%s-') WHERE subproceso_plan LIKE 'PR-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id))
    EROS_queries3 <- c(EROS_queries3, sprintf("UPDATE EROS SET riesgo_materializado=REPLACE(riesgo_materializado,'-PR-%s-','-PR-%s-') WHERE riesgo_materializado LIKE '-PR-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id))
    plan_accion_queries <- c(plan_accion_queries, sprintf("UPDATE PlanAccionEROS SET Riesgo=REPLACE(Riesgo,'-PR-%s-','-PR-%s-') WHERE Riesgo LIKE '%%-PR-%s-%%'", elemento$id, nuevo_id_proceso_completo, elemento$id))

  } else if (elemento$tipo == "Subproceso") {
    if (grepl("[^0-9]", nuevo_id)) { shinyalert("Error: Solo números para el subproceso (ej: 01)", type = "error"); return() }
    proceso_actual <- sub("^PR-(.*)-(\\d+)$", "\\1", elemento$id)
    nuevo_id_subproceso_completo <- paste0("PR-", proceso_actual, "-", nuevo_id)
    organigrama_query <- sprintf("UPDATE Organigrama SET ID_Subproceso='%s', Subproceso='%s' WHERE ID_Subproceso='%s'", nuevo_id_subproceso_completo, nuevo_nombre, elemento$id)
    riesgos_queries   <- c(riesgos_queries,   sprintf("UPDATE Riesgos1 SET ID_Subproceso='%s', Subproceso='%s', ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s','-%s') WHERE ID_Subproceso='%s'", nuevo_id_subproceso_completo, nuevo_nombre, elemento$id, nuevo_id_subproceso_completo, elemento$id))
    controles_queries <- c(controles_queries, sprintf("UPDATE Controles1 SET ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s','-%s') WHERE ID_Riesgo_Subproceso LIKE '%%-%s'", elemento$id, nuevo_id_subproceso_completo, elemento$id))
    casos1_queries    <- c(casos1_queries,    sprintf("UPDATE Casos1 SET ID_Caso=REPLACE(ID_Caso,'-%s','-%s'), Proceso='%s', Subproceso='%s', ID_Riesgo_Subproceso=REPLACE(ID_Riesgo_Subproceso,'-%s','-%s') WHERE (Proceso LIKE '%s' OR ID_Riesgo_Subproceso LIKE '%%-%s')", elemento$id, nuevo_id_subproceso_completo, nuevo_id_subproceso_completo, nuevo_nombre, elemento$id, nuevo_id_subproceso_completo, elemento$id, elemento$id))
    casosEROS_queries <- c(casosEROS_queries, sprintf("UPDATE CasosEROS SET Proceso='%s', Riesgo=REPLACE(Riesgo,'-%s','-%s') WHERE Proceso LIKE '%s'", nuevo_id_subproceso_completo, elemento$id, nuevo_id_subproceso_completo, elemento$id))
    historiaEROS_queries <- c(historiaEROS_queries, sprintf("UPDATE HistoriaColteEROS SET Proceso='%s', Riesgo=REPLACE(Riesgo,'-%s','-%s') WHERE Proceso LIKE '%s'", nuevo_id_subproceso_completo, elemento$id, nuevo_id_subproceso_completo, elemento$id))
    EROS_queries  <- c(EROS_queries,  sprintf("UPDATE EROS SET Codigo_riesgo=REPLACE(Codigo_riesgo,'-%s','-%s'), nombre_subproceso='%s' WHERE Codigo_riesgo LIKE '%%-%s'", elemento$id, nuevo_id_subproceso_completo, nuevo_nombre, elemento$id))
    EROS_queries2 <- c(EROS_queries2, sprintf("UPDATE EROS SET subproceso_plan='%s' WHERE subproceso_plan LIKE '%s'", nuevo_id_subproceso_completo, elemento$id))
    EROS_queries3 <- c(EROS_queries3, sprintf("UPDATE EROS SET riesgo_materializado=REPLACE(riesgo_materializado,'-%s','-%s') WHERE riesgo_materializado LIKE '%%-%s'", elemento$id, nuevo_id_subproceso_completo, elemento$id))
    plan_accion_queries <- c(plan_accion_queries, sprintf("UPDATE PlanAccionEROS SET Riesgo=REPLACE(Riesgo,'-%s','-%s') WHERE Riesgo LIKE '%%-%s'", elemento$id, nuevo_id_subproceso_completo, elemento$id))
  }

  shinyalert(size = "s",
             paste0("¿Desea actualizar el ", tolower(elemento$tipo), " '", elemento$id, "'?"),
             type='info', showCancelButton=TRUE, cancelButtonText="Cancelar",
             confirmButtonText="Confirmar", confirmButtonCol="#A21824", closeOnClickOutside=TRUE,
             callbackR = function(x) {
               if (x == TRUE) {
                 tryCatch({
                   dbExecute(con_pronus_dg, organigrama_query)
                   for (q in riesgos_queries)       dbExecute(con_pronus_dg, q)
                   for (q in controles_queries)     dbExecute(con_pronus_dg, q)
                   for (q in casos1_queries)        dbExecute(con_pronus_dg, q)
                   for (q in casosEROS_queries)     dbExecute(con_pronus_dg, q)
                   for (q in historiaEROS_queries)  dbExecute(con_pronus_dg, q)
                   for (q in EROS_queries)          dbExecute(con_pronus_dg, q)
                   for (q in EROS_queries2)         dbExecute(con_pronus_dg, q)
                   for (q in EROS_queries3)         dbExecute(con_pronus_dg, q)
                   for (q in plan_accion_queries)   dbExecute(con_pronus_dg, q)
                   showNotification(paste("El", tolower(elemento$tipo), "se actualizó con éxito."), type="message", duration=5)
                   updateTextInput(session, "edit_id_elemento", value="")
                   updateTextInput(session, "edit_nombre_elemento", value="")
                   updateCheckboxInput(session, "habilitar_edicion_organigrama", value=FALSE)
                   updateSelectInput(session, "macro_editar", selected="")
                   updateSelectInput(session, "proceso_editar", selected="")
                   updateSelectInput(session, "subproceso_editar", selected="")
                   organigrama_trigger(organigrama_trigger() + 1)
                   actualizar_selectores_macroprocesos()
                 }, error = function(e) {
                   showNotification(paste("Error al actualizar:", e$message), type="error", duration=10)
                 })
               }
             })
})

observeEvent(input$macro_eliminar, {
  if (input$macro_eliminar != "") {
    tryCatch({
      procesos <- unique(get_organigrama_safe() %>% filter(ID_Macroproceso == input$macro_eliminar) %>% pull(ID_Proceso))
      procesos <- procesos[!is.na(procesos) & procesos != ""]
      updateSelectInput(session, "proceso_eliminar", choices = c("", procesos))
    }, error = function(e) { updateSelectInput(session, "proceso_eliminar", choices = c("")) })
  } else { updateSelectInput(session, "proceso_eliminar", choices = c("")) }
  updateSelectInput(session, "subproceso_eliminar", choices = c(""))
})

observeEvent(input$proceso_eliminar, {
  if (input$proceso_eliminar != "") {
    tryCatch({
      subprocesos <- unique(get_organigrama_safe() %>% filter(ID_Proceso == input$proceso_eliminar) %>% pull(ID_Subproceso))
      subprocesos <- subprocesos[!is.na(subprocesos) & subprocesos != ""]
      updateSelectInput(session, "subproceso_eliminar", choices = c("", subprocesos))
    }, error = function(e) { updateSelectInput(session, "subproceso_eliminar", choices = c("")) })
  } else { updateSelectInput(session, "subproceso_eliminar", choices = c("")) }
})

output$info_elemento_eliminar <- renderUI({
  req(input$nivel_eliminar)
  tryCatch({
    organigrama_data <- get_organigrama_safe()
    if (nrow(organigrama_data) == 0) return(p("No hay datos disponibles"))
    if (input$nivel_eliminar == "Macroproceso" && input$macro_eliminar != "") {
      elemento <- organigrama_data %>% filter(ID_Macroproceso == input$macro_eliminar) %>% slice(1)
      if (nrow(elemento) == 0) return(p("Elemento no encontrado"))
      procesos_count    <- organigrama_data %>% filter(ID_Macroproceso == input$macro_eliminar) %>% distinct(ID_Proceso) %>% nrow()
      subprocesos_count <- organigrama_data %>% filter(ID_Macroproceso == input$macro_eliminar) %>% nrow()
      div(p(strong("ID Macroproceso: "), elemento$ID_Macroproceso),
          p(strong("Nombre: "), elemento$Macroproceso),
          p(strong("Procesos asociados: "), procesos_count),
          p(strong("Subprocesos asociados: "), subprocesos_count),
          p(em("NOTA: Al eliminar este macroproceso se eliminarán también todos sus procesos y subprocesos asociados."), style = "color: #dc3545; font-weight: bold;"))
    } else if (input$nivel_eliminar == "Proceso" && input$proceso_eliminar != "") {
      elemento <- organigrama_data %>% filter(ID_Proceso == input$proceso_eliminar) %>% slice(1)
      if (nrow(elemento) == 0) return(p("Elemento no encontrado"))
      subprocesos_count <- organigrama_data %>% filter(ID_Proceso == input$proceso_eliminar) %>% nrow()
      div(p(strong("ID Proceso: "), elemento$ID_Proceso),
          p(strong("Nombre: "), elemento$Detalle_Proceso),
          p(strong("Macroproceso: "), elemento$Macroproceso),
          p(strong("Subprocesos asociados: "), subprocesos_count),
          p(em("NOTA: Al eliminar este proceso se eliminarán también todos sus subprocesos asociados."), style = "color: #dc3545; font-weight: bold;"))
    } else if (input$nivel_eliminar == "Subproceso" && input$subproceso_eliminar != "") {
      elemento <- organigrama_data %>% filter(ID_Subproceso == input$subproceso_eliminar) %>% slice(1)
      if (nrow(elemento) == 0) return(p("Elemento no encontrado"))
      div(p(strong("ID Subproceso: "), elemento$ID_Subproceso),
          p(strong("Nombre: "), elemento$Subproceso),
          p(strong("Proceso: "), elemento$Detalle_Proceso),
          p(strong("Macroproceso: "), elemento$Macroproceso))
    }
  }, error = function(e) { p("Error al cargar la información del elemento") })
})

observeEvent(input$eliminar_elemento, {
  req(input$nivel_eliminar)
  nivel <- input$nivel_eliminar
  elemento_info <- ""
  query <- ""
  if (nivel == "Macroproceso" && input$macro_eliminar != "") {
    elemento_info <- input$macro_eliminar
    query <- sprintf("DELETE FROM Organigrama WHERE ID_Macroproceso = '%s'", input$macro_eliminar)
  } else if (nivel == "Proceso" && input$proceso_eliminar != "") {
    elemento_info <- input$proceso_eliminar
    query <- sprintf("DELETE FROM Organigrama WHERE ID_Proceso = '%s'", input$proceso_eliminar)
  } else if (nivel == "Subproceso" && input$subproceso_eliminar != "") {
    elemento_info <- input$subproceso_eliminar
    query <- sprintf("DELETE FROM Organigrama WHERE ID_Subproceso = '%s'", input$subproceso_eliminar)
  }
  if (query != "") {
    shinyalert(size="s",
               paste0("¿Está seguro de eliminar permanentemente el ", tolower(nivel), " ", elemento_info, "? Esta acción no se puede deshacer."),
               type='warning', showCancelButton=TRUE, cancelButtonText="Cancelar",
               confirmButtonText="Eliminar", confirmButtonCol="#dc3545", closeOnClickOutside=TRUE,
               callbackR = function(x) {
                 if (x == TRUE) {
                   tryCatch({
                     dbExecute(con_pronus_dg, query)
                     showNotification(paste("El", tolower(nivel), "se eliminó con éxito."), type="message", duration=5)
                     updateSelectInput(session, "nivel_eliminar", selected="")
                     updateSelectInput(session, "macro_eliminar", selected="")
                     updateSelectInput(session, "proceso_eliminar", selected="")
                     updateSelectInput(session, "subproceso_eliminar", selected="")
                     organigrama_trigger(organigrama_trigger() + 1)
                   }, error = function(e) {
                     showNotification(paste("Error al eliminar:", e$message), type="error", duration=10)
                   })
                 }
               })
  }
})


# Logs de Auditoría -------------------------------------------------------

obtener_logs <- eventReactive(input$btn_actualizar, {
  rango_q <- rango_trimestre_actual_sql(Sys.Date())
  query <- sprintf("SELECT * FROM LogsSARO WHERE Fecha_Hora >= '%s' AND Fecha_Hora < '%s' ORDER BY Fecha_Hora DESC",
                   rango_q$inicio_sql, rango_q$fin_excl_sql)
  logs <- DBI::dbGetQuery(con_pronus_dg, query)
  logs$Fecha_Hora <- as.POSIXct(logs$Fecha_Hora, tz = "UTC") - lubridate::hours(5)
  logs$Fecha_Hora <- format(logs$Fecha_Hora, "%d/%m/%Y %H:%M:%S")
  logs
}, ignoreNULL = FALSE)

output$rango_trimestre_logs <- renderText({
  rango_q <- rango_trimestre_actual(Sys.Date())
  paste0("Mostrando trimestre actual: ", format(rango_q$inicio, "%d/%m/%Y"), " a ", format(rango_q$fin, "%d/%m/%Y"))
})

output$tabla_logs <- renderDT({
  req(obtener_logs())
  datatable(obtener_logs(), options = list(pageLength = 10, autoWidth = TRUE), rownames = FALSE, filter = "top")
})

fetch_logs_trimestre <- function(ano, trimestre) {
  rango_q <- rango_trimestre_desde_ano_q_sql(ano, trimestre)
  query <- sprintf("SELECT * FROM LogsSARO WHERE Fecha_Hora >= '%s' AND Fecha_Hora < '%s' ORDER BY Fecha_Hora DESC",
                   rango_q$inicio_sql, rango_q$fin_excl_sql)
  logs <- DBI::dbGetQuery(con_pronus_dg, query)
  logs$Fecha_Hora <- as.POSIXct(logs$Fecha_Hora, tz = "UTC") - lubridate::hours(5)
  logs$Fecha_Hora <- format(logs$Fecha_Hora, "%d/%m/%Y %H:%M:%S")
  logs
}

output$btn_descargar_logs <- downloadHandler(
  filename = function() {
    req(input$trimestre_descarga)
    paste0("Logs_Trimestre_", input$trimestre_descarga, ".xlsx")
  },
  content = function(file) {
    req(input$trimestre_descarga)
    partes    <- strsplit(input$trimestre_descarga, "-", fixed = TRUE)[[1]]
    ano       <- as.integer(partes[1])
    trimestre <- as.integer(partes[2])
    logs_q <- fetch_logs_trimestre(ano, trimestre)
    openxlsx::write.xlsx(logs_q, file, asTable = TRUE)
  }
)