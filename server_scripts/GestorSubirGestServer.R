
# Subir Gestión -----------------------------------------------------------

observeEvent(input$subir_gestion, ignoreInit = TRUE, {
  shinyjs::disable("subir_gestion")
  
  if ((input$cambiar_probabilidad_riesgo != "" &
       input$cambiar_impacto_riesgo != "" &
       input$cambiar_descripcion_riesgo != "" |
       input$cambiar_descripcion_control != "") |
      substr(input$gestor_id_caso, start = 1, stop = 2) == "AC" |
      substr(input$gestor_id_caso, start = 1, stop = 2) == "CE") {
    
    ultimo_caso <- casos_pendientes() %>%
      filter(ID_Caso == input$gestor_id_caso) %>%
      filter(Iteracion == max(Iteracion)) %>% 
      distinct(ID_Caso, .keep_all = TRUE)          # ESTA ES UNA SOLUCION TEMPORAL A LA REPETICION DE IDS
    
    shinyalert(size = "s",
               if (input$aprobacion_gestor == "Sí") {
                 if (director_val() != 0 & substr(input$gestor_id_caso, start = 1, stop = 2) == "CE") {
                   paste0("Caso: ", input$gestor_id_caso, " Delegado a  "," ", input$gestor_cambiar_responsable, sep = "")
                 }
                 else {
                   paste0("Aprobado: ", input$gestor_id_caso, " por  "," ", persona(), sep = "")
                 }
               }
               else {
                 if (director_val() == 0 & substr(input$gestor_id_caso, start = 1, stop = 2) == "CE") {
                   paste0("No Aprobado: ", input$gestor_id_caso, " por  "," ", persona(), " y delegadó a ", input$gestor_cambiar_responsable, sep = "")
                 }
                 else {
                   paste0("No Aprobado: ", input$gestor_id_caso, " por  "," ", persona(), sep = "") 
                 }
               }
               ,type='info',
               showCancelButton = TRUE,
               cancelButtonText = "Cancelar",
               confirmButtonText = "Envíar",
               confirmButtonCol = "#FE4902",
               closeOnClickOutside = TRUE,
               callbackR = function(x) {
                 if (x == TRUE) {

# Subir Riesgos -----------------------------------------------------------

                   
                   if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CR"){
                   
                     
                     informacion_casos <- fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
                     generador_values <- unlist(strsplit(informacion_casos[[11]], ","))
                     #tipo_agente_values <- unlist(strsplit(informacion_casos[[30]], ","))
                     
                     total_selectors <- length(generador_values) + added_selectors_count()
                     
                     if (total_selectors != 0) {
                       listas <- sapply(1:total_selectors, function(i) {
                         input[[paste0("agente_generador_list_gestor", i)]]
                       })
                       
                       textos <- sapply(1:total_selectors, function(i) {
                         input[[paste0("agente_generador_gestor", i)]]
                       })
                       
                       BaseAgentes <- data.frame(
                         AgenteGeneradorLista = listas,
                         AgenteGeneradorDesc = textos,
                         stringsAsFactors = FALSE
                       ) %>%
                         filter(AgenteGeneradorLista != '' & AgenteGeneradorDesc != '')  # Filtra filas vacías
                       print(paste(BaseAgentes$AgenteGeneradorLista, collapse = ','))
                       print(length(paste(BaseAgentes$AgenteGeneradorLista, collapse = ',')))
                       print(paste(BaseAgentes$AgenteGeneradorDesc, collapse = ','))
                       print(added_selectors_count())   #ESTO NO SE GUARDA
                       
                       Generador = paste(BaseAgentes$AgenteGeneradorDesc, collapse = ',')
                       TipoAgente = paste(BaseAgentes$AgenteGeneradorLista, collapse = ',')
                     }
                     else {
                       Generador = ""
                       TipoAgente = ""
                     }
                     
                     
                     tabla_casos_pendientes <- data.frame(ID_Caso = input$gestor_id_caso,
                                                          ID_Riesgo = ultimo_caso$ID_Riesgo,
                                                          Materializado = input$cambiar_riesgo_materializado,
                                                          Proceso = fn_informacion_proceso_colte(organigrama, input$cambiar_subproceso_asociado_gest)[[4]][1], 
                                                          Subproceso = input$cambiar_subproceso_asociado_gest,
                                                          Detalle = input$cambiar_descripcion_riesgo,
                                                          Responsable = input$cambiar_responsable_r_colte,
                                                          N1 = input$gestor_cambiar_riesgo_operacional1,
                                                          N2 = input$gestor_cambiar_riesgo_operacional_2,
                                                          N3 = input$gestor_cambiar_riesgo_operacional_3,
                                                          Tipo_Impacto = paste(input$cambiar_tipo_impacto, collapse = ','),
                                                          Generador = Generador,
                                                          # Generador = input$cambiar_agente_generador,
                                                          Prob_Ocurrencia = as.numeric(input$cambiar_probabilidad_riesgo),
                                                          Impacto = as.numeric(input$cambiar_impacto_riesgo),
                                                          Riesgo_Inherente = as.numeric(as.numeric(input$cambiar_probabilidad_riesgo)*as.numeric(input$cambiar_impacto_riesgo)), 
                                                          Severidad = calculo_severidad(input$cambiar_probabilidad_riesgo, input$cambiar_impacto_riesgo)[1],
                                                          Tratamiento = determinar_tratamiento(as.numeric(input$cambiar_probabilidad_riesgo), as.numeric(input$cambiar_impacto_riesgo)),
                                                          ID_Control = NA,
                                                          Controln = NA,
                                                          Detalle_Control = NA,
                                                          Clase_Control = NA, 
                                                          Tipo_Control = NA,
                                                          Doc_Control = NA,
                                                          Resp_Control = NA,
                                                          Complejidad_Control = NA,
                                                          Autoev_Control = NA,
                                                          Evidencia_Aplicacion = NA,
                                                          ID_Riesgo_Subproceso = NA,
                                                          Mitigacion_Ocurrencia = NA,
                                                          Mitigacion_Impacto = NA,
                                                          Iteracion = as.numeric(ultimo_caso$Iteracion) + 1,
                                                          TipoAgente = TipoAgente,
                                                          RelacionadoCon = paste(input$relacionado_con_gestor_riesgo, collapse = ',')
                                                          )
                     
                     dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
                     
                     lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
                     
                     correo1 = lista_correos$correo1
                     correo2 = lista_correos$correo2
                     correo_director = lista_correos$director
                     
                     if (input$aprobacion_gestor == "Sí") {
                       
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("Aprobación riesgo ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la aprobación del riesgo ", tabla_casos_pendientes$ID_Caso, " por parte de ", persona(), "\n",
                       #     " con la siguiente descripción:\n", tabla_casos_pendientes$Detalle, "\n\n",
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
                     else {
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("No aprobación del riesgo ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la denegación de las aprobaciones del riesgo ", tabla_casos_pendientes$ID_Caso, " por parte de ", persona(), "\n",
                       #     "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
                       #     " atributos y volver a aprobarlo o emitir sus observaciones al correo",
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
                     
                     # sqlSave(conexion, tabla_casos_pendientes, tablename = "Casos1", append = TRUE, rownames = FALSE)

# Asociar control ---------------------------------------------------------

                     
                   } else if(substr(input$gestor_id_caso, start = 1, stop = 2) == "AC") {
                     
                     informacion_caso_actual = fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
                     
                     tabla_casos_pendientes <- data.frame(ID_Caso = input$gestor_id_caso,
                                                          ID_Riesgo = informacion_caso_actual[['idriesgo']],
                                                          Materializado = informacion_caso_actual[['materializado']],
                                                          Proceso = informacion_caso_actual[['idproceso']],
                                                          Subproceso = informacion_caso_actual[['subproceso']],
                                                          Detalle = informacion_caso_actual[['descripcion_r']],
                                                          Responsable = informacion_caso_actual[["responsable_r"]],
                                                          N1 = informacion_caso_actual[["n1"]],
                                                          N2 = informacion_caso_actual[["n2"]],
                                                          N3 = informacion_caso_actual[["n3"]],
                                                          Tipo_Impacto = informacion_caso_actual[['tipo_impacto']],
                                                          Generador = informacion_caso_actual[["generador"]],
                                                          Prob_Ocurrencia = as.numeric(informacion_caso_actual[['prob']]),
                                                          Impacto = as.numeric(informacion_caso_actual[['imp']]),
                                                          Riesgo_Inherente = as.numeric(informacion_caso_actual[['riesgoi']]), 
                                                          Severidad = informacion_caso_actual[['nivel']],
                                                          Tratamiento = informacion_caso_actual[['tratamiento']],
                                                          ID_Control = informacion_caso_actual[['id_control']],
                                                          Controln = informacion_caso_actual[['controln']],
                                                          Detalle_Control =  informacion_caso_actual[['descripcion_c']],
                                                          Clase_Control = informacion_caso_actual[['clase']], 
                                                          Tipo_Control = informacion_caso_actual[['tipo']],
                                                          Doc_Control = informacion_caso_actual[['documentacion']],
                                                          Resp_Control = informacion_caso_actual[['responsable']],
                                                          Complejidad_Control = informacion_caso_actual[['complejidad']],
                                                          Autoev_Control = informacion_caso_actual[['autoevaluacion']],
                                                          Evidencia_Aplicacion = informacion_caso_actual[['evidencia']],
                                                          ID_Riesgo_Subproceso = informacion_caso_actual[['id_riesgo_subproceso']],
                                                          Mitigacion_Ocurrencia = informacion_caso_actual[['mit_ocurrencia']],
                                                          Mitigacion_Impacto = informacion_caso_actual[['mit_impacto']],
                                                          Iteracion = as.numeric(ultimo_caso$Iteracion) + 1,
                                                          Responsable_control = informacion_caso_actual[["responsable_control"]],
                                                          RelacionadoCon = informacion_caso_actual[["relacionado_con"]]
                                                          # TipoAgente = paste(input$agente_generador_list_gest, collapse = ','))
                     )
                     
                     # sqlSave(conexion, tabla_casos_pendientes, tablename = "Casos1", append = TRUE, rownames = FALSE)
                     
                     dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')
                     
                     lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
                     
                     correo1 = lista_correos$correo1
                     correo2 = lista_correos$correo2
                     correo_director = lista_correos$director
                     
                     if (input$aprobacion_gestor == "Sí") {
                       
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("Aprobación asociar control ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la aprobación del control ", tabla_casos_pendientes$ID_Control, " asociado al riesgo ", tabla_casos_pendientes$ID_Riesgo_Subproceso,
                       #     " por parte de ", persona(), ".\n\n",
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
                     else {
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("No aprobación asociar control ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la denegación de las aprobaciones de la asociación del control ", tabla_casos_pendientes$ID_Control, " asociado al riesgo ", tabla_casos_pendientes$ID_Riesgo_Subproceso,
                       #     " por parte de ", persona(), "\n",
                       #     "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
                       #     " atributos y volver a aprobarlo o emitir sus observaciones al correo",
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

# Crear ero  --------------------------------------------------------------

                     
                   } else if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CE") {
                     ultimo_caso <- eros_pendientes() %>%
                       filter(ID_Caso == input$gestor_id_caso) %>%
                       filter(Iteracion == max(as.numeric(Iteracion))) %>%
                       distinct(ID_Caso, .keep_all = TRUE)
                     
                     risk_class_ = riesgos_colte %>%
                       filter(riesgos_colte$ID_Riesgo_Subproceso == input$cambiar_riesgo_casos)
                     
                     RON1 = risk_class_$N1
                     RON2 = risk_class_$N2
                     RON3 = risk_class_$N3
                     
                     informacion_ero = fn_informacion_ero(input$gestor_id_caso, eros_pendientes())
                     
                     ID_subproceso = fn_id_sub(organigrama, input$cambiar_Subproceso_gestor)
                     
                     Fecha_inicio = input$cambiar_fecha_inicio
                     Fecha_finalizacion = input$cambiar_fecha_finalizacion
                     Fecha_descubrimiento = input$cambiar_fecha_descubrimiento
                    
                     
                     if (director_val() != 0) {    #Cuando el director Asigna
                       tabla_casos <- data.frame(ID_Caso =input$gestor_id_caso,
                                                 Tipo = input$cambiar_tipo_ero,
                                                 FechaI = Fecha_inicio ,
                                                 FechaF = Fecha_finalizacion ,
                                                 FechaD = Fecha_descubrimiento ,
                                                 RON1 = RON1,
                                                 RON2 = RON2,
                                                 RON3 = RON3,
                                                 Linea1 = input$cambiar_linea1_ero,
                                                 Linea2 = input$cambiar_linea2_ero,
                                                 Proceso = ID_subproceso,
                                                 Descripcion_Ero = input$cambiar_ero_descripcion,
                                                 Producto = input$cambiar_producto_ero,
                                                 Iteracion = as.numeric(ultimo_caso$Iteracion) + 1,
                                                 Departamento = input$cambiar_departamento_ero_gest,
                                                 Municipio = input$cambiar_municipio_ero_gest,
                                                 Prioridad = input$cambiar_prioridad_ero,
                                                 Area = input$cambiar_ero_area,
                                                 Canal = input$cambiar_ero_canal, 
                                                 Riesgo = input$cambiar_riesgo_casos,
                                                 GestorCaso = input$gestor_cambiar_responsable,
                                                 Usuario = persona(),
                                                 Estado = "Asignado",
                                                 FechaReportado = Sys.time() )
                       
                       seguimiento_ero <- data.frame(ID_Caso = str_extract(input$gestor_id_caso, "(?<=-)[0-9]+(?=-)"),
                                                     FechaReportado = Sys.time() ,
                                                     Estado = 'Asignado',
                                                     Seguimiento = paste0("El sistema asigno como gestor del caso a ", str_to_title(input$gestor_cambiar_responsable)),
                                                     Notificado = NA,
                                                     Usuario = str_to_title(persona()),
                                                     Tipo_info = "Asignación de Gestor",
                                                     Motivo_cierre = NA
                                                     )
                       
                       correo_director <- organigramaSARO %>% 
                         filter(DIRECTOR == 1) %>% 
                         pull(CORREO) %>% 
                         trimws()
                       
                       correo_delegado <- organigramaSARO %>% 
                         mutate(NOMBRE = toupper(NOMBRE)) %>% 
                         filter(NOMBRE == toupper(input$gestor_cambiar_responsable)) %>% 
                         pull(CORREO) %>% 
                         trimws()
                       
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #    to(correo_delegado) %>%
                       #    cc(correo_director) %>%
                       #   subject("Asignación Evento ERO") %>%
                       #   text(paste0("Buen día.\n\n",
                       #   "El evento ",input$gestor_id_caso ," con la siguiente descripción se te ha sido asignado por parte del/la coordinador/a ", persona(), ":\n",
                       #   input$cambiar_ero_descripcion, "\n\n",
                       #  "Cordialmente,\nRCP Pronus"))
                       # 
                       # smtp <- emayili::server(
                       #   host = "pro.turbo-smtp.com",
                       #   port = 465,
                       #   username = "norman.ocampo@clusteritc.co",
                       #   password = "Ncmgms0574**"
                       # )
                       # smtp(email, verbose = F)
                     }
                     else {
                       # Si no es el director pero aprueba el caso finaliza
                       if(input$aprobacion_gestor == "Sí") {
                         tabla_casos <- data.frame(ID_Caso =input$gestor_id_caso,
                                                   Tipo = input$cambiar_tipo_ero,
                                                   FechaI = Fecha_inicio ,
                                                   FechaF = Fecha_finalizacion ,
                                                   FechaD = Fecha_descubrimiento ,
                                                   RON1 = RON1,
                                                   RON2 = RON2,
                                                   RON3 = RON3,
                                                   Linea1 = input$cambiar_linea1_ero,
                                                   Linea2 = input$cambiar_linea2_ero,
                                                   Proceso = ID_subproceso,
                                                   Descripcion_Ero = input$cambiar_ero_descripcion,
                                                   Producto = input$cambiar_producto_ero,
                                                   Iteracion = as.numeric(ultimo_caso$Iteracion) + 1,
                                                   Departamento = input$cambiar_departamento_ero_gest,
                                                   Municipio = input$cambiar_municipio_ero_gest,
                                                   Prioridad = input$cambiar_prioridad_ero,
                                                   Area = input$cambiar_ero_area,
                                                   Canal = input$cambiar_ero_canal, 
                                                   Riesgo = input$cambiar_riesgo_casos,
                                                   GestorCaso = persona(),
                                                   Usuario = persona(),
                                                   Estado = "Finalizado",
                                                   FechaReportado = Sys.time() )
                         
                         seguimiento_ero <- data.frame(ID_Caso = str_extract(input$gestor_id_caso, "(?<=-)[0-9]+(?=-)"),
                                                       FechaReportado = Sys.time() ,
                                                       Estado = 'Finalizado',
                                                       Seguimiento = paste0("Caso finalizado por el gestor ", str_to_title(persona())),
                                                       Notificado = NA,
                                                       Usuario = str_to_title(persona()),
                                                       Tipo_info = "Finalización",
                                                       Motivo_cierre = NA
                         )
                         
                         correo_director <- organigramaSARO %>% 
                           filter(DIRECTOR == 1) %>% 
                           pull(CORREO) %>% 
                           trimws()
                         
                         correo_delegado <- organigramaSARO %>% 
                           mutate(NOMBRE = toupper(NOMBRE)) %>% 
                           filter(NOMBRE == toupper(persona())) %>% 
                           pull(CORREO) %>% 
                           trimws()
                         
                         # email <- envelope() %>%
                         #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                         #   #to("nikolas.santacruz@pronus.co") %>%
                         #   to(correo_director) %>%
                         #   cc(correo_delegado) %>%
                         #   subject("Finalización Evento ERO") %>%
                         #   text(paste0("Buen día.\n\n",
                         # "El evento ",input$gestor_id_caso," a finalizado la gestión y esta listo para cerrar. Este evento fue gestionado por ",persona() ,"\n\n",
                         # "Cordialmente,\nRCP Pronus"))
                         # 
                         # smtp <- emayili::server(
                         #   host = "pro.turbo-smtp.com",
                         #   port = 465,
                         #   username = "norman.ocampo@clusteritc.co",
                         #   password = "Ncmgms0574**"
                         # )
                         # smtp(email, verbose = F)
                       }
                       else {
                         # Si no es el director y no aprueba el caso se reasigna
                         tabla_casos <- data.frame(ID_Caso =input$gestor_id_caso,
                                                   Tipo = input$cambiar_tipo_ero,
                                                   FechaI = Fecha_inicio ,
                                                   FechaF = Fecha_finalizacion ,
                                                   FechaD = Fecha_descubrimiento ,
                                                   RON1 = RON1,
                                                   RON2 = RON2,
                                                   RON3 = RON3,
                                                   Linea1 = input$cambiar_linea1_ero,
                                                   Linea2 = input$cambiar_linea2_ero,
                                                   Proceso = ID_subproceso,
                                                   Descripcion_Ero = input$cambiar_ero_descripcion,
                                                   Producto = input$cambiar_producto_ero,
                                                   Iteracion = as.numeric(ultimo_caso$Iteracion) + 1,
                                                   Departamento = input$cambiar_departamento_ero_gest,
                                                   Municipio = input$cambiar_municipio_ero_gest,
                                                   Prioridad = input$cambiar_prioridad_ero,
                                                   Area = input$cambiar_ero_area,
                                                   Canal = input$cambiar_ero_canal, 
                                                   Riesgo = input$cambiar_riesgo_casos,
                                                   GestorCaso = input$gestor_cambiar_responsable,
                                                   Usuario = persona(),
                                                   Estado = "Reasignado",
                                                   FechaReportado = Sys.time() )
                         
                         
                         seguimiento_ero <- data.frame(ID_Caso = str_extract(input$gestor_id_caso, "(?<=-)[0-9]+(?=-)"),
                                                       FechaReportado = Sys.time() ,
                                                       Estado = 'Reasignado',
                                                       Seguimiento = paste0("El caso a sido reasignado al gestor ", str_to_title(input$gestor_cambiar_responsable)),
                                                       Notificado = NA,
                                                       Usuario = str_to_title(persona()),
                                                       Tipo_info = "Reasignado",
                                                       Motivo_cierre = NA
                         )
                         
                         correo_director <- organigramaSARO %>% 
                           filter(DIRECTOR == 1) %>% 
                           pull(CORREO) %>% 
                           trimws()
                         
                         correo_delegado <- organigramaSARO %>% 
                           mutate(NOMBRE = toupper(NOMBRE)) %>% 
                           filter(NOMBRE == toupper(input$gestor_cambiar_responsable)) %>% 
                           pull(CORREO) %>% 
                           trimws()
                         
                         # email <- envelope() %>%
                         #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                         #   #to("nikolas.santacruz@pronus.co") %>%
                         #   to(correo_delegado) %>%
                         #   cc(correo_director) %>%
                         #   subject("No Aprobación Evento ERO") %>%
                         #   text(paste0("Buen día.\n\n",
                         # "El evento ",input$gestor_id_caso ," con descripción:\n",
                         # input$cambiar_ero_descripcion, "\n",
                         # "no fue aprobado y fue reasignado a ",input$gestor_cambiar_responsable ," Por favor verificar evento y seguir con su gestión.\n\n",
                         # "Cordialmente,\nRCP Pronus"))
                         # 
                         # smtp <- emayili::server(
                         #   host = "pro.turbo-smtp.com",
                         #   port = 465,
                         #   username = "norman.ocampo@clusteritc.co",
                         #   password = "Ncmgms0574**"
                         # )
                         # smtp(email, verbose = F)
                       }
                     }

                     
                     # sqlSave(conexion, tabla_casos, tablename = "CasosEros", append = TRUE, rownames = FALSE)
                     
                     dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos, append = TRUE, encoding = 'latin1')
                     dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')

# Subir Control ---------------------------------------------------------

                     
                   } else {
                     
                     informacion_caso_actual = fn_informacion_caso(input$gestor_id_caso, casos_pendientes())
                     
                     tabla_casos_pendientes <- data.frame(ID_Caso = input$gestor_id_caso,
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
                                                          ID_Control = informacion_caso_actual[['id_control']],
                                                          Controln = input$cambiar_nombre_control,
                                                          Detalle_Control =  input$cambiar_descripcion_control,
                                                          Clase_Control = input$cambiar_colte_clase_control, 
                                                          Tipo_Control = input$cambiar_colte_tipo_control,
                                                          Doc_Control = input$cambiar_colte_documentacion_control,
                                                          Resp_Control = input$cambiar_colte_responsable_control,
                                                          Complejidad_Control = input$cambiar_colte_complejidad_control,
                                                          Autoev_Control = input$cambiar_colte_autoevaluacion,
                                                          Evidencia_Aplicacion = input$cambiar_colte_evidencia_control,
                                                          ID_Riesgo_Subproceso = informacion_caso_actual[['id_riesgo_subproceso']],
                                                          Mitigacion_Ocurrencia = input$cambiar_control_mitigacion_ocurrencia,
                                                          Mitigacion_Impacto = input$cambiar_control_mitigacion_impacto,
                                                          Iteracion = as.numeric(ultimo_caso$Iteracion + 1),
                                                          Responsable_control = input$cambiar_responsable_control)
                     
                     # sqlSave(conexion, tabla_casos_pendientes, tablename = "Casos1", append = TRUE, rownames = FALSE)
                     
                     dbWriteTable(con_pronus_dg, 'Casos1', tabla_casos_pendientes, append = TRUE, encoding = 'latin1')

                     # Sincronizar Gestor.Nombre con el nuevo Responsable_control (Lider)
                     nuevo_lider <- organigramaCOLTE %>%
                       filter(APROBADOR == 1) %>%
                       filter(CARGO == input$cambiar_responsable_control) %>%
                       pull(NOMBRE)

                     if (length(nuevo_lider) > 0) {
                       query_sync_gestor <- paste0(
                         "UPDATE Gestor SET Nombre = '", nuevo_lider[1], "' ",
                         "WHERE ID_Caso = '", input$gestor_id_caso, "' AND Responsable = 'Lider'"
                       )
                       dbExecute(con_pronus_dg, query_sync_gestor)
                     }
                     
                     lista_correos <- fn_correos(tabla_casos_pendientes$ID_Caso)
                     
                     correo1 = lista_correos$correo1
                     correo2 = lista_correos$correo2
                     correo_director = lista_correos$director
                     
                     if (input$aprobacion_gestor == "Sí") {
                       
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("Aprobación control ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la aprobación del control ", tabla_casos_pendientes$ID_Control, " por parte de ", persona(), "\n",
                       #     " la descripción del control es el siguiente:\n", tabla_casos_pendientes$Detalle_Control, "\n",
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
                     else {
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("No aprobación del control ", tabla_casos_pendientes$ID_Caso)) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma la denegación de las aprobaciones del control ", tabla_casos_pendientes$ID_Control, " por parte de ", persona(), "\n",
                       #     "Por favor remítase al módulo de “Gestión de Riesgo Operativo” en RCP Pronus, para revisar sus",
                       #     " atributos y volver a aprobarlo o emitir sus observaciones al correo",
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
                   }
                   if (input$aprobacion_gestor == "Sí") {
                     nueva_iteracion <- as.numeric(ultimo_caso$Iteracion) + 1
                     
                     if (director_val() != 0) {
                       if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CE") {
                         query <- paste(
                           "UPDATE Gestor
                       SET Nombre = '", input$gestor_cambiar_responsable, "',
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Responsable = '", 'Delegado', "' AND ID_CASO = '", input$gestor_id_caso, "'",
                           sep = ""
                         )
                         
                         dbExecute(con_pronus_dg, query)
                       }
                       else {
                         query <- paste(
                           "UPDATE Gestor
                       SET Aprobacion = 1,
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Nombre = '", 'Coordinador Riesgo Operacional',  "' AND ID_Caso = '", input$gestor_id_caso, "'",
                           sep = ""
                         )
                         query2 <- paste(
                           "UPDATE Gestor
                       SET Aprobacion = 1,
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Nombre = '", persona(),  "' AND ID_Caso = '", input$gestor_id_caso, "'",
                           sep = ""
                         )
                         
                         dbExecute(con_pronus_dg, query)
                         
                         dbExecute(con_pronus_dg, query2)
                         print("---")

                         # Logging: Aprobación de caso
                         tryCatch({
                           caso_tipo <- substr(input$gestor_id_caso, 1, 2)
                           caso_nombre <- switch(caso_tipo,
                             "CR" = "Riesgo",
                             "AC" = "Control",
                             "CC" = "Control",
                             "CE" = "Evento",
                             "MR" = "Riesgo",
                             "MC" = "Control",
                             "Riesgo")  # Default
                           id_ref <- gsub("^(CR-|AC-|CC-|CE-|MR-|MC-|MRS-)", "", input$gestor_id_caso)

                           log_action(
                             conn = con_pronus_dg,
                             caso = caso_nombre,
                             id_referencia = id_ref,
                             accion = "aprobación",
                             detalle_accion = paste0("Aprobación del caso ", input$gestor_id_caso, " por director"),
                             usuario = auth_output()$correo,
                             usuario_nombre = persona()
                           )
                         }, error = function(e) {
                           warning(paste("Error al registrar log de aprobación:", e$message))
                         })
                       }
                     }
                     else {
                       query <- paste(
                         "UPDATE Gestor
                       SET Aprobacion = 1,
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Nombre = '", persona(),  "' AND ID_Caso = '", input$gestor_id_caso, "'",
                         sep = ""
                       )
                       
                       dbExecute(con_pronus_dg, query)

                       # Logging: Aprobación de caso
                       tryCatch({
                         caso_tipo <- substr(input$gestor_id_caso, 1, 2)
                         caso_nombre <- switch(caso_tipo,
                           "CR" = "Riesgo",
                           "AC" = "Control",
                           "CC" = "Control",
                           "CE" = "Evento",
                           "MR" = "Riesgo",
                           "MC" = "Control",
                           "Riesgo")  # Default
                         id_ref <- gsub("^(CR-|AC-|CC-|CE-|MR-|MC-|MRS-)", "", input$gestor_id_caso)

                         log_action(
                           conn = con_pronus_dg,
                           caso = caso_nombre,
                           id_referencia = id_ref,
                           accion = "aprobación",
                           detalle_accion = paste0("Aprobación del caso ", input$gestor_id_caso),
                           usuario = auth_output()$correo,
                           usuario_nombre = persona()
                         )
                       }, error = function(e) {
                         warning(paste("Error al registrar log de aprobación:", e$message))
                       })
                     }

                   } else {
                     nueva_iteracion <- as.numeric(ultimo_caso$Iteracion) + 1
                     query <- paste(
                       "UPDATE Gestor SET Aprobacion = 0, 
       Iteracion = '", nueva_iteracion,"'
   WHERE ID_Caso = '", input$gestor_id_caso, "'",
                       sep = ""
                     )
                     
                     dbExecute(con_pronus_dg, query)

                     # Logging: Rechazo de caso
                     tryCatch({
                       caso_tipo <- substr(input$gestor_id_caso, 1, 2)
                       caso_nombre <- switch(caso_tipo,
                         "CR" = "Riesgo",
                         "AC" = "Control",
                         "CC" = "Control",
                         "CE" = "Evento",
                         "MR" = "Riesgo",
                         "MC" = "Control",
                         "Riesgo")  # Default
                       id_ref <- gsub("^(CR-|AC-|CC-|CE-|MR-|MC-|MRS-)", "", input$gestor_id_caso)

                       log_action(
                         conn = con_pronus_dg,
                         caso = caso_nombre,
                         id_referencia = id_ref,
                         accion = "aprobación",
                         detalle_accion = paste0("Rechazo del caso ", input$gestor_id_caso, " - No aprobado"),
                         usuario = auth_output()$correo,
                         usuario_nombre = persona()
                       )
                     }, error = function(e) {
                       warning(paste("Error al registrar log de rechazo:", e$message))
                     })

                     if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CE" & director_val() == 0) {
                       query2 <- paste(
                         "UPDATE Gestor
                       SET Nombre = '", input$gestor_cambiar_responsable, "',
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Responsable = '", 'Delegado', "' AND ID_CASO = '", input$gestor_id_caso, "'",
                         sep = ""
                       )
                       
                       dbExecute(con_pronus_dg, query2)
                     }
                   }
                   
                   selecciones = c(casos_por_persona_seleccionar(casos_activos(), persona()), '-')
                   updateSelectInput(session, 'gestor_id_caso', choices = unique(selecciones), selected = '-')
                   
                   tabla_gestor <- dbReadTable(con_pronus_dg, "Gestor")
                   
                   tabla_gestor <- tabla_gestor %>% 
                     filter(ID_Caso == input$gestor_id_caso)
                   
                   if (all(tabla_gestor$Aprobacion == 1)){

# Subir Gestion Totalmente aprobada ---------------------------------------

                     
                     selecciones = c(casos_por_persona_seleccionar(casos_activos(), persona()), '-')
                     updateSelectInput(session, 'gestor_id_caso', choices = unique(selecciones), selected = '-')

# Subir Riesgos -----------------------------------------------------------

                     
                     if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CR"){
                       
                       data_registro <- dbReadTable(con_pronus_dg, "Casos1")
                       
                       data_nuevo_registro <- data_registro %>%
                         filter(ID_Caso == input$gestor_id_caso) %>%
                         filter(Iteracion == max(Iteracion)) %>%
                         distinct(ID_Caso, .keep_all = TRUE) %>%
                         mutate(ID_Riesgo = gsub("R", "", ID_Riesgo))
                       
                       
                       
                       generador_values <- unlist(strsplit(data_nuevo_registro$Generador, ","))
                       #tipo_agente_values <- unlist(strsplit(data_nuevo_registro$TipoAgente, ","))
                       
                       total_selectors <- length(generador_values)
                       
                       if (total_selectors != 0) {
                         listas <- sapply(1:total_selectors, function(i) {
                           input[[paste0("agente_generador_list_gestor", i)]]
                         })
                         
                         textos <- sapply(1:total_selectors, function(i) {
                           input[[paste0("agente_generador_gestor", i)]]
                         })
                         
                         BaseAgentes <- data.frame(
                           AgenteGeneradorLista = listas,
                           AgenteGeneradorDesc = textos,
                           stringsAsFactors = FALSE
                         ) %>%
                           filter(AgenteGeneradorLista != '' & AgenteGeneradorDesc != '')  # Filtra filas vacías
                         print(paste(BaseAgentes$AgenteGeneradorLista, collapse = ','))
                         print(length(paste(BaseAgentes$AgenteGeneradorLista, collapse = ',')))
                         print(paste(BaseAgentes$AgenteGeneradorDesc, collapse = ','))
                         print(added_selectors_count())
                         
                         Generador = paste(BaseAgentes$AgenteGeneradorDesc, collapse = ',')
                         TipoAgente = paste(BaseAgentes$AgenteGeneradorLista, collapse = ',')
                       }
                       else {
                         Generador = ""
                         TipoAgente = ""
                       }
                       
                       informacion_proceso_colte_actual = fn_informacion_proceso_colte(organigrama, data_nuevo_registro$Subproceso)
          
                       es_responsable = casos_activos() %>% 
                         filter(ID_Caso == input$gestor_id_caso) %>% 
                         pull(Responsable)
                       
                       if (!("Editor" %in% es_responsable)) {
                         nuevo_riesgo <- data.frame(ID_Riesgo_Subproceso = substr(data_nuevo_registro$ID_Caso, 4, nchar(data_nuevo_registro$ID_Caso)),
                                                    ID_Riesgo = as.numeric(data_nuevo_registro$ID_Riesgo),
                                                    Materializado = data_nuevo_registro$Materializado,
                                                    ID_Macroproceso = informacion_proceso_colte_actual[[5]][1],
                                                    Macroproceso = informacion_proceso_colte_actual[[6]][1],
                                                    ID_Proceso = informacion_proceso_colte_actual[[7]][1],
                                                    Detalle_Proceso = informacion_proceso_colte_actual[[8]][1],
                                                    ID_Subproceso = informacion_proceso_colte_actual[[4]][1],
                                                    Subproceso = data_nuevo_registro$Subproceso,
                                                    Detalle = data_nuevo_registro$Detalle,
                                                    N1 = data_nuevo_registro$N1,
                                                    N2 = data_nuevo_registro$N2,
                                                    N3 = data_nuevo_registro$N3,
                                                    Tipo_Impacto = data_nuevo_registro$Tipo_Impacto,
                                                    Generador = paste(as.character(BaseAgentes$AgenteGeneradorLista), BaseAgentes$AgenteGeneradorDesc, sep = ' : ', collapse = ',')[1],
                                                    Prob_Ocurrencia = data_nuevo_registro$Prob_Ocurrencia,
                                                    Impacto = data_nuevo_registro$Impacto,
                                                    Riesgo_Inherente = data_nuevo_registro$Riesgo_Inherente,
                                                    Severidad = data_nuevo_registro$Severidad,
                                                    Tratamiento = data_nuevo_registro$Tratamiento,
                                                    RelacionadoCon = data_nuevo_registro$RelacionadoCon, 
                                                    Responsable_riesgo = data_nuevo_registro$Responsable,
                                                    fecha_creacion = as.POSIXct(Sys.time() , format = "%Y-%m-%d %H:%M:%S"),
                                                    fecha_modificacion = as.POSIXct(NA)
                         )
                         
                         ## Correo --------------------------------------------------------------
                         
                         
                         lista_correos <- fn_correos(input$gestor_id_caso)
                         
                         correo1 = lista_correos$correo1
                         correo2 = lista_correos$correo2
                         correo_director = lista_correos$director
                         
                         # email <- envelope() %>%
                         #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                         #   #to("nikolas.santacruz@pronus.co") %>%
                         #   to(correo1, correo2, correo_director) %>%
                         #   subject(paste0("Riesgo ", nuevo_riesgo$ID_Riesgo, " Finalizado")) %>%
                         #   text(paste0(
                         #     "Buen día.\n\n",
                         #     "Se confirma que el riesgo ", nuevo_riesgo$ID_Riesgo_Subproceso,
                         #     " con la siguiente descripción:\n", nuevo_riesgo$Detalle, "\n",
                         #     "A finalizado su gestión correctamente.\n\n",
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
                       else {
                         #data_registro <- dbReadTable(con_pronus_dg, "Casos1")

                         fecha_crea_fila <- data_registro %>%
                           filter(ID_Caso == input$gestor_id_caso) %>%
                           filter(!(is.na(fecha_creacion))) %>%
                           filter(Iteracion == max(Iteracion)) %>%
                           distinct(ID_Caso, .keep_all = TRUE)

                         print("VERIFICACIÓN")
                         print(nrow(fecha_crea_fila))
                         
                         if (nrow(fecha_crea_fila) == 0) {
                           fecha_crea = as.POSIXct(NA)
                         }
                         else {
                           fecha_crea = fecha_crea_fila %>% pull(fecha_creacion)
                         }
                         print(fecha_crea)
                         
                         nuevo_riesgo <- data.frame(ID_Riesgo_Subproceso = substr(data_nuevo_registro$ID_Caso, 4, nchar(data_nuevo_registro$ID_Caso)),
                                                    ID_Riesgo = as.numeric(data_nuevo_registro$ID_Riesgo),
                                                    Materializado = data_nuevo_registro$Materializado,
                                                    ID_Macroproceso = informacion_proceso_colte_actual[[5]][1],
                                                    Macroproceso = informacion_proceso_colte_actual[[6]][1],
                                                    ID_Proceso = informacion_proceso_colte_actual[[7]][1],
                                                    Detalle_Proceso = informacion_proceso_colte_actual[[8]][1],
                                                    ID_Subproceso = informacion_proceso_colte_actual[[4]][1],
                                                    Subproceso = data_nuevo_registro$Subproceso,
                                                    Detalle = data_nuevo_registro$Detalle,
                                                    N1 = data_nuevo_registro$N1,
                                                    N2 = data_nuevo_registro$N2,
                                                    N3 = data_nuevo_registro$N3,
                                                    Tipo_Impacto = data_nuevo_registro$Tipo_Impacto,
                                                    Generador = paste(as.character(BaseAgentes$AgenteGeneradorLista), BaseAgentes$AgenteGeneradorDesc, sep = ' : ', collapse = ',')[1],
                                                    Prob_Ocurrencia = data_nuevo_registro$Prob_Ocurrencia,
                                                    Impacto = data_nuevo_registro$Impacto,
                                                    Riesgo_Inherente = data_nuevo_registro$Riesgo_Inherente,
                                                    Severidad = data_nuevo_registro$Severidad,
                                                    Tratamiento = data_nuevo_registro$Tratamiento,
                                                    RelacionadoCon = data_nuevo_registro$RelacionadoCon, 
                                                    Responsable_riesgo = data_nuevo_registro$Responsable,
                                                    fecha_creacion = as.POSIXct(fecha_crea),
                                                    fecha_modificacion = as.POSIXct(Sys.time() , format = "%Y-%m-%d %H:%M:%S")
                         )
                       }
                         
                        print(str(nuevo_riesgo))
                         
                        dbWriteTable(con_pronus_dg, 'Riesgos1', nuevo_riesgo, append = TRUE, encoding = 'latin1')

# Subir Asociar Control ---------------------------------------------------

                       
                     } else if(substr(input$gestor_id_caso, start = 1, stop = 2) == "AC") {
                       
                       data_nuevo_registro <- dbReadTable(con_pronus_dg, "Casos1")

                       data_nuevo_registro <- data_nuevo_registro %>%
                         filter(ID_Caso == input$gestor_id_caso) %>%
                         filter(Iteracion == max(Iteracion)) %>%
                         distinct(ID_Caso, .keep_all = TRUE)

                       numero_c <- str_extract(input$gestor_id_caso, "(?<=C)\\d+")
                       #numero_c <- str_extract('AC-C118-R607-PR-M13-P4-01', "(?<=C)\\d+")
                       
                       control_consolidado_fecha <- controles_colte_poll() %>%
                         filter(ID_Control == numero_c) %>%
                         slice(1) %>%
                         pull(fecha_creacion)
                       
                       print("--")
                       print(data_nuevo_registro$ID_Control)
                       fecha_mod <- format(with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S")
                       
                       nuevo_control <- data.frame(ID_Control = as.numeric(data_nuevo_registro$ID_Control),
                                                   Controln = data_nuevo_registro$Controln,
                                                   Detalle_Control = data_nuevo_registro$Detalle_Control,
                                                   Clase_Control = data_nuevo_registro$Clase_Control,
                                                   Tipo_Control = data_nuevo_registro$Tipo_Control,
                                                   Doc_Control = data_nuevo_registro$Doc_Control,
                                                   Resp_Control = data_nuevo_registro$Resp_Control,
                                                   Complejidad_Control = data_nuevo_registro$Complejidad_Control,
                                                   Autoev_Control = data_nuevo_registro$Autoev_Control,
                                                   Evidencia_Aplicacion = data_nuevo_registro$Evidencia_Aplicacion,
                                                   ID_Riesgo_Subproceso = data_nuevo_registro$ID_Riesgo_Subproceso,
                                                   Mitigacion_Ocurrencia = data_nuevo_registro$Mitigacion_Ocurrencia,
                                                   Mitigacion_Impacto = data_nuevo_registro$Mitigacion_Impacto,
                                                   Responsable_control = data_nuevo_registro$Responsable_control,
                                                   fecha_creacion = control_consolidado_fecha,
                                                   fecha_modificacion = fecha_mod
                                                   
                       )
                       # sqlSave(conexion, nuevo_control, tablename = "Controles1", append = TRUE, rownames = FALSE)
                       
                       id_riesgo_sub = data_nuevo_registro$ID_Riesgo_Subproceso
                       
                       query_update <- glue::glue_sql("
  UPDATE Riesgos1
      SET
        fecha_modificacion = {fecha_mod}
      WHERE
        ID_Riesgo_Subproceso = {id_riesgo_sub}
", .con = con_pronus_dg)
                       
                       DBI::dbExecute(con_pronus_dg, query_update)
                       
                       lista_correos <- fn_correos(input$gestor_id_caso)
                       
                       correo1 = lista_correos$correo1
                       correo2 = lista_correos$correo2
                       correo_director = lista_correos$director
                       
                       # email <- envelope() %>%
                       #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                       #   #to("nikolas.santacruz@pronus.co") %>%
                       #   to(correo1, correo2, correo_director) %>%
                       #   subject(paste0("Asociar Control ", nuevo_control$ID_Control, " Finalizado")) %>%
                       #   text(paste0(
                       #     "Buen día.\n\n",
                       #     "Se confirma que el control ", nuevo_control$ID_Control,
                       #     " con la siguiente descripción:\n", nuevo_control$Detalle_Control, "\n",
                       #     "fue asociado correctamente al riesgo ",nuevo_control$ID_Riesgo_Subproceso,".\n\n",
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
                       
                       dbWriteTable(con_pronus_dg, 'Controles1', nuevo_control, append = TRUE, encoding = 'latin1')

# Subir Control -----------------------------------------------------------

                       
                     } else if (substr(input$gestor_id_caso, start = 1, stop = 2) == "CC"){
                       
                       
                       data_registro <- dbReadTable(con_pronus_dg, "Casos1")

                       data_nuevo_registro <- data_registro %>%
                         filter(ID_Caso == input$gestor_id_caso) %>%
                         filter(Iteracion == max(Iteracion)) %>%
                         distinct(ID_Caso, .keep_all = TRUE)

                       es_responsable = casos_activos() %>% 
                         filter(ID_Caso == input$gestor_id_caso) %>% 
                         pull(Responsable)
                       
                       if (!("Editor" %in% es_responsable)) {
                         nuevo_control <- data.frame(ID_Control = as.numeric(str_remove(data_nuevo_registro$ID_Control, "C")),
                                                     Controln = data_nuevo_registro$Controln,
                                                     Detalle_Control = data_nuevo_registro$Detalle_Control,
                                                     Clase_Control = data_nuevo_registro$Clase_Control,
                                                     Tipo_Control = data_nuevo_registro$Tipo_Control,
                                                     Doc_Control = data_nuevo_registro$Doc_Control,
                                                     Resp_Control = data_nuevo_registro$Resp_Control,
                                                     Complejidad_Control = data_nuevo_registro$Complejidad_Control,
                                                     Autoev_Control = data_nuevo_registro$Autoev_Control,
                                                     Evidencia_Aplicacion = data_nuevo_registro$Evidencia_Aplicacion,
                                                     ID_Riesgo_Subproceso = data_nuevo_registro$ID_Riesgo_Subproceso,
                                                     Mitigacion_Ocurrencia = as.numeric(data_nuevo_registro$Mitigacion_Ocurrencia),
                                                     Mitigacion_Impacto = as.numeric(data_nuevo_registro$Mitigacion_Impacto),
                                                     Responsable_control = data_nuevo_registro$Responsable_control,
                                                     fecha_creacion = as.POSIXct(Sys.time() , format = "%Y-%m-%d %H:%M:%S"),
                                                     fecha_modificacion = as.POSIXct(NA)
                                                     
                         )
                         
                         
                         ## Correo --------------------------------------------------------------
                         
                         
                         lista_correos <- fn_correos(input$gestor_id_caso)
                         
                         correo1 = lista_correos$correo1
                         correo2 = lista_correos$correo2
                         correo_director = lista_correos$director
                         
                         # email <- envelope() %>%
                         #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                         #   #to("nikolas.santacruz@pronus.co") %>%
                         #   to(correo1, correo2, correo_director) %>%
                         #   subject(paste0("Control ", nuevo_control$ID_Control, " Finalizado")) %>%
                         #   text(paste0(
                         #     "Buen día.\n\n",
                         #     "Se confirma que el control ", nuevo_control$ID_Control,
                         #     " con la siguiente descripción:\n", nuevo_control$Detalle_Control, "\n",
                         #     "A finalizado su gestión correctamente.\n\n",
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
                       else {

                         fecha_crea_fila <- data_registro %>%
                           filter(ID_Caso == input$gestor_id_caso) %>%
                           filter(!(is.na(fecha_creacion))) %>%
                           filter(Iteracion == max(Iteracion)) %>%
                           distinct(ID_Caso, .keep_all = TRUE)

                         if (nrow(fecha_crea_fila) == 0) {
                           fecha_crea = as.POSIXct(NA)
                         }
                         else {
                           fecha_crea = fecha_crea_fila %>% pull(fecha_creacion)
                         }
                         print(fecha_crea)
                         
                         nuevo_control <- data.frame(ID_Control = as.numeric(str_remove(data_nuevo_registro$ID_Control, "C")),
                                                     Controln = data_nuevo_registro$Controln,
                                                     Detalle_Control = data_nuevo_registro$Detalle_Control,
                                                     Clase_Control = data_nuevo_registro$Clase_Control,
                                                     Tipo_Control = data_nuevo_registro$Tipo_Control,
                                                     Doc_Control = data_nuevo_registro$Doc_Control,
                                                     Resp_Control = data_nuevo_registro$Resp_Control,
                                                     Complejidad_Control = data_nuevo_registro$Complejidad_Control,
                                                     Autoev_Control = data_nuevo_registro$Autoev_Control,
                                                     Evidencia_Aplicacion = data_nuevo_registro$Evidencia_Aplicacion,
                                                     ID_Riesgo_Subproceso = data_nuevo_registro$ID_Riesgo_Subproceso,
                                                     Mitigacion_Ocurrencia = as.numeric(data_nuevo_registro$Mitigacion_Ocurrencia),
                                                     Mitigacion_Impacto = as.numeric(data_nuevo_registro$Mitigacion_Impacto),
                                                     Responsable_control = data_nuevo_registro$Responsable_control,
                                                     fecha_creacion = as.POSIXct(fecha_crea),
                                                     fecha_modificacion = as.POSIXct(Sys.time() , format = "%Y-%m-%d %H:%M:%S")
                                                     
                         )
                       }
                       print(str(nuevo_control))
                       
                       dbWriteTable(con_pronus_dg, 'Controles1', nuevo_control, append = TRUE, encoding = 'latin1')
                     }
                   }
                 }
                 shinyjs::enable("subir_gestion")
               }
    )}
  
  
  else {
    shinyjs::enable("subir_gestion")
    shinyalert(
    "Hay información Incompleta. Por Favor verifique los Campos Obligatorios. ",
    type='warning')}
  
  
})

# Cerrar Caso ERO ---------------------------------------------------------


# No hay necesidad de filtrar ya que el boton input$cerrar_caso ya muestra los casos filtrados  

observeEvent(input$cerrar_caso, ignoreInit = TRUE, {
  shinyjs::disable("cerrar_caso")
  
  data_nuevo_registro <- eros_pendientes() %>%
    filter(ID_Caso == input$gestor_id_caso) %>%
    filter(Iteracion == max(Iteracion)) %>%
    distinct(ID_Caso, .keep_all = TRUE)

  fecha_report <- eros_pendientes() %>%
    filter(ID_Caso == input$gestor_id_caso) %>%
    filter(Iteracion == min(Iteracion)) %>% 
    pull(FechaReportado)
  
  shinyalert(size = "s",
             if(input$aprobacion_gestor == 'Sí') {
               paste("Va a cerrar el caso ", input$gestor_id_caso, " gestionado por ", data_nuevo_registro$GestorCaso,", Aprobar?")
             }
             else {
               paste("El caso: ", input$gestor_id_caso, ", no sera aprobado y sera reasignado a: ", input$gestor_cambiar_responsable)
             }
             ,
             type='info',
             showCancelButton = TRUE,
             cancelButtonText = "Cancelar",
             confirmButtonText = "Envíar",
             confirmButtonCol = "#A21824",
             closeOnClickOutside = TRUE,
             callbackR = function(x) {
               if (x == TRUE) {
                 
                 risk_class_ = riesgos_colte %>%
                   filter(riesgos_colte$ID_Riesgo_Subproceso == data_nuevo_registro$Riesgo)
                 
                 RON1 = risk_class_$N1
                 RON2 = risk_class_$N2
                 RON3 = risk_class_$N3
                 
                 if(input$aprobacion_gestor == 'Sí') {
                   tabla_gestor <- casos_activos() %>%
                     filter(ID_Caso == input$gestor_id_caso)
                   
                   
                   contabilidad <- eros_pendientes() %>%
                     filter(ID_Caso == input$gestor_id_caso) %>%
                     filter(!is.na(TipoPerdida)) %>% 
                     arrange(Iteracion)
                  
                   
                   if (nrow(contabilidad) == 0) {
                     contabilidad <- eros_pendientes()[1, ] %>%
                       mutate(across(where(is.numeric), ~0),  # Rellena columnas numéricas con 0   ESTO ES CUANDO NO SE LLENA CONTABILIDAD
                              across(where(is.character), ~"-")) # Rellena columnas de texto con ""
                   }
                   if ("A" %in% contabilidad$TipoPerdida) {
                     tipo_perdida = "A"
                     Divisa_cont = "Pesos"
                   }
                   else {
                     tipo_perdida = "B"
                     Divisa_cont = NA
                   }
                   if ("Sí" %in% contabilidad$Recup) {
                     recuperacion = "Si"
                   }
                   else {
                     recuperacion = "No"
                   }
                   
                   qbruta_total <- sum(contabilidad$QBruta, na.rm = TRUE)
                   qseguros_total <- sum(contabilidad$QSeguros, na.rm = TRUE)
                   qotros_total <- sum(contabilidad$QOtros, na.rm = TRUE)
                   rtotal_total <- qseguros_total + qotros_total
                   pneta_total <- qbruta_total - rtotal_total
                   
                   
                   print(tipo_perdida)
                   proceso = organigrama %>% 
                     filter(ID_Subproceso == data_nuevo_registro$Proceso) %>%   # YA QUE LA COLUMNA PROCESO TIENE EL SUBPROCESO
                     pull(ID_Proceso)
                   
                   subproceso_nombre = organigrama %>% 
                     filter(ID_Subproceso == data_nuevo_registro$Proceso) %>%   # YA QUE LA COLUMNA PROCESO TIENE EL SUBPROCESO
                     pull(Subproceso)
                   
                   modificado = casos_activos() %>% 
                     filter(ID_Caso == input$gestor_id_caso) %>% 
                     pull(Modificado)
                   
                   registro_usuario <- eros_pendientes() %>%
                     filter(ID_Caso == input$gestor_id_caso) %>% 
                     filter(Iteracion == min(Iteracion)) %>% 
                     pull(Usuario)
                     
                   
                   convert_fecha <- function(x) {
                     if (is.character(x)) {
                       return(as.POSIXct(x, format = "%Y-%m-%d %H:%M", tz = "UTC"))
                     } else {
                       return(as.POSIXct(x, tz = "UTC"))
                     }
                   }
                   
                   # Armar el dataframe con tipos correctos
                   nuevo_ero <- data.frame(
                     ID_Ero = as.numeric(gsub("[^0-9]", "", data_nuevo_registro$ID_Caso)),  # bigint
                     Tipo = as.character(data_nuevo_registro$Tipo),
                     Nombre = as.character(data_nuevo_registro$GestorCaso),
                     FechaI = convert_fecha(data_nuevo_registro$FechaI),
                     FechaF = convert_fecha(data_nuevo_registro$FechaF),
                     FechaD = convert_fecha(data_nuevo_registro$FechaD),
                     RON1 = as.character(RON1),
                     RON2 = as.character(RON2),
                     RON3 = as.character(RON3),
                     Linea1 = as.character(data_nuevo_registro$Linea1),
                     Linea2 = as.character(data_nuevo_registro$Linea2),
                     Proceso = as.character(proceso),
                     Descripcion_Ero = as.character(data_nuevo_registro$Descripcion_Ero),
                     Producto = as.character(data_nuevo_registro$Producto),
                     TipoPerdida = as.character(tipo_perdida),
                     FechaRegistro = convert_fecha(ultimo_valor_valido(contabilidad$FechaRegistro)),
                     Divisa = as.character(Divisa_cont),
                     QBruta = as.numeric(qbruta_total),
                     FechaRecuperacion = convert_fecha(ultimo_valor_valido(contabilidad$FechaRecuperacion)),
                     QSeguros = as.numeric(qseguros_total),
                     QOtros = as.numeric(qotros_total),
                     Zona_geografica = as.character(data_nuevo_registro$Municipio),
                     Prioridad = as.character(data_nuevo_registro$Prioridad),
                     Area = as.character(data_nuevo_registro$Area),
                     Canal = as.character(data_nuevo_registro$Canal),
                     RTotal = as.numeric(rtotal_total),
                     Pneta = as.numeric(pneta_total),
                     Recup = as.character(recuperacion),
                     FechaReportado = as.POSIXct(fecha_report),
                     Estado = "Cerrado",
                     Codigo_riesgo = as.character(data_nuevo_registro$Riesgo),
                     detalle_riesgo = as.character(risk_class_$Detalle),
                     RelacionadoCon = as.character(risk_class_$RelacionadoCon),
                     tipo_impacto = as.character(risk_class_$Tipo_Impacto),
                     CuentaPUCperdida = as.character(paste(na.omit(contabilidad$CuentaPUCperdida), collapse = ", ")),
                     CuentaPUCotros = as.character(paste(na.omit(contabilidad$CuentaPUCotros), collapse = ", ")),
                     CuentaPUCseguros = as.character(paste(na.omit(contabilidad$CuentaPUCseguros), collapse = ", ")),
                     FechaRecuperacionOtros = convert_fecha(ultimo_valor_valido(contabilidad$FechaRecuperacionOtros)),
                     RegistradoPor = as.character(registro_usuario),
                     nombre_subproceso = as.character(subproceso_nombre)
                   )
                   
                   seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", data_nuevo_registro$ID_Caso),
                                                 FechaReportado = Sys.time() ,
                                                 Estado = 'Cerrado',
                                                 Seguimiento = paste0("Caso cerrado por ", str_to_title(persona())),
                                                 Notificado = NA,
                                                 Usuario = str_to_title(persona()),
                                                 Tipo_info = "Cierre",
                                                 Motivo_cierre = input$cerra_ero_tipo_cierre
                   )
          
                   print(str(nuevo_ero))
                   
                   
                   tabla_casos <- data.frame(ID_Caso = data_nuevo_registro$ID_Caso,
                                             Tipo = data_nuevo_registro$Tipo,
                                             FechaI  = data_nuevo_registro$FechaI,
                                             FechaF = data_nuevo_registro$FechaF,
                                             FechaD  = data_nuevo_registro$FechaD,
                                             RON1 = RON1,
                                             RON2 = RON2,
                                             RON3 = RON3,
                                             Linea1  = data_nuevo_registro$Linea1,
                                             Linea2  = data_nuevo_registro$Linea2,
                                             Proceso  = data_nuevo_registro$Proceso,
                                             Descripcion_Ero  = data_nuevo_registro$Descripcion_Ero,
                                             Producto  = data_nuevo_registro$Producto,
                                             Iteracion = as.numeric(data_nuevo_registro$Iteracion) + 1,
                                             Departamento = data_nuevo_registro$Departamento,
                                             Municipio = data_nuevo_registro$Municipio,
                                             Prioridad = data_nuevo_registro$Prioridad,
                                             Area = data_nuevo_registro$Area,
                                             Canal = data_nuevo_registro$Canal, 
                                             Riesgo = data_nuevo_registro$Riesgo,
                                             GestorCaso = input$gestor_cambiar_responsable,
                                             Usuario = persona(),
                                             Estado = 'Cerrado',
                                             FechaReportado = Sys.time() )
                   
                   dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos, append = TRUE, encoding = 'latin1')
                   Sys.sleep(1)
                   dbWriteTable(con_pronus_dg, 'EROS', nuevo_ero, append = TRUE, encoding = 'latin1')
                   dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')
                   
                   query <- paste(
                     "DELETE FROM Gestor
                     WHERE ID_Caso = '", input$gestor_id_caso, "'",
                     sep = ""
                   )

                   dbExecute(con_pronus_dg, query)
                   
                   
                   correo_director <- organigramaSARO %>% 
                     filter(DIRECTOR == 1) %>% 
                     pull(CORREO) %>% 
                     trimws()
                   
                   # email <- envelope() %>%
                   #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                   #   #to("nikolas.santacruz@pronus.co") %>%
                   #   to(correo_director) %>%
                   #   subject("Evento ERO cerrado") %>%
                   #   text(paste0("Buen día.\n\n",
                   #               "El evento ",tabla_casos$ID_Caso," a sido cerrado con exito y fue guardado en la matriz con el codigo ",nuevo_ero$ID_Ero ,"\n\n",
                   #               "Cordialmente,\nRCP Pronus"))
                   # 
                   # smtp <- emayili::server(
                   #   host = "pro.turbo-smtp.com",
                   #   port = 465,
                   #   username = "norman.ocampo@clusteritc.co",
                   #   password = "Ncmgms0574**"
                   # )
                   # smtp(email, verbose = F)
                 }
              else {
                
                tabla_casos <- data.frame(ID_Caso = data_nuevo_registro$ID_Caso,
                                          Tipo = data_nuevo_registro$Tipo,
                                          FechaI  = data_nuevo_registro$FechaI,
                                          FechaF = data_nuevo_registro$FechaF,
                                          FechaD  = data_nuevo_registro$FechaD,
                                          RON1 = RON1,
                                          RON2 = RON2,
                                          RON3 = RON3,
                                          Linea1  = data_nuevo_registro$Linea1,
                                          Linea2  = data_nuevo_registro$Linea2,
                                          Proceso  = data_nuevo_registro$Proceso,
                                          Descripcion_Ero  = data_nuevo_registro$Descripcion_Ero,
                                          Producto  = data_nuevo_registro$Producto,
                                          Iteracion = as.numeric(data_nuevo_registro$Iteracion) + 1,
                                          Departamento = data_nuevo_registro$Departamento,
                                          Municipio = data_nuevo_registro$Municipio,
                                          Prioridad = data_nuevo_registro$Prioridad,
                                          Area = data_nuevo_registro$Area,
                                          Canal = data_nuevo_registro$Canal, 
                                          Riesgo = data_nuevo_registro$Riesgo,
                                          GestorCaso = input$gestor_cambiar_responsable,
                                          Usuario = persona(),
                                          Estado = "Reasignado",
                                          FechaReportado = Sys.time() )
                
                seguimiento_ero <- data.frame(ID_Caso = gsub("[^0-9]", "", data_nuevo_registro$ID_Caso),
                                              FechaReportado = Sys.time() ,
                                              Estado = 'En estudio',
                                              Seguimiento = paste0("El caso a sido reasignado al gestor ", str_to_title(input$gestor_cambiar_responsable)),
                                              Notificado = NA,
                                              Usuario = str_to_title(persona()),
                                              Tipo_info = "Reasignado",
                                              Motivo_cierre = NA
                )
                
                dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos, append = TRUE, encoding = 'latin1')
                dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE, encoding = 'latin1')
                
                
                tabla_gestor <- casos_activos() %>%
                  filter(ID_Caso == input$gestor_id_caso & Iteracion == max(Iteracion))
                
                nueva_iteracion <- as.numeric(tabla_gestor$Iteracion) + 1
                query <- paste(
                  "UPDATE Gestor SET Aprobacion = 0, 
       Iteracion = '", nueva_iteracion,"'
   WHERE ID_Caso = '", input$gestor_id_caso, "'",
                  sep = ""
                )
                
                dbExecute(con_pronus_dg, query)

                # Logging: Rechazo de caso en cierre de ERO
                tryCatch({
                  log_action(
                    conn = con_pronus_dg,
                    caso = "Evento",
                    id_referencia = gsub("^CE-", "", input$gestor_id_caso),
                    accion = "aprobación",
                    detalle_accion = paste0("Rechazo del evento ", input$gestor_id_caso, " - Reasignado a ", input$gestor_cambiar_responsable),
                    usuario = auth_output()$correo,
                    usuario_nombre = persona()
                  )
                }, error = function(e) {
                  warning(paste("Error al registrar log de rechazo de evento:", e$message))
                })

                query2 <- paste(
                  "UPDATE Gestor
                       SET Nombre = '", input$gestor_cambiar_responsable, "',
                       Iteracion = '", nueva_iteracion, "'
                       WHERE Responsable = '", 'Delegado', "' AND ID_CASO = '", input$gestor_id_caso, "'",
                  sep = ""
                )
                
                dbExecute(con_pronus_dg, query2)
                
                
                correo_director <- organigramaSARO %>% 
                  filter(DIRECTOR == 1) %>% 
                  pull(CORREO) %>% 
                  trimws()
                
                correo_delegado <- organigramaSARO %>% 
                  mutate(NOMBRE = toupper(NOMBRE)) %>% 
                  filter(NOMBRE == toupper(input$gestor_cambiar_responsable)) %>% 
                  pull(CORREO) %>% 
                  trimws()
                
                # email <- envelope() %>%
                #   from("Riesgo Operacional <riesgo.operacional@pronuscontrol-coltefinanciera.com>") %>%
                #   #to("nikolas.santacruz@pronus.co") %>%
                #   to(correo_delegado) %>%
                #   cc(correo_director) %>%
                #   subject("Evento ERO reasignado") %>%
                #   text(paste0("Buen día.\n\n",
                #               "El caso ",tabla_casos$ID_Caso," no fue aprobado y fue reasignado a ",input$gestor_cambiar_responsable, ", por favor ingresar al aplicativo y continuar la gestión.\n\n",
                #               "Cordialmente,\nRCP Pronus"))
                # 
                # smtp <- emayili::server(
                #   host = "pro.turbo-smtp.com",
                #   port = 465,
                #   username = "norman.ocampo@clusteritc.co",
                #   password = "Ncmgms0574**"
                # )
                # smtp(email, verbose = F)

              }
               }
               selecciones = c(unique(casos_por_persona_seleccionar(casos_activos(), persona())), '-')
               updateSelectInput(session, 'gestor_id_caso', choices = unique(selecciones), selected = '-')
               shinyjs::enable("cerrar_caso")
          }
  )
})
