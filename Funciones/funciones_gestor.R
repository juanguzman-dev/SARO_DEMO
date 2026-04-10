## Extraer Id de caso ----------------------------------------------------

casos_por_persona <- function(casos_activos, persona){
  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)

  
  if (persona %in% director) {
    casos_activos_p = casos_activos
  }
  else {
    casos_activos_r <- casos_activos %>%
      dplyr::filter(Nombre==persona)
    
    ids_persona <- unique(casos_activos_r$ID_Caso)
    
    casos_activos_p <- casos_activos %>%
      filter(ID_Caso %in% ids_persona) %>% 
      arrange(ID_Caso)
  }
  
  casos_activos_p = casos_activos_p %>% 
    arrange(desc(ID_Caso))
  return (casos_activos_p)
}

# Este es el del tab gestionar casos

casos_por_persona_seleccionar <- function(casos_activos, userenter){
  
  director <- organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  lider <- organigramaCOLTE %>% 
    filter(APROBADOR != 0) %>% 
    pull(NOMBRE)
  
  if (userenter %in% director) {
    # ---- CASO DIRECTOR (igual que tu código actual) ----
    
    casos_activos <- dbReadTable(con_pronus_dg, 'Gestor')
    
    # Casos sin delegado
    casos_activos_filtro <- casos_activos %>% 
      filter(Responsable == 'Delegado' & Nombre == 'NA')
    
    selecciones_1 <- unique(casos_activos_filtro$ID_Caso) %>% 
      unlist()
    
    # Casos aprobados completamente (solo CE)
    casos_aprobados <- casos_activos %>%
      filter(startsWith(ID_Caso, "CE")) %>%
      group_by(ID_Caso) %>%
      filter(all(Aprobacion == 1)) %>%      
      pull(ID_Caso)
    
    # Casos donde TODAS las aprobaciones son 0
    casos_todos_cero <- casos_activos %>%
      group_by(ID_Caso) %>%
      summarise(todas_cero = all(Aprobacion == 0), .groups = "drop") %>%
      filter(todas_cero) %>%
      pull(ID_Caso)
    
    # Riesgos/controles para director excluyendo:
    # - CE, MR, MC
    # - casos donde todas las aprobaciones son 0
    riesgos_controles <- casos_activos %>% 
      filter(!startsWith(ID_Caso, "CE")) %>%
      filter(!startsWith(ID_Caso, "MR")) %>%
      filter(!startsWith(ID_Caso, "MC")) %>%
      filter(!(ID_Caso %in% casos_todos_cero)) %>% 
      filter(
        Aprobacion == 0 &
          (Nombre == "Coordinador Riesgo Operacional" | Nombre == userenter)
      ) %>%
      pull(ID_Caso)
    
    selecciones_prin <- sort(
      unique(c(selecciones_1, casos_aprobados, riesgos_controles)),
      decreasing = TRUE
    )
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
    
  } else if (userenter %in% lider) {
    # ---- CASO LÍDER: igual al else, pero excluyendo "todos_cero" ----
    
    casos_activos <- dbReadTable(con_pronus_dg, 'Gestor') %>% 
      filter(!startsWith(ID_Caso, "MR")) %>%
      filter(!startsWith(ID_Caso, "MC"))
      
    # Identificar los ID_Caso donde TODAS las filas tienen Aprobacion == 0
    casos_todos_cero <- casos_activos %>%
      group_by(ID_Caso) %>%
      summarise(todas_cero = all(Aprobacion == 0), .groups = "drop") %>%
      filter(todas_cero) %>%
      pull(ID_Caso)
    
    casos_activos <- casos_activos %>% 
      filter(!(ID_Caso %in% casos_todos_cero))
      
      # Filtrar solo aprobaciones == 0, excluyendo los "todos_cero"
      casos_activos_filtro <- casos_activos %>%
      filter(Aprobacion == 0)
    
    selecciones_prin <- casos_activos_filtro %>%
      filter(Nombre == userenter) %>%
      pull(ID_Caso) %>%
      sort(decreasing = TRUE)
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
    
  } else {
    # ---- CASO "NORMAL" (no director, no líder) - tu else original ----
    
    casos_activos <- dbReadTable(con_pronus_dg, 'Gestor') %>% 
      filter(!startsWith(ID_Caso, "MR")) %>%
      filter(!startsWith(ID_Caso, "MC"))
    
    casos_activos_filtro <- casos_activos %>%
      filter(Aprobacion == 0)
    
    selecciones_prin <- casos_activos_filtro %>%
      filter(Nombre == userenter) %>%
      select(ID_Caso) %>%
      pull(ID_Caso) %>%
      sort(decreasing = TRUE)
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
  }
  
  return(selecciones)
}


casos_por_persona_seleccionar_modificar <- function(casos_activos, userenter){
  
  director <- organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  lider <- organigramaCOLTE %>% 
    filter(APROBADOR != 0) %>% 
    pull(NOMBRE)
  
  if (userenter %in% director){
    # =======================
    # CASO DIRECTOR (igual)
    # =======================
    
    # Traer TODOS los casos primero
    todos_casos_activos <- dbReadTable(con_pronus_dg, 'Gestor')
    
    casos_todos_cero <- casos_activos %>%
      group_by(ID_Caso) %>%
      summarise(todas_cero = all(Aprobacion == 0), .groups = "drop") %>%
      filter(todas_cero) %>%
      pull(ID_Caso)
    
    # Filtrar riesgos y controles para casos sin delegado
    casos_activos <- todos_casos_activos %>%
      filter(startsWith(ID_Caso, "MR") |
               startsWith(ID_Caso, "MC")) %>% 
      filter(!(ID_Caso %in% casos_todos_cero))
    
    
    
    casos_activos_filtro <- casos_activos %>%
      filter(
        Responsable == 'Delegado',
        Nombre == 'NA',
        as.numeric(Modificado) == 1
      )
    
    selecciones_1 <- unique(casos_activos_filtro$ID_Caso) %>%
      unlist()
    
    # EVENTOS RECUPERADOS - TEMPORALMENTE DESHABILITADO
    eventos_recuperados <- character(0)
    
    # Filtrar casos que no son ERO
    riesgos_controles <- casos_activos %>%
      filter(!startsWith(ID_Caso, "CE")) %>%
      filter(!(ID_Caso %in% casos_todos_cero)) %>%   # <<--- EXCLUSIÓN
      filter(
        Aprobacion == 0,
        (Nombre == "Coordinador Riesgo Operacional" | Nombre == userenter),
        as.numeric(Modificado) == 1
      ) %>%
      pull(ID_Caso)
    
    selecciones_prin <- sort(
      unique(c(selecciones_1, eventos_recuperados, riesgos_controles)),
      decreasing = TRUE
    )
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
    
  } else if (userenter %in% lider) {
    # =======================
    # CASO LÍDER
    # Igual que el else, pero
    # excluyendo casos_todos_cero
    # =======================
    
    # Traer TODOS los casos primero
    todos_casos_activos <- dbReadTable(con_pronus_dg, 'Gestor')
    
    # Filtrar riesgos y controles del usuario
    casos_activos <- todos_casos_activos %>%
      filter(startsWith(ID_Caso, "MR") |
               startsWith(ID_Caso, "MC"))
    
    # Identificar ID_Caso donde TODAS las filas tienen Aprobacion == 0
    casos_todos_cero <- casos_activos %>%
      group_by(ID_Caso) %>%
      summarise(todas_cero = all(Aprobacion == 0), .groups = "drop") %>%
      filter(todas_cero) %>%
      pull(ID_Caso)
    
    casos_activos_filtro <- casos_activos %>%
      filter(Aprobacion == 0, as.numeric(Modificado) == 1) %>%
      filter(!(ID_Caso %in% casos_todos_cero))   # <<--- EXCLUSIÓN
    
    selecciones_riesgos_controles <- casos_activos_filtro %>%
      filter(Nombre == userenter) %>%
      pull(ID_Caso)
    
    # EVENTOS RECUPERADOS - TEMPORALMENTE DESHABILITADO
    # (dejamos misma lógica que el else)
    eventos_recuperados <- character(0)
    
    selecciones_prin <- sort(
      unique(c(selecciones_riesgos_controles, eventos_recuperados)),
      decreasing = TRUE
    )
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
    
  } else {
    # =======================
    # CASO NORMAL (no director, no líder)
    # Tu else original
    # =======================
    
    # Traer TODOS los casos primero
    todos_casos_activos <- dbReadTable(con_pronus_dg, 'Gestor')
    
    # Filtrar riesgos y controles del usuario
    casos_activos <- todos_casos_activos %>%
      filter(startsWith(ID_Caso, "MR") |
               startsWith(ID_Caso, "MC"))
    
    casos_activos_filtro <- casos_activos %>%
      filter(Aprobacion == 0, as.numeric(Modificado) == 1)
    
    selecciones_riesgos_controles <- casos_activos_filtro %>%
      filter(Nombre == userenter) %>%
      pull(ID_Caso)
    
    # EVENTOS RECUPERADOS - TEMPORALMENTE DESHABILITADO
    eventos_recuperados <- character(0)
    
    selecciones_prin <- sort(
      unique(c(selecciones_riesgos_controles, eventos_recuperados)),
      decreasing = TRUE
    )
    
    if (length(selecciones_prin) == 0) {
      selecciones <- c('-')
    } else {
      selecciones <- selecciones_prin
    }
  }
  
  return(selecciones)
}


casos_por_persona_seleccionar_plan <- function(casos_activos, userenter, df, mensajes_ero) {
  
  # Filtrar los casos activos
  casos_activos_filtrados <- casos_activos %>%
    filter(substr(ID_Caso, 1, 2) == "CE") %>% 
    filter(as.numeric(Aprobacion) == 0)
  
  selecciones <- c()
  
  # Si el usuario tiene casos activos asignados
  if (userenter %in% casos_activos_filtrados$Nombre) {
    selecciones <- casos_activos_filtrados %>% 
      filter(Nombre == userenter) %>% 
      pull(ID_Caso) %>% 
      unlist()
  }
  
  # Si el usuario tiene mensajes como responsable
  if (userenter %in% mensajes_ero$Responsable) {
    selecciones_mensaje <- mensajes_ero %>%
      filter(Responsable == userenter) %>%
      pull(ID_Caso) %>% 
      unlist()
    
    selecciones <- unique(c(selecciones, selecciones_mensaje))
  }
  
  return(sort(selecciones, decreasing = TRUE))
}

# Para seleccionar los casos contabilidad

casos_por_persona_contabilidad <- function(userenter, df,casos_activos){
  
  casos_activos_filtrados <- casos_activos %>%
    filter(substr(ID_Caso, 1, 2) == "CE") %>% 
    filter(as.numeric(Aprobacion) == 0) %>% 
    filter(Nombre == userenter)
  
  selecciones <- character(0)
  
  if (userenter %in% df$NOMBRE){
    selecciones = unique(casos_activos_filtrados$ID_Caso) %>% 
      unlist()
  }
  return (sort(selecciones, decreasing = TRUE))
}

casos_por_persona_seleccionar_reporte <- function(eros_pendientes) {
  
  eros_filtrados = unique(eros_pendientes$ID_Caso)
  
  selecciones = c(eros_filtrados)
  
  return(selecciones)
}

plan_accion_seleccionar <- function(plan_accion_pendiente, user, organigramaSARO) {
  
  plan_filtrado <- character(0)
  
  if (user %in% organigramaSARO$NOMBRE) {
    #plan_filtrado = unique(plan_accion_pendiente$ID)
    plan_filtrado <- plan_accion_pendiente %>% 
      pull(ERO) %>%                     
      strsplit(split = ",") %>%        # Divide los valores por coma
      unlist()
    
  }
  else {
    cargo = organigramaCOLTE %>% 
      filter(NOMBRE == user) %>% 
      pull(CARGO)
    if (cargo %in% plan_accion_pendiente$Responsable) {
      plan_filtrado = plan_accion_pendiente %>%
        filter(Responsable == cargo) %>% 
        pull(ERO) %>%                     
        strsplit(split = ",") %>%        # Divide los valores por coma
        unlist()
    }
  }
  return(plan_filtrado)
}

## Extraer campos del caso -----------------------------------------------

fn_informacion_caso <- function(id_caso, casos_pendientes){

  # Primero filtrar por ID_Caso
  casos_filtrados <- casos_pendientes %>%
    filter(ID_Caso == id_caso)

  # Si no hay registros, retornar lista con NAs
  if (nrow(casos_filtrados) == 0) {
    return(list(idriesgo=NA, materializado = NA, idproceso = NA,
                subproceso = NA, descripcion_r = NA, responsable_r = NA,
                n1 = NA, n2 = NA, n3 = NA, tipo_impacto = NA, generador = NA,
                prob = NA, imp = NA, riesgoi = NA, nivel = NA, id_control=NA, controln = NA,
                descripcion_c = NA, clase = NA, tipo = NA,
                documentacion = NA, responsable = NA, complejidad = NA,
                autoevaluacion=NA, evidencia = NA, id_riesgo_subproceso = NA,
                mit_ocurrencia = NA, mit_impacto = NA, tratamiento = NA,
                ag_generador = NA, responsable_control = NA, relacionado_con = NA))
  }

  informacion <- casos_filtrados %>%
    filter(Iteracion == max(Iteracion)) %>%
    distinct(ID_Caso, .keep_all = TRUE)           # ESTA ES UNA SOLUCION TEMPORAL A LA REPETICION DE IDS

  # Usar la primera fila directamente para evitar problemas con vectores múltiples
  fila <- 1
  idriesgo = informacion[fila, "ID_Riesgo"]
  materializado = informacion[fila, "Materializado"]
  idproceso = informacion[fila, "Proceso"]
  subproceso = informacion[fila, "Subproceso"]
  descripcion_r = informacion[fila, "Detalle"]
  responsable_r = informacion[fila, 'Responsable']
  n1 = informacion[fila, 'N1']
  n2 = informacion[fila, 'N2']
  n3 = informacion[fila, 'N3']
  tipo_impacto = informacion[fila, 'Tipo_Impacto']
  generador = informacion[fila, 'Generador'] # 11
  prob = as.numeric(informacion[fila, "Prob_Ocurrencia"])
  imp = as.numeric(informacion[fila, "Impacto"])
  riesgoi = informacion[fila, "Riesgo_Inherente"]
  nivel = informacion[fila, "Severidad"]
  id_control = informacion[fila, "ID_Control"]
  controln = informacion[fila, "Controln"]#17
  descripcion_c = informacion[fila, "Detalle_Control"]
  clase = informacion[fila, "Clase_Control"]
  tipo = informacion[fila, "Tipo_Control"]
  documentacion = informacion[fila, "Doc_Control"]
  responsable = informacion[fila, "Resp_Control"]
  complejidad = informacion[fila, "Complejidad_Control"]
  autoevaluacion = informacion[fila, "Autoev_Control"]
  evidencia = informacion[fila, "Evidencia_Aplicacion"]
  id_riesgo_subproceso = informacion[fila, "ID_Riesgo_Subproceso"]
  mit_ocurrencia = informacion[fila, "Mitigacion_Ocurrencia"]
  mit_impacto = informacion[fila, "Mitigacion_Impacto"]
  tratamiento = informacion[fila, 'Tratamiento']
  tipo_agente_lista = informacion[fila, 'TipoAgente'] # 30
  responsable_control = informacion[fila, 'Responsable_control']
  relacionado_con = informacion[fila, 'RelacionadoCon']
  
  return (list(idriesgo=idriesgo, materializado = materializado, idproceso = idproceso,
               subproceso = subproceso, descripcion_r = descripcion_r, responsable_r = responsable_r,
               n1 = n1, n2 = n2, n3 = n3, tipo_impacto = tipo_impacto, generador = generador, 
               prob = prob, imp = imp, riesgoi = riesgoi, nivel = nivel, id_control=id_control, controln = controln,
               descripcion_c = descripcion_c, clase = clase, tipo = tipo, 
               documentacion = documentacion, responsable = responsable, complejidad = complejidad, 
               autoevaluacion=autoevaluacion, evidencia = evidencia,id_riesgo_subproceso = id_riesgo_subproceso, 
               mit_ocurrencia = mit_ocurrencia, mit_impacto = mit_impacto , tratamiento = tratamiento,
               ag_generador = tipo_agente_lista, responsable_control = responsable_control, relacionado_con = relacionado_con))
}

fn_informacion_ero <- function(id_caso, eros_pendientes){
  
  informacion <- eros_pendientes %>%
    filter(ID_Caso == id_caso) %>%
    filter(Iteracion == max(Iteracion)) %>%
    distinct(ID_Caso, .keep_all = TRUE)
  
  fila <- which(informacion$ID_Caso == id_caso)
  Tipo = informacion[fila, "Tipo"]
  FechaI = informacion[fila, "FechaI"]
  FechaF = informacion[fila, "FechaF"]
  FechaD = informacion[fila, "FechaD"]
  RON1 = informacion[fila, "RON1"]
  RON2 = informacion[fila, "RON2"]
  RON3 = informacion[fila, "RON3"]
  Linea1 = informacion[fila, "Linea1"]
  Linea2 = informacion[fila, "Linea2"]
  Proceso = informacion[fila, "Proceso"]
  Descripcion_Ero = informacion[fila, "Descripcion_Ero"]
  Producto = informacion[fila, "Producto"]
  TipoPerdida = informacion[fila, "TipoPerdida"]
  FechaRegistro = informacion[fila, "FechaRegistro"]
  Divisa = informacion[fila, "Divisa"]
  QBruta = informacion[fila, "QBruta"]
  Recup = informacion[fila, "Recup"]
  FechaRecup = informacion[fila, "FechaRecuperacion"]
  QSeguros = informacion[fila, "QSeguros"]
  QOtros = informacion[fila, "QOtros"]
  RTotal = informacion[fila, "RTotal"]
  Pneta = informacion[fila, "Pneta"]
  Departamento = informacion[fila, "Departamento"]
  Municipio = informacion[fila, "Municipio"]
  Prioridad = informacion[fila, "Prioridad"]
  Area = informacion[fila, "Area"]
  Canal = informacion[fila, "Canal"]
  Riesgo = informacion[fila, "Riesgo"]
  Estado = informacion[fila, "Estado"]
  
  return(list(Tipo = Tipo, FechaI=FechaI, FechaF=FechaF, FechaD = FechaD, RON1 = RON1, RON2 = RON2,
              RON3 = RON3, Linea1 = Linea1, Linea2 = Linea2, Proceso = Proceso, Descripcion_Ero = Descripcion_Ero, 
              Producto = Producto, TipoPerdida = TipoPerdida, FechaRegistro = FechaRegistro, Divisa = Divisa,
              QBruta = QBruta, Recup = Recup, FechaRecup = FechaRecup, QSeguros = QSeguros, QOtros = QOtros, 
              RTotal = RTotal, Pneta = Pneta, Departamento = Departamento, Municipio = Municipio, Prioridad = Prioridad,
              Area = Area, Canal = Canal, Riesgo = Riesgo, Estado = Estado))
}


loadChatHistory <- function(case_id) {
  query <- sprintf("SELECT Nombre, Mensaje, Responsable FROM MensajesEROS WHERE ID_Caso = '%s' ORDER BY Timestamp", case_id)
  messages_df <- dbGetQuery(con_pronus_dg, query)

  return(messages_df)
}

getFilesFromDatabase <- function(case_id) {
  query <- sprintf("SELECT Archivo, Datapath, Responsable FROM MensajesEROS WHERE ID_Caso = '%s' AND Archivo <> ''", case_id)
  files_df <- dbGetQuery(con_pronus_dg, query)

  if (nrow(files_df) == 0) {
    return(data.frame(name = character(0), datapath = character(0), stringsAsFactors = FALSE))
  } else {
    return(files_df)
  }
}


limpiar_correo <- function(correo) {
  sub("\\.co.*", ".co", correo)
}

fn_nuevo_plan_id <- function(plan_accion_pendiente) {
  if (length(plan_accion_pendiente$ID) == 0) {
    id_nuevo = 1
  }
  else {
    id = max(plan_accion_pendiente$ID)
    id_nuevo = id + 1
  }
  return(id_nuevo)
}

fn_agentes_generadores <- function(casos_pendientes, gestor_id) {
  
  # casos_pendientes <- dbReadTable(con_pronus_dg, 'Casos1')
  # gestor_id <- 'CR-R698-ES-DE-01'
  
  base_desc <- c(str_split(fn_informacion_caso(gestor_id, casos_pendientes)[[30]], pattern = ',')[[1]])
  base_agentes <- c(str_split(fn_informacion_caso(gestor_id, casos_pendientes)[[11]], pattern = ',')[[1]])
  
  tabla <- as.data.frame(cbind(base_desc, base_agentes)) %>% 
    mutate(agente = paste(base_desc, base_agentes, sep = ':'))
  
  tabla_agente <- paste(tabla$agente, collapse = "<br>")
    
  return(tabla_agente)
}


fn_informacion_plan_accion <- function(id_plan, plan_accion_pendiente) {
  
  
  # fila_plan = plan_accion_pendiente %>% 
  #   filter(ID == id_plan)
  
  fila_plan <- plan_accion_pendiente %>%
    mutate(ERO_split = strsplit(ERO, ",")) %>%
    filter(sapply(ERO_split, function(x) id_plan %in% x))
  
  ERO = fila_plan$ERO
  FechaRegistro = as.Date(fila_plan$FechaRegistro)
  FechaFin = as.Date(fila_plan$FechaFin)
  Objetivo = fila_plan$Objetivo
  Responsable = fila_plan$Responsable
  Seguimiento = fila_plan$Seguimiento
  Area = fila_plan$Area
  Contcreados = fila_plan$Contcreados
  Contfallados = fila_plan$Contfallados
  Subproceso = fila_plan$Subproceso
  Riesgo = fila_plan$Riesgo
  Appafectados = fila_plan$Appafectados
  causa = fila_plan$causa
  Descripcion = fila_plan$Descripcion
  Continuidad = fila_plan$Continuidad
  
  informacion = list(ERO = ERO, FechaRegistro = FechaRegistro, FechaFin = FechaFin, Objetivo = Objetivo, 
                     Responsable = Responsable, Seguimiento = Seguimiento, Area = Area, 
                     Contcreados = Contcreados, Contfallados = Contfallados, Subproceso = Subproceso, 
                     Riesgo = Riesgo, Appafectados = Appafectados, causa = causa, 
                     Descripcion = Descripcion, Continuidad = Continuidad)
  
  return(informacion)
}


ultimo_valor_valido <- function(x) {
  # Filtrar los valores que no son NA
  valores_validos <- x[!is.na(x)]
  
  # Si hay valores válidos, retornar el último; si no, devolver NA
  if (length(valores_validos) > 0) {
    return(tail(valores_validos, 1))
  } else {
    return(NA)
  }
}



# Extraer info caso finalizado --------------------------------------------


fn_informacion_caso_completo <- function(id_riesgo, riesgos_colte){
  
  informacion = riesgos_colte %>% 
    filter(ID_Riesgo == id_riesgo) %>% 
    slice(1)
  
  fila <- which(informacion$ID_Riesgo == id_riesgo)
  id_riesgo_sub = informacion[fila, "ID_Riesgo_Subproceso"]
  idriesgo = informacion[fila, "ID_Riesgo"]
  materializado = informacion[fila, "Materializado"]
  idproceso = informacion[fila, "ID_Proceso"]
  subproceso = informacion[fila, "ID_Subproceso"]
  descripcion_r = informacion[fila, "Detalle"]
  responsable_r = informacion[fila, 'Responsable_riesgo']
  n1 = informacion[fila, 'N1']
  n2 = informacion[fila, 'N2']
  n3 = informacion[fila, 'N3']
  tipo_impacto = informacion[fila, 'Tipo_Impacto']
  generador = informacion[fila, 'Generador']
  prob = as.numeric(informacion[fila, "Prob_Ocurrencia"])
  imp = as.numeric(informacion[fila, "Impacto"])
  riesgoi = informacion[fila, "Riesgo_Inherente"]
  nivel = informacion[fila, "Severidad"]
  tratamiento = informacion[fila, 'Tratamiento']
  relacionado_con = informacion[fila, 'RelacionadoCon']
  
  return (list(id_riesgo_sub=id_riesgo_sub, idriesgo = idriesgo, materializado = materializado,
               idproceso = idproceso, subproceso = subproceso, descripcion_r = descripcion_r,
               n1 = n1, n2 = n2, n3 = n3, tipo_impacto = tipo_impacto, generador = generador, 
               prob = prob, imp = imp, riesgoi = riesgoi, nivel = nivel, responsable_r=responsable_r, tratamiento = tratamiento,
               relacionado_con = relacionado_con))
}



# Tabla contabilidad ------------------------------------------------------

fn_conta_eros <- function(ero_reciente) {
  ero_ahora <- ero_reciente %>%
    filter(!is.na(TipoPerdida)) %>%
    arrange(ID_Caso, Iteracion) %>%
    group_by(ID_Caso) %>%
    mutate(
      `Cuantía Bruta acumulada` = cumsum(QBruta),
      `Cuantía Recuperada por Seguros acumulada` = cumsum(QSeguros),
      `Cuantía Otras Recuperaciones acumulada` = cumsum(QOtros),
      `Cuantía Neta de Recuperaciones acumulada` = `Cuantía Recuperada por Seguros acumulada` + `Cuantía Otras Recuperaciones acumulada`,
      `Perdida Neta acumulada` = `Cuantía Bruta acumulada` - `Cuantía Neta de Recuperaciones acumulada`
    ) %>%
    ungroup() %>%
    arrange(ID_Caso) %>% 
    mutate(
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
      ),
      FechaRegistro = format(as.POSIXct(FechaRegistro, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M"),
      FechaRecuperacion = format(as.POSIXct(FechaRecuperacion, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M"),
      FechaRecuperacionOtros = format(as.POSIXct(FechaRecuperacionOtros, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M")
    )

  return(ero_ahora)
}

fn_conta_eros_individual <- function(ero_reciente, id) {
  
  ero_ahora <- ero_reciente %>%
    filter(ID_Caso == id) %>% 
    filter(!is.na(TipoPerdida)) %>%
    arrange(ID_Caso, Iteracion) %>%
    group_by(ID_Caso) %>%
    mutate(
      `Cuantía Bruta acumulada` = cumsum(QBruta),
      `Cuantía Recuperada por Seguros acumulada` = cumsum(QSeguros),
      `Cuantía Otras Recuperaciones acumulada` = cumsum(QOtros),
      `Cuantía Neta de Recuperaciones acumulada` = `Cuantía Recuperada por Seguros acumulada` + `Cuantía Otras Recuperaciones acumulada`,
      `Perdida Neta acumulada` = `Cuantía Bruta acumulada` - `Cuantía Neta de Recuperaciones acumulada`
    ) %>%
    ungroup() %>%
    arrange(ID_Caso) %>%
    mutate(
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
      ),
      FechaRegistro = format(as.POSIXct(FechaRegistro, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M"),
      FechaRecuperacion = format(as.POSIXct(FechaRecuperacion, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M"),
      FechaRecuperacionOtros = format(as.POSIXct(FechaRecuperacionOtros, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M")
    )
  return(ero_ahora)
}

fn_tabla_conta <- function(ero_reciente) {
  #ero_reciente = dbReadTable(con_pronus_dg, "CasosEros")
  
  ero_ahora = fn_conta_eros(ero_reciente)

  ero_conta = fn_cambiar_nombre_conta(ero_ahora)  
  
  tabla <- datatable(
    ero_conta %>% select(-Usuario), 
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = "EROS Contabilidad"),
        list(extend = 'excel', filename = "EROS Contabilidad")
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact",
    rownames = FALSE
  ) %>%
    formatCurrency(columns = c(
      "Cuantía Bruta acumulada",
      "Perdida Neta acumulada",
      "Cuantía Recuperada por Seguros acumulada",
      "Cuantía Recuperada por Seguros Individual",
      "Cuantía Otras Recuperaciones acumulada",
      "Cuantía Otras Recuperaciones Individual",
      "Cuantía Neta de Recuperaciones acumulada",
      "Cuantía Bruta Individual",
      "Cuantía Neta de Recuperaciones Individual",
      "Perdida Neta Individual"
    ), currency = "$")
  
  return(tabla)
}


fn_tabla_conta_individual <- function(ero_reciente, id, session) {
  
  
  ero_ahora = fn_conta_eros_individual(ero_reciente, id)
  
  ero_conta = fn_cambiar_nombre_conta(ero_ahora)
  
  # Creamos la tabla con la opción de selección
  tabla <- datatable(
    ero_conta %>% select(-Usuario, -Iteracion),
    extensions = 'Buttons',
    selection = list(mode = 'single', target = 'row'),
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 10,
      buttons = list(
        list(extend = 'csv', filename = "EROS Contabilidad"),
        list(extend = 'excel', filename = "EROS Contabilidad")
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
      "Cuantía Bruta acumulada",
      "Perdida Neta acumulada",
      "Cuantía Recuperada por Seguros acumulada",
      "Cuantía Recuperada por Seguros Individual",
      "Cuantía Otras Recuperaciones acumulada",
      "Cuantía Otras Recuperaciones Individual",
      "Cuantía Neta de Recuperaciones acumulada",
      "Cuantía Bruta Individual",
      "Cuantía Neta de Recuperaciones Individual",
      "Perdida Neta Individual"
    ), currency = "$")
  
  return(list(data = ero_conta, table = tabla))
}

fn_tabla_conta_modal <- function(ero_reciente, id) {
  #ero_reciente = dbReadTable(con_pronus_dg, "CasosEros")
  
  ero_ahora = fn_conta_eros_individual(ero_reciente, id)
  
  ero_conta = fn_cambiar_nombre_conta(ero_ahora)  
  
  tabla <- datatable(
    ero_conta %>% select(-Usuario), 
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = "EROS Contabilidad"),
        list(extend = 'excel', filename = "EROS Contabilidad")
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
      "Cuantía Bruta acumulada",
      "Perdida Neta acumulada",
      "Cuantía Recuperada por Seguros acumulada",
      "Cuantía Recuperada por Seguros Individual",
      "Cuantía Otras Recuperaciones acumulada",
      "Cuantía Otras Recuperaciones Individual",
      "Cuantía Neta de Recuperaciones acumulada",
      "Cuantía Bruta Individual",
      "Cuantía Neta de Recuperaciones Individual",
      "Perdida Neta Individual"
    ), currency = "$")
  
  return(tabla)
}


fn_cambiar_nombre_conta <- function(df) {
  
  ero_ahora = df
  cols <- c("Iteracion", "ID_Caso", "TipoPerdida", "FechaRegistro", "Divisa", "QBruta", "Cuantía Bruta acumulada", "CuentaPUCperdida",
            "Recup", "FechaRecuperacion", "Divisa_seguros", "CuentaPUCseguros",
            "QSeguros", "Cuantía Recuperada por Seguros acumulada", "FechaRecuperacionOtros", "Divisa_otros", "CuentaPUCotros",
            "QOtros", "Cuantía Otras Recuperaciones acumulada", "RTotal","Cuantía Neta de Recuperaciones acumulada","Pneta","Perdida Neta acumulada", 
            "Linea1", "GestorCaso", "Usuario")
  
  ero_ahora = ero_ahora[, cols]
  
  colnames(ero_ahora)[colnames(ero_ahora) == "ID_Caso"] <- "ID del Caso"
  colnames(ero_ahora)[colnames(ero_ahora) == "TipoPerdida"] <- "Tipo de Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRegistro"] <- "Fecha registro contable de Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "QBruta"] <- "Cuantía Bruta Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "Recup"] <- "Recuperación"
  colnames(ero_ahora)[colnames(ero_ahora) == "Pneta"] <- "Perdida Neta Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCseguros"] <- "Cuenta PUC Monto Recuperado por Seguros"
  colnames(ero_ahora)[colnames(ero_ahora) == "QSeguros"] <- "Cuantía Recuperada por Seguros Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRecuperacionOtros"] <- "Fecha registro contable de Otras Recuperaciones"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCotros"] <- "Cuenta PUC Monto Recuperado por Otros"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCperdida"] <- "Cuenta PUC Monto Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "QOtros"] <- "Cuantía Otras Recuperaciones Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "RTotal"] <- "Cuantía Neta de Recuperaciones Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "Linea1"] <- "Línea Operativa Nivel 1"
  colnames(ero_ahora)[colnames(ero_ahora) == "GestorCaso"] <- "Gestor del Caso"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRecuperacion"] <- "Fecha Recuperación por Seguros"
 
  return(ero_ahora)
}

fn_cambiar_nombre_conta2 <- function(df) {
  
  ero_ahora = df
  cols <- c("Iteracion", "ID_Caso", "TipoPerdida",
            "FechaRegistro", "Divisa", "QBruta", "Cuantía Bruta acumulada", "CuentaPUCperdida",
            "Recup", "FechaRecuperacion", "Divisa_seguros", "QSeguros", "Cuantía Recuperada por Seguros acumulada", "CuentaPUCseguros",
            "FechaRecuperacionOtros", "Divisa_otros", "QOtros", "Cuantía Otras Recuperaciones acumulada", "CuentaPUCotros",
            "RTotal","Cuantía Neta de Recuperaciones acumulada","Pneta","Perdida Neta acumulada", 
            "Linea1", "GestorCaso", "Usuario")
  
  ero_ahora = ero_ahora[, cols]
  
  colnames(ero_ahora)[colnames(ero_ahora) == "ID_Caso"] <- "ID del Caso"
  colnames(ero_ahora)[colnames(ero_ahora) == "TipoPerdida"] <- "Tipo de Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRegistro"] <- "Fecha registro contable de Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "QBruta"] <- "Cuantía Bruta Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "Recup"] <- "Recuperación"
  colnames(ero_ahora)[colnames(ero_ahora) == "Pneta"] <- "Perdida Neta Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCseguros"] <- "Cuenta PUC Monto Recuperado por Seguros"
  colnames(ero_ahora)[colnames(ero_ahora) == "QSeguros"] <- "Cuantía Recuperada por Seguros Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRecuperacionOtros"] <- "Fecha registro contable de Otras Recuperaciones"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCotros"] <- "Cuenta PUC Monto Recuperado por Otros"
  colnames(ero_ahora)[colnames(ero_ahora) == "CuentaPUCperdida"] <- "Cuenta PUC Monto Perdida"
  colnames(ero_ahora)[colnames(ero_ahora) == "QOtros"] <- "Cuantía Otras Recuperaciones Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "RTotal"] <- "Cuantía Neta de Recuperaciones Individual"
  colnames(ero_ahora)[colnames(ero_ahora) == "Linea1"] <- "Línea Operativa Nivel 1"
  colnames(ero_ahora)[colnames(ero_ahora) == "GestorCaso"] <- "Gestor del Caso"
  colnames(ero_ahora)[colnames(ero_ahora) == "FechaRecuperacion"] <- "Fecha Recuperación por Seguros"
  
  return(ero_ahora)
}


fn_crear_tabla_gestor <- function(casos_activos, persona, code, accion = NULL) {
  data = casos_por_persona(casos_activos, persona)
  
  if (code == "CE") {
    if (accion == 'Asignar') {
      data <- data %>%
        filter(
          startsWith(ID_Caso, code),
          Nombre == 'NA',
          Aprobacion == 0
        )
    }
    else if (accion == 'Aprobar') {
      data <- data %>%
        filter(
          startsWith(ID_Caso, code),
          Nombre != 'NA',
          Aprobacion == 0
        )
    }
    else {
      data <- data %>%
        filter(
          startsWith(ID_Caso, code),
          Nombre != 'NA',
          Aprobacion == 1
        )
    }
  }
  else if (code == "CC-AC-MC") {
    data <- data %>%
      filter(
        startsWith(ID_Caso, "CC") | startsWith(ID_Caso, "AC") | startsWith(ID_Caso, "MC")
      )
  }
  else {
    data <- data %>%
      filter(
        startsWith(ID_Caso, "CR") | startsWith(ID_Caso, "MR")
        )
  }
  reactable(
    class = "gestor_tabla",
    data %>% 
      mutate(
        Aprobacion = case_when(
          Aprobacion == 0 ~ 'No',
          TRUE ~ 'Si'
        )
      ),
    fullWidth = TRUE,
    filterable = TRUE,
    showPageSizeOptions = TRUE,
    onClick = "expand",
    pagination = FALSE,
    height = 500,
    columns = list(
      ID_Caso = colDef(name = "ID del Caso", width = 500, align = "center"),
      Responsable = colDef(name = "Responsable", align = "center"),
      Nombre = colDef(name = "Nombre", align = "center"),
      Aprobacion = colDef(name = "Aprobacion", align = "center"),
      Modificado = colDef(name = "Modificado", align = "center"),
      Iteracion = colDef(name = "Iteracion", align = "center")
    )
  )
}


# Tabla Mensajes ----------------------------------------------------------

fn_tabla_seguimiento_modal <- function(mensajes, id) {
  mensaje <- mensajes %>% 
    filter(ID_Caso == id)
  
  cols <- c("ID_Caso", "Nombre", "Receptor", "Mensaje", "Archivo", "Timestamp")
  
  mensaje = mensaje[, cols] %>% 
    mutate(Timestamp = format(as.POSIXct(Timestamp, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")) %>% 
    arrange(Timestamp) %>% 
    rename(Emisor = Nombre, 
           Fecha = Timestamp)
  
  
  tabla <- datatable(
    mensaje, 
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = "Mensajeria"),
        list(extend = 'excel', filename = "Mensajeria")
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact"
  )
  
  return(tabla)
}

# Tabla Seguimiento EROS -------------------------------------------------------

fn_tabla_seguimiento_eros_modal <- function(seguimiento, id) {
  
  # seguimiento = dbReadTable(con_pronus_dg, "SeguimientoEROS")
  id_solo = str_extract(id, "(?<=-)[0-9]+(?=-)")
  seguimiento <- seguimiento %>% 
    filter(ID_Caso == id_solo)
  
  cols <- c("ID_Caso", "Estado", "Seguimiento", "Notificado", "Usuario", "Tipo_info", "FechaReportado",
            "Motivo_cierre")
  
  seguimiento = seguimiento[, cols] %>% 
    mutate(FechaReportado = format(as.POSIXct(FechaReportado, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d %H:%M:%S")) %>% 
    arrange(FechaReportado)
  
  
  tabla <- datatable(
    seguimiento, 
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = "Seguimiento ERO"),
        list(extend = 'excel', filename = "Seguimiento ERO")
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact"
  )
  
  return(tabla)
}


# Tabla Plan Acción -------------------------------------------------------

fn_tabla_plan_modal <- function(plan, id) {
  #plan <- dbReadTable(con_pronus_dg, "PlanAccionEROS")
  id_num <- sub(".*-(\\d+)-.*", "\\1", id)
  
  if (nrow(plan) == 0) {
    return(
      datatable(
        plan,
        extensions = 'Buttons',
        options = list(
          dom = 'Bfrtip',
          scrollX = TRUE,
          scrollY = '300px',
          autoWidth = TRUE,
          pageLength = 30,
          buttons = list(
            list(extend = 'csv', filename = paste0("Plan_Acción_",id_num)),
            list(extend = 'excel', filename = paste0("Plan_Acción_",id_num))
          ),
          lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
          columnDefs = list(
            list(className = 'dt-center', targets = "_all"),
            list(width = '150px', targets = "_all")
          )
        ),
        class = "stripe hover compact",
        rownames = FALSE
      )
    )
  }
  
  fila_plan <- plan %>%
    mutate(ERO_split = strsplit(ERO, ",")) %>%
    filter(sapply(ERO_split, function(x) id_num %in% x)) %>% 
    rename("Eventos afectados" = ERO) %>% 
    select(-ERO_split)
  
  
  tabla <- datatable(
    fila_plan, 
    extensions = 'Buttons',
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      buttons = list(
        list(extend = 'csv', filename = paste0("Plan_Acción_",id_num)),
        list(extend = 'excel', filename = paste0("Plan_Acción_",id_num))
      ),
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(width = '150px', targets = "_all")
      )
    ),
    class = "stripe hover compact",
    rownames = FALSE
  )
  
  return(tabla)
}

