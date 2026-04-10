#Riesgos a los que se les puede asignar un control: 
riesgos_no_asociados_control <- function(control, controles, riesgos){
  # controles = dbReadTable(con_pronus_dg, "Controles1")
  # control = '1357'
  # riesgos <- dbReadTable(con_pronus_dg, "Riesgos1")
  riesgos_asociados <- controles %>% 
    filter(ID_Control == control)
  disponibles <- anti_join(riesgos, riesgos_asociados, by=c("ID_Riesgo_Subproceso"="ID_Riesgo_Subproceso"))
  return(unique(disponibles$ID_Riesgo_Subproceso))
}

fn_crear_caso_control <- function(controles_colte, riesgo, controles_pendientes){
  id <- paste("CC",fn_nuevo_id_control(controles_colte, controles_pendientes) , riesgo, sep = "-")
  return(id)
}


crear_tabla_gestor_cc <- function(persona, subproceso, riesgos, riesgo, controles_pendientes) {
  fila_proceso <- which(organigrama$Subproceso == subproceso)
  #fila_director <- which(organigrama$Director == 1)
  lider <- responsable_proceso(organigrama, subproceso[[1]])
  #director <- organigrama[fila_director, "Responsable"]
  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & organigrama[fila_proceso, "Responsable"] != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  
  return(df)
}

crear_tabla_gestor_cc_nueva <- function(persona, riesgo, controles_pendientes, cargo, organigramaCOLTE) {

  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  lider = organigramaCOLTE %>%
    filter(APROBADOR == 1) %>% 
    filter(CARGO == cargo) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & lider != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso_control(controles_colte, riesgo, controles_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  return(df)
}

  
crear_tabla_gestor_ac <- function(persona, subproceso, riesgo, control) {
  
  fila_proceso <- which(organigrama$Subproceso == subproceso)
  #fila_director <- which(organigrama$Director == 1)
  lider <- responsable_proceso(organigrama, subproceso[[1]])
  #director <- organigrama[fila_director, "Responsable"]
  
  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & organigrama[fila_proceso, "Responsable"] != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  
  return(df)
}


crear_tabla_gestor_ac_nueva <- function(persona, riesgo, control, cargo, organigramaCOLTE) {
  
  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  lider = organigramaCOLTE %>%
    filter(APROBADOR == 1) %>% 
    filter(CARGO == cargo) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & lider != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_asociar_control(control, riesgo), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  
  return(df)
}

#Información de un control: 

fn_informacion_control <- function(control, controles){
  controles <- dbReadTable(con_pronus_dg, "Controles1")
  controles <- controles %>% 
    select(!c(ID_Riesgo_Subproceso, Mitigacion_Ocurrencia, Mitigacion_Impacto)) %>% 
    unique()
  
  controles <- controles %>%
    mutate(ID_Control = as.numeric(gsub("C", "", ID_Control))) %>% 
    distinct(ID_Control, .keep_all = TRUE)
  
 fila <- which(controles$ID_Control == control)
 controln = controles[fila, 'Controln']
 descripcion = controles[fila, "Detalle_Control"]
 clase = controles[fila, "Clase_Control"]
 tipo = controles[fila, "Tipo_Control"]
 documentacion = controles[fila, "Doc_Control"]
 responsable = controles[fila, "Resp_Control"]
 complejidad = controles[fila, "Complejidad_Control"]
 autoevaluacion = controles[fila, "Autoev_Control"]
 evidencia = controles[fila, "Evidencia_Aplicacion"]
 responsable_nombre = controles[fila, "Responsable_control"]
 return(list(controln = controln, descripcion=descripcion, clase=clase, tipo = tipo, 
             documentacion=documentacion, responsable=responsable, complejidad= complejidad,
             autoevaluacion=autoevaluacion, evidencia=evidencia, responsable_nombre=responsable_nombre))
}



# Se usa y se puede usar sólo la de abajo. 
fn_informacion_riesgo <- function(riesgo, riesgos){
  fila <- which(riesgos$ID_Riesgo_Subproceso == riesgo)
  id_proceso = riesgos[fila, "ID_Proceso"]
  subproceso = riesgos[fila, "Subproceso"]
  descripcion = riesgos[fila, "Detalle"]
  prob = as.character(riesgos[fila, "Prob_Ocurrencia"])
  impacto = as.character(riesgos[fila, "Impacto"])
  riesgo_inherente = as.character(riesgos[fila, "Riesgo_Inherente"])
  nivel = riesgos[fila, "Severidad"]
  id_subproceso = riesgos[fila, "ID_Subproceso"]
  return(list(id_proceso=id_proceso, subproceso = subproceso, descripcion=descripcion, prob=prob, impacto = impacto,
              riesgo_inherente=riesgo_inherente, nivel = nivel, id_subproceso = id_subproceso))
}



# Se usa!!!
fn_informacion_riesgos_asociar <- function(riesgo, riesgos){
  fila <- which(riesgos$ID_Riesgo_Subproceso == riesgo)
  id_riesgo = riesgos[fila, 'ID_Riesgo']
  materializado = riesgos[fila, 'Materializado']
  proceso = riesgos[fila, 'ID_Subproceso']
  subproceso = riesgos[fila, 'Subproceso']
  detalle = riesgos[fila, 'Detalle']
  responsable = riesgos[fila, 'Responsable_riesgo']
  n1 = riesgos[fila, 'N1']
  n2 = riesgos[fila, 'N2']
  n3 = riesgos[fila, 'N3']
  tipo_impacto = riesgos[fila, 'Tipo_Impacto']
  generador = riesgos[fila, 'Generador']
  prob = riesgos[fila, 'Prob_Ocurrencia']
  imp = riesgos[fila, 'Impacto']
  ri = riesgos[fila, 'Riesgo_Inherente']
  severidad = riesgos[fila, 'Severidad']
  tratamiento = riesgos[fila, 'Tratamiento']
  subproceson = riesgos[fila, 'ID_Subproceso_N']
  relacionado = riesgos[fila, 'RelacionadoCon']
  return(list(id_riesgo = id_riesgo, materializado = materializado, proceso = proceso,subproceso = subproceso,
              detalle = detalle, responsable = responsable, n1 = n1,  n2 = n2, n3 = n3,
              tipo_impacto = tipo_impacto, generador = generador, prob = prob, imp = imp, 
              ri = ri, severidad = severidad, tratamiento = tratamiento, subproceson = subproceson, relacionado=relacionado))
}



fn_calificacion_control <- function(Tipo, Clase, Documentacion, Evidencia, Complejidad, Autoevaluacion, Responsable){
  if (Tipo == "Protección" ){
    tipo = 10
  } else if (Tipo == 'Correctivo'){
    tipo = 20
  } else if (Tipo == 'Detectivo'){
    tipo = 70
  } else {
    tipo = 100
  }
  
  if (Clase == "Manual"){
    clase = 20
  } else if (Clase == "Semiautomático"){
    clase = 40
  } else{
    clase = 100
  }
  if (Documentacion == "No"){
    documentacion = 10
  } else {
    documentacion = 100
  }
  if (Evidencia == "No se deja evidencia"){
    evidencia  = 10 
  } else if(Evidencia == "No conservada") {
    evidencia = 40
  }else {
    evidencia = 100
  }
  if (Complejidad == "Alta"){
    complejidad = 10
  } else if (Complejidad == 'Media') {
    complejidad = 40
  } else {
    complejidad = 100
  }
  
  if (Autoevaluacion == 'Continua'){
    autoevaluacion = 100
  } else if(Autoevaluacion == 'No se hace'){
    autoevaluacion = 0
  } else {
    autoevaluacion = 40
  }
  
  if (Responsable == 'Si'){
    responsable = 100
  } else {
    responsable = 20
  }
  puntaje = tipo*0.2 + clase*0.25 + documentacion*0.1 + evidencia*0.1 + 
    complejidad*0.1 + autoevaluacion*0.15 + responsable*0.1

  return(as.character(round(puntaje)))
}

# OTRA POSIBLE FUNCION PARA LO COMENTADO ARRIBA

fn_nuevo_id_control <- function(controles_colte, controles_pendientes) {
  controles_colte = dbReadTable(con_pronus_dg, "Controles1")
  controles_pendientes = dbReadTable(con_pronus_dg, "Casos1")
  
  obtener_control_mayor <- function(controles) {
    #controles <- controles[!is.na(controles$ID_Control) & controles$ID_Control != "NULL" & controles$ID_Control != "", ]
    if (nrow(controles) == 0) {
      return(0)
    }
    max(as.numeric(sub("\\D", "", controles$ID_Control)), na.rm = TRUE)
  }
  control_mayor <- obtener_control_mayor(controles_colte)
  control_mayor_pendiente <- obtener_control_mayor(controles_pendientes)
  control_maximo <- max(control_mayor, control_mayor_pendiente, na.rm = TRUE)
  ID_Control <- paste0("C", control_maximo + 1)
  
  return(ID_Control)
}




fn_asociar_control <- function(control, riesgo){
  control <- paste0("C", as.character(control))
  id <- paste("AC", control, riesgo, sep = "-")
  return(id)
}



fn_calificacion_controles_alaga2 <- function(controles, riesgos, casos){
  resultados <- data.frame(
    ID_Riesgo_Subproceso = character(),
    Probabilidad_Residual = numeric(),
    Impacto_Residual = numeric()
  )
  
  base_controles <- controles %>%
    rowwise() %>%
    mutate(
      Calificacion_Control = as.numeric(fn_calificacion_control(
        Tipo = Tipo_Control,
        Clase = Clase_Control,
        Documentacion = Doc_Control,
        Evidencia = Evidencia_Aplicacion,
        Complejidad = Complejidad_Control, 
        Autoevaluacion = Autoev_Control,
        Responsable = Resp_Control
      ))/100,
      Probabilidad_Acumulada = round(Calificacion_Control * as.numeric(Mitigacion_Ocurrencia)/100, 2),
      Impacto_Acumulado      = round(Calificacion_Control * as.numeric(Mitigacion_Impacto)/100, 2)
    ) %>% 
    ungroup()
  
  # 2) IDs a buscar
  ids <- base_controles %>% distinct(ID_Riesgo_Subproceso)
  
  # 3) Intento 1: usar 'riesgos'
  riesgos_filtrados <- riesgos %>% 
    select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% 
    filter(!is.na(Prob_Ocurrencia)) %>% 
    semi_join(ids, by = "ID_Riesgo_Subproceso")
  
  # 4) Si no hay filas, intento 2: usar 'Casos'
  join_source <- if (nrow(riesgos_filtrados) > 0) {
    riesgos_filtrados
  } else {
    casos %>% 
      # Filtrar solo los que tienen CR- al inicio
      filter(grepl("^CR-", ID_Caso)) %>% 
      select(-ID_Riesgo_Subproceso) %>% 
      # Quitar el prefijo CR-
      mutate(ID_Caso = gsub("^CR-", "", ID_Caso)) %>% 
      rename(ID_Riesgo_Subproceso = ID_Caso) %>% 
      group_by(ID_Riesgo_Subproceso) %>% 
      filter(Iteracion == max(Iteracion, na.rm = TRUE)) %>% 
      slice(1) %>% 
      ungroup() %>% 
      filter(!is.na(Prob_Ocurrencia)) %>% 
      select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% 
      semi_join(ids, by = "ID_Riesgo_Subproceso")
  }
  
  # 5) Join final
  controles_matriz <- base_controles %>% 
    left_join(join_source, by = "ID_Riesgo_Subproceso")
  
  
  for (i in unique(controles_matriz$ID_Riesgo_Subproceso)) {
    prob_acumulada <- 0
    imp_acumulado <- 0
    controles_asociados <- controles_matriz %>% filter(ID_Riesgo_Subproceso == i)
    if (nrow(controles_asociados) == 0) {
      prob_acumulada <- NA
      imp_acumulado <- NA
    } 
    else {
      for (j in 1:nrow(controles_asociados)) {
        prob_acumulada <- prob_acumulada + round(as.numeric(controles_asociados$Probabilidad_Acumulada[j]), 2)
        imp_acumulado  <- imp_acumulado  + round(as.numeric(controles_asociados$Impacto_Acumulado[j]),2)
        #print(sprintf("Prob acumulada: %.4f, Impacto acumulado: %.4f", prob_acumulada, imp_acumulado))
        
        prob = as.numeric(controles_asociados$Prob_Ocurrencia[j])
        imp  = as.numeric(controles_asociados$Impacto[j])
      }
      
      prob_acumulada <- min(1, prob_acumulada)   #SE PONE EL MINIMO PORQUE NO TIENE SENTIDO UN VALOR NEGATIVO
      imp_acumulado  <- min(1, imp_acumulado)
      
      #print(sprintf("ANTES del cálculo: Prob = %.4f, Imp = %.4f", prob, imp))
      #print(sprintf("Prob acumulada: %.4f", prob_acumulada))
      
      prob_acumulada = prob * (1 - prob_acumulada)
      imp_acumulado  = imp  * (1 - imp_acumulado)
      
      #print(sprintf("DESPUÉS del cálculo: Probabilidad residual = %.4f", prob_acumulada))
      
    }
    resultados <- rbind(resultados, data.frame(
      ID_Riesgo_Subproceso = i,
      Probabilidad_Residual = round(prob_acumulada, 2),
      Impacto_Residual = round(imp_acumulado, 2)
    ))
    
  }
  
  Riesgos_residuales = join_source %>% 
    left_join(resultados, by = "ID_Riesgo_Subproceso") %>% 
    # left_join(controles_matriz %>% 
    #             select(Probabilidad_Acumulada, Impacto_Acumulado, ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Probabilidad_Residual = case_when(
        is.na(Probabilidad_Residual) ~ as.numeric(Prob_Ocurrencia), 
        TRUE ~ Probabilidad_Residual
      ),
      Impacto_Residual = case_when(
        is.na(Impacto_Residual) ~ as.numeric(Impacto), 
        TRUE ~ Impacto_Residual
      ),
      Riesgo_Residual = round(Probabilidad_Residual * Impacto_Residual, 2)
    )
  
  return(Riesgos_residuales)
}



fn_calificacion_controles_alaga <- function(controles, riesgos){
  resultados <- data.frame(
    ID_Riesgo_Subproceso = character(),
    Probabilidad_Residual = numeric(),
    Impacto_Residual = numeric()
  )
  
  controles_matriz <- controles %>%
    rowwise() %>%
    mutate(Calificacion_Control = as.numeric(fn_calificacion_control(
      Tipo = Tipo_Control,
      Clase = Clase_Control,
      Documentacion = Doc_Control,
      Evidencia = Evidencia_Aplicacion,
      Complejidad = Complejidad_Control, 
      Autoevaluacion = Autoev_Control,
      Responsable = Resp_Control
    ))/100,
    Probabilidad_Acumulada = round(Calificacion_Control * as.numeric(Mitigacion_Ocurrencia)/100, 2),
    Impacto_Acumulado = round(Calificacion_Control * as.numeric(Mitigacion_Impacto)/100, 2)
    ) %>% 
    left_join(riesgos %>% select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% filter(!is.na(Prob_Ocurrencia)), by = "ID_Riesgo_Subproceso")
  
  # riesgos = riesgos %>% 
  #   dplyr::left_join(
  #     controles %>% dplyr::select(ID_Riesgo_Subproceso, ID_Control),
  #     by = "ID_Riesgo_Subproceso"
  #   ) %>%
  #   dplyr::filter(!is.na(ID_Control), ID_Control != "") %>%
  #   dplyr::select(-ID_Control) %>% 
  #   dplyr::distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)
  
  
  for (i in unique(riesgos$ID_Riesgo_Subproceso)) {
    prob_acumulada <- 0
    imp_acumulado <- 0
    controles_asociados <- controles_matriz %>% filter(ID_Riesgo_Subproceso == i)
    if (nrow(controles_asociados) == 0) {
      prob_acumulada <- NA
      imp_acumulado <- NA
    } 
    else {
      for (j in 1:nrow(controles_asociados)) {
        prob_acumulada <- prob_acumulada + round(as.numeric(controles_asociados$Probabilidad_Acumulada[j]), 2)
        imp_acumulado  <- imp_acumulado  + round(as.numeric(controles_asociados$Impacto_Acumulado[j]),2)
        #print(sprintf("Prob acumulada: %.4f, Impacto acumulado: %.4f", prob_acumulada, imp_acumulado))
        
        prob = as.numeric(controles_asociados$Prob_Ocurrencia[j])
        imp  = as.numeric(controles_asociados$Impacto[j])
      }
      
      prob_acumulada <- min(1, prob_acumulada)   #SE PONE EL MINIMO PORQUE NO TIENE SENTIDO UN VALOR NEGATIVO
      imp_acumulado  <- min(1, imp_acumulado)
      
      #print(sprintf("ANTES del cálculo: Prob = %.4f, Imp = %.4f", prob, imp))
      #print(sprintf("Prob acumulada: %.4f", prob_acumulada))
      
      prob_acumulada = prob * (1 - prob_acumulada)
      imp_acumulado  = imp  * (1 - imp_acumulado)
      
      #print(sprintf("DESPUÉS del cálculo: Probabilidad residual = %.4f", prob_acumulada))
      
    }
    resultados <- rbind(resultados, data.frame(
      ID_Riesgo_Subproceso = i,
      Probabilidad_Residual = round(prob_acumulada, 2),
      Impacto_Residual = round(imp_acumulado, 2)
    ))
    
  }
  
  Riesgos_residuales = riesgos %>% 
    left_join(resultados, by = "ID_Riesgo_Subproceso") %>% 
    # left_join(controles_matriz %>% 
    #             select(Probabilidad_Acumulada, Impacto_Acumulado, ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Probabilidad_Residual = case_when(
        is.na(Probabilidad_Residual) ~ as.numeric(Prob_Ocurrencia), 
        TRUE ~ Probabilidad_Residual
      ),
      Impacto_Residual = case_when(
        is.na(Impacto_Residual) ~ as.numeric(Impacto), 
        TRUE ~ Impacto_Residual
      ),
      Riesgo_Residual = round(Probabilidad_Residual * Impacto_Residual, 2)
    )
  
  return(Riesgos_residuales)
}


fn_calificacion_controles_alaga_matriz <- function(controles, riesgos){
  resultados <- data.frame(
    ID_Riesgo_Subproceso = character(),
    Probabilidad_Residual = numeric(),
    Impacto_Residual = numeric()
  )
  
  riesgos = riesgos %>%
    dplyr::left_join(
      controles %>% dplyr::select(ID_Riesgo_Subproceso, ID_Control),
      by = "ID_Riesgo_Subproceso"
    ) %>%
    dplyr::filter(!is.na(ID_Control), ID_Control != "") %>%
    dplyr::select(-ID_Control) %>%
    dplyr::distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)
  
  
  controles_matriz <- controles %>%
    rowwise() %>%
    mutate(Calificacion_Control = as.numeric(fn_calificacion_control(
      Tipo = Tipo_Control,
      Clase = Clase_Control,
      Documentacion = Doc_Control,
      Evidencia = Evidencia_Aplicacion,
      Complejidad = Complejidad_Control, 
      Autoevaluacion = Autoev_Control,
      Responsable = Resp_Control
    ))/100,
    Probabilidad_Acumulada = round(Calificacion_Control * as.numeric(Mitigacion_Ocurrencia)/100, 2),
    Impacto_Acumulado = round(Calificacion_Control * as.numeric(Mitigacion_Impacto)/100, 2)
    ) %>% 
    left_join(riesgos %>% select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% filter(!is.na(Prob_Ocurrencia)), by = "ID_Riesgo_Subproceso")
  
  # riesgos = riesgos %>% 
  #   dplyr::left_join(
  #     controles %>% dplyr::select(ID_Riesgo_Subproceso, ID_Control),
  #     by = "ID_Riesgo_Subproceso"
  #   ) %>%
  #   dplyr::filter(!is.na(ID_Control), ID_Control != "") %>%
  #   dplyr::select(-ID_Control) %>% 
  #   dplyr::distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)
  
  
  for (i in unique(riesgos$ID_Riesgo_Subproceso)) {
    prob_acumulada <- 0
    imp_acumulado <- 0
    controles_asociados <- controles_matriz %>% filter(ID_Riesgo_Subproceso == i)
    if (nrow(controles_asociados) == 0) {
      prob_acumulada <- NA
      imp_acumulado <- NA
    } 
    else {
      for (j in 1:nrow(controles_asociados)) {
        prob_acumulada <- prob_acumulada + round(as.numeric(controles_asociados$Probabilidad_Acumulada[j]), 2)
        imp_acumulado  <- imp_acumulado  + round(as.numeric(controles_asociados$Impacto_Acumulado[j]),2)
        #print(sprintf("Prob acumulada: %.4f, Impacto acumulado: %.4f", prob_acumulada, imp_acumulado))
        
        prob = as.numeric(controles_asociados$Prob_Ocurrencia[j])
        imp  = as.numeric(controles_asociados$Impacto[j])
      }
      
      prob_acumulada <- min(1, prob_acumulada)   #SE PONE EL MINIMO PORQUE NO TIENE SENTIDO UN VALOR NEGATIVO
      imp_acumulado  <- min(1, imp_acumulado)
      
      #print(sprintf("ANTES del cálculo: Prob = %.4f, Imp = %.4f", prob, imp))
      #print(sprintf("Prob acumulada: %.4f", prob_acumulada))
      
      prob_acumulada = prob * (1 - prob_acumulada)
      imp_acumulado  = imp  * (1 - imp_acumulado)
      
      #print(sprintf("DESPUÉS del cálculo: Probabilidad residual = %.4f", prob_acumulada))
      
    }
    resultados <- rbind(resultados, data.frame(
      ID_Riesgo_Subproceso = i,
      Probabilidad_Residual = round(prob_acumulada, 2),
      Impacto_Residual = round(imp_acumulado, 2)
    ))
    
  }
  
  Riesgos_residuales = riesgos %>% 
    left_join(resultados, by = "ID_Riesgo_Subproceso") %>% 
    # left_join(controles_matriz %>% 
    #             select(Probabilidad_Acumulada, Impacto_Acumulado, ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Probabilidad_Residual = case_when(
        is.na(Probabilidad_Residual) ~ as.numeric(Prob_Ocurrencia), 
        TRUE ~ Probabilidad_Residual
      ),
      Impacto_Residual = case_when(
        is.na(Impacto_Residual) ~ as.numeric(Impacto), 
        TRUE ~ Impacto_Residual
      ),
      Riesgo_Residual = round(Probabilidad_Residual * Impacto_Residual, 2)
    )
  
  return(Riesgos_residuales)
}




# Calificación Individual -------------------------------------------------


fn_calificacion_controles_individual <- function(controles, riesgos, riesgo, probabilidad, impacto, control = NULL,
                                                 mit_o = NULL, mit_imp = NULL){
  # riesgo = 'R0011-PR-M3-P2-01'
  # controles = dbReadTable(con_pronus_dg, "Controles1")
  # riesgos = dbReadTable(con_pronus_dg, "Riesgos1")
  # probabilidad = 2
  # impacto = 3
  riesgos <- riesgos %>% 
    filter(ID_Riesgo_Subproceso == riesgo) %>% 
    mutate(Prob_Ocurrencia = as.numeric(probabilidad),
           Impacto = as.numeric(impacto))
  
  resultados <- data.frame(
    ID_Riesgo_Subproceso = character(),
    Probabilidad_Residual = numeric(),
    Impacto_Residual = numeric()
  )
  
  if (!is.null(control) && !is.null(mit_o) && !is.null(mit_imp)) {
    controles <- controles %>%
      mutate(
        Mitigacion_Ocurrencia = ifelse(ID_Control == control, mit_o, Mitigacion_Ocurrencia),
        Mitigacion_Impacto = ifelse(ID_Control == control, mit_imp, Mitigacion_Impacto)
      )
  }
  
  controles_matriz <- controles %>%
    rowwise() %>%
    mutate(Calificacion_Control = as.numeric(fn_calificacion_control(
      Tipo = Tipo_Control,
      Clase = Clase_Control,
      Documentacion = Doc_Control,
      Evidencia = Evidencia_Aplicacion,
      Complejidad = Complejidad_Control, 
      Autoevaluacion = Autoev_Control,
      Responsable = Resp_Control
    ))/100,
    Probabilidad_Acumulada = Calificacion_Control * as.numeric(Mitigacion_Ocurrencia)/100,
    Impacto_Acumulado = Calificacion_Control * as.numeric(Mitigacion_Impacto)/100) %>% 
    left_join(riesgos %>% select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso")
  
  prob_acumulada <- 0
  imp_acumulado <- 0
  controles_asociados <- controles_matriz %>% filter(ID_Riesgo_Subproceso == riesgo)
  
  if (nrow(controles_asociados) == 0) {
    prob_acumulada <- NA
    imp_acumulado <- NA
  } else {
    for (j in 1:nrow(controles_asociados)) {
      prob_acumulada <- prob_acumulada + round(as.numeric(controles_asociados$Probabilidad_Acumulada[j]), 2)
      imp_acumulado  <- imp_acumulado  + round(as.numeric(controles_asociados$Impacto_Acumulado[j]),2)
      
      prob = as.numeric(controles_asociados$Prob_Ocurrencia[j])
      imp  = as.numeric(controles_asociados$Impacto[j])
    }
    
    prob_acumulada <- min(1, prob_acumulada)   #SE PONE EL MINIMO PORQUE NO TIENE SENTIDO UN VALOR NEGATIVO
    imp_acumulado  <- min(1, imp_acumulado)
    
    prob_acumulada = prob * (1 - prob_acumulada)
    imp_acumulado  = imp  * (1 - imp_acumulado)
    
  }
  resultados <- rbind(resultados, data.frame(
    ID_Riesgo_Subproceso = riesgo,
    Probabilidad_Residual = round(prob_acumulada, 3),
    Impacto_Residual = round(imp_acumulado, 3)
  ))
  
  return(resultados)
}
