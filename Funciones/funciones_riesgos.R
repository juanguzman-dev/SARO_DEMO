calculo_severidad <- function(probabilidad, impacto) {
  
    calculo <- as.numeric(probabilidad)* as.numeric(impacto)
    if (calculo>= 0 & calculo<=2){
      r_nivel <- "Riesgo Aceptable"
      color <- "#00B050"
    } else if (calculo>2 & calculo <=6){
      r_nivel <- "Riesgo Tolerable"
      color <-"#FFC000"
    } else if (calculo>6 & calculo <=12){
      r_nivel <- "Riesgo Grave"
      color <- "orange"
    } else {
      r_nivel <- "Riesgo Inaceptable"
      color <- "darkred"
    }
    lista = c(r_nivel, color)
  
  return(lista)
}

# Responsable Proceso: ----
responsable_proceso <- function(organigrama, proceso) {
  fila <- which(organigrama$Subproceso == proceso)
  nombre <- organigrama[fila, "Responsable"]
  correo <- organigrama[fila, "Correo"]
  cargo <- organigrama[fila, "Cargo"]
  nombre_proceso <- organigrama[fila, "Detalle_Proceso"]
  return(list(nombre = nombre, correo = correo, cargo = cargo, nombre_proceso = nombre_proceso))
}

fn_responsable_proceso <- function(organigrama, subproceso){
  fila <- which(organigrama$ID_Subproceso == subproceso)
  nombre <- organigrama[fila, "Responsable"]
  correo <- organigrama[fila, "Correo"]
  cargo <- organigrama[fila, "Cargo"]
  nombre_proceso <- organigrama[fila, "Detalle_Proceso"]
  return(list(nombre = nombre, correo = correo, cargo = cargo, nombre_proceso = nombre_proceso))
}


# Nuevo ID Riesgo: ----

# Modificar para ajustar al ID de riesgo de Colte.  ----

fn_nuevo_id_riesgo <- function(riesgos, riesgos_pendientes) {
  #riesgos <- riesgos[!is.na(riesgos$ID_Riesgo) & riesgos$ID_Riesgo != "NULL", ]
  
  riesgo_mayor <- ifelse(nrow(riesgos) == 0, 0, max(as.numeric(sub("\\D", "", riesgos$ID_Riesgo)), na.rm = TRUE))

  #riesgos_pendientes <- riesgos_pendientes[!is.na(riesgos_pendientes$ID_Riesgo) & riesgos_pendientes$ID_Riesgo != "NULL", ]
  
  riesgo_mayor_pendiente <- ifelse(nrow(riesgos_pendientes) == 0, 0, max(as.numeric(sub("\\D", "", riesgos_pendientes$ID_Riesgo)), na.rm = TRUE))
  
  riesgo_maximo <- max(riesgo_mayor, riesgo_mayor_pendiente)
  ID_Riesgo <- paste0("R", riesgo_maximo + 1)
  
  return(ID_Riesgo)
}




# ID_Crear_Caso_Nuevo_riesgo ----

fn_crear_caso <- function(riesgos, subproceso, riesgos_pendientes) {
  subpr = fn_informacion_proceso_colte(organigrama, subproceso)[[4]][1]
  id <- paste("CR", fn_nuevo_id_riesgo(riesgos, riesgos_pendientes), subpr, sep = "-")
  return(id)
}

fn_informacion_proceso <- function(procesos, proceso){
  fila <- which(procesos$ID_Subproceso == proceso)
  nombre <- procesos[fila, "Responsable"]
  correo <- procesos[fila, "Correo"]
  cargo <- procesos[fila, "Cargo_Responsable"]
  nombre_proceso <- procesos[fila, "Subproceso"]
  descripcion <- procesos[fila, "Desc_Subproceso"]
  return(list(nombre = nombre, correo = correo, cargo = cargo, nombre_proceso = nombre_proceso, descripcion = descripcion))
}

fn_informacion_proceso_colte <- function(organigrama, subproceso){
  fila <- which(organigrama$Subproceso == subproceso)
  nombre <- organigrama[fila, 'Responsable']
  correo <- organigrama[fila, 'Correo']
  cargo <- organigrama[fila, 'Cargo']
  nombre_proceso <- organigrama[fila, 'ID_Subproceso']
  id_macro <- organigrama[fila, 'ID_Macroproceso']
  macro <- organigrama[fila, 'Macroproceso']
  id_pro <- organigrama[fila, 'ID_Proceso']
  detalle_proceso <- organigrama[fila, 'Detalle_Proceso']
  return(list(nombre = nombre, correo = correo, cargo = cargo, nombre_proceso = nombre_proceso, id_macro = id_macro,
              macro = macro, id_pro = id_pro, detalle_proceso = detalle_proceso))
}


crear_tabla_gestor <- function(persona, subproceso, riesgos, riesgos_pendientes) {
  fila_proceso <- which(organigrama$Subproceso == subproceso)
  lider <- responsable_proceso(organigrama, subproceso[[1]])
  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (organigrama[fila_proceso, "Responsable"] == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & organigrama[fila_proceso, "Responsable"] != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider$nombre, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  
  return(df)
}

crear_tabla_gestor_nuevo <- function(persona, subproceso, riesgos, riesgos_pendientes, cargo, organigramaCOLTE) {

  director = organigramaSARO %>% 
    filter(DIRECTOR != 0) %>% 
    pull(NOMBRE)
  
  lider = organigramaCOLTE %>%
    filter(APROBADOR == 1) %>% 
    filter(CARGO == cargo) %>% 
    pull(NOMBRE)
  
  if (persona %in% director & lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 1),
      Iteracion = c(0, 0, 0)
    )
  } else if (lider == persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 1, 0),
      Iteracion = c(0, 0, 0)
    )
  } else if(persona %in% director & lider != persona) {
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 1),
      Iteracion = c(0, 0, 0)
    )
  } else{
    df <- data.frame(
      ID_Caso = rep(fn_crear_caso(riesgos, subproceso, riesgos_pendientes), 3),
      Responsable = c("Creador", "Lider", "Director"),
      Nombre = c(persona, lider, "Coordinador Riesgo Operacional"),
      Aprobacion = c(1, 0, 0),
      Iteracion = c(0, 0, 0)
    )
  }
  
  return(df)
}


determinar_tratamiento <- function(probabilidad, impacto) {
  
  tryCatch({
    tratamientos <- list(
      c("A", "A", "Pv", "Pv, Pt", "T, Pv, Pt"),
      c("A", "A", "Pv", "T, Pv, Pt", "T, Pv, Pt"),
      c("A", "Pv, Pt", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt"),
      c("Pv", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt", "E, Pv, Pt"),
      c("Pv", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt", "E, Pv, Pt")
    )
    
    # Obtener el tratamiento correspondiente
    tratamiento <- tratamientos[[probabilidad]][[impacto]]
    return(tratamiento)
  }, error = function(e) {
    return("Cargando...")
  })

}


