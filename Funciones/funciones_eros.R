
fn_nuevo_ero <- function (eros, tipo, eros_pendientes){
  if(nrow(eros) == 0){
    ero = 1
  } else {
    ero = as.numeric(max(eros$ID_Ero)) + 1
  }
  id_mayor <- max(as.numeric(gsub("[^0-9]", "",eros_pendientes$ID_Caso))) + 1
  
  if (ero<id_mayor){
    id_usar <- id_mayor
  } else
    id_usar <- ero
  
  id <- paste("CE", id_usar, tipo, sep = "-")
  return(id)
}

fn_crear_tabla_gestor_eros <- function(eros, tipo, delegado,eros_pendientes){
  #fila_proceso <- which(organigrama$ID_Subproceso == subproceso)
  
  df <- data.frame(
        ID_Caso = fn_nuevo_ero(eros, tipo, eros_pendientes),
        Responsable = c("Delegado"),
        Nombre = c(delegado),
        Aprobacion = c(0),
        Iteracion = c(0)
      )
  
  # lider <- fn_responsable_proceso(organigrama, subproceso)[[1]]
  # 
  # if (lider == delegado & delegado == persona) {
  #   df <- data.frame(
  #     ID_Caso = rep(fn_nuevo_ero(eros, tipo, eros_pendientes), 2),
  #     Responsable = c("Responsable Proceso", "Delegado"),
  #     Nombre = c(lider, delegado),
  #     Aprobacion = c(1, 1),
  #     Iteracion = c(0, 0)
  #   )
  # } 
  # else if (lider == persona & delegado != persona) {
  #   df <- data.frame(
  #     ID_Caso = rep(fn_nuevo_ero(eros, tipo, eros_pendientes), 2),
  #     Responsable = c("Responsable Proceso", "Delegado"),
  #     Nombre = c(lider, delegado),
  #     Aprobacion = c(1, 0),
  #     Iteracion = c(0, 0)
  #   )
  # }
  # else if(lider != persona & delegado == persona) {
  #   df <- data.frame(
  #     ID_Caso = rep(fn_nuevo_ero(eros, tipo, eros_pendientes), 2),
  #     Responsable = c("Responsable Proceso", "Delegado"),
  #     Nombre = c(lider, delegado),
  #     Aprobacion = c(0, 1),
  #     Iteracion = c(0, 0)
  #   )
  # }
  # else {
  #   df <- data.frame(
  #     ID_Caso = rep(fn_nuevo_ero(eros, tipo, eros_pendientes), 2),
  #     Responsable = c("Responsable Proceso", "Delegado"),
  #     Nombre = c(lider, delegado),
  #     Aprobacion = c(0, 0),
  #     Iteracion = c(0, 0)
  #   )
  # }
  
  return(df)
}

fn_id_sub <- function(organigrama, subproceso) {
  fila <- which(organigrama$Subproceso == subproceso)
  ID_sub <- organigrama[fila, "ID_Subproceso"]
  return(ID_sub)
}