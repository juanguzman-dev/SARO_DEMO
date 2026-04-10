# Función para la generación automatica de festivos 

generar_festivos_colombia_completos <- function(anios) {
  # Log al inicio
  cat(paste("[generar_festivos] Inicio - Años:", min(anios), "a", max(anios), "\n"))

  festivos <- c()

  for (anio in anios) {
    cat(paste("[generar_festivos] Procesando año:", anio, "\n"))
    pascua <- as.Date(Easter(anio))

    # Fijos
    festivos <- c(festivos, as.Date(c(
      paste0(anio, "-01-01"),  # Año Nuevo
      paste0(anio, "-05-01"),  # Día del Trabajo
      paste0(anio, "-07-20"),  # Independencia
      paste0(anio, "-08-07"),  # Batalla de Boyacá
      paste0(anio, "-12-08"),  # Inmaculada
      paste0(anio, "-12-25")   # Navidad
    )))

    # Semana Santa - La aritmética de fechas mantiene el tipo Date
    cat(paste("[generar_festivos] Procesando Semana Santa...\n"))
    cat(paste("[generar_festivos]   pascua:", pascua, "clase:", paste(class(pascua), collapse=", "), "\n"))
    jueves_santo <- pascua - 3  # R mantiene el tipo Date automáticamente
    viernes_santo <- pascua - 2
    cat(paste("[generar_festivos]   jueves_santo:", jueves_santo, "clase:", paste(class(jueves_santo), collapse=", "), "\n"))
    festivos <- c(festivos, jueves_santo, viernes_santo)

    # Trasladables por ley (al lunes siguiente si no es lunes)
    trasladables_fijos <- c("01-06", "03-19", "06-29", "08-15", "10-12", "11-01", "11-11")
    for (fecha in trasladables_fijos) {
      f <- as.Date(paste0(anio, "-", fecha))
      dias_hasta_lunes <- (8 - wday(f, week_start = 1)) %% 7
      f_lunes <- f + dias_hasta_lunes  # R mantiene el tipo Date
      festivos <- c(festivos, f_lunes)
    }

    # Festivos móviles religiosos trasladables
    fechas_movil <- c(
      pascua + 39,  # Ascensión
      pascua + 60,  # Corpus Christi
      pascua + 68   # Sagrado Corazón
    )
    for (f in fechas_movil) {
      dias_hasta_lunes <- (8 - wday(f, week_start = 1)) %% 7
      f_lunes <- f + dias_hasta_lunes  # R mantiene el tipo Date
      festivos <- c(festivos, f_lunes)
    }
  }

  # Logs antes del return
  cat(paste("[generar_festivos] Total festivos antes de procesamiento:", length(festivos), "\n"))
  cat(paste("[generar_festivos] Clase vector festivos:", paste(class(festivos), collapse = ", "), "\n"))
  cat(paste("[generar_festivos] Tipo festivos:", typeof(festivos), "\n"))
  cat(paste("[generar_festivos] Tiene numeric?:", any(sapply(festivos, is.numeric)), "\n"))
  cat(paste("[generar_festivos] Sample festivos (primeros 5):", paste(head(festivos, 5), collapse = ", "), "\n"))

  cat("[generar_festivos] Ejecutando sort y unique...\n")
  # No necesitamos convertir de nuevo porque ya todos son Date
  resultado_final <- sort(unique(festivos))
  cat(paste("[generar_festivos] Festivos finales:", length(resultado_final), "festivos\n"))
  cat(paste("[generar_festivos] Clase final:", paste(class(resultado_final), collapse = ", "), "\n"))
  cat(paste("[generar_festivos] Primeros 3:", paste(head(resultado_final, 3), collapse = ", "), "\n"))

  return(resultado_final)
}




# Notificaciones ----------------------------------------------------------

fn_correos <- function(id) {
  
  casos_activos = dbReadTable(con_pronus_dg, "Gestor")
  nombres = casos_activos %>% 
    filter(ID_Caso == id) %>% 
    filter(Nombre != 'Coordinador Riesgo Operacional') %>% 
    pull(Nombre)
  
  correo <- organigramaCOLTE %>% 
    mutate(NOMBRE = toupper(NOMBRE))
  
  correo1 = correo %>% 
    filter(NOMBRE == toupper(nombres[1])) %>% 
    pull(CORREO) %>% 
    trimws()
  correo2 = correo %>% 
    filter(NOMBRE == toupper(nombres[2])) %>% 
    pull(CORREO) %>% 
    trimws()
  correo_director <- organigramaSARO %>% 
    filter(DIRECTOR == 1) %>% 
    pull(CORREO) %>% 
    trimws()
  
  return(list(correo1 = correo1, correo2 = correo2, director = correo_director))
}
