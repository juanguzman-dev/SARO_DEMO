generar_trimestres_choices <- function() {
  start_year <- 2025
  start_q    <- 4
  
  start_month <- c(1, 4, 7, 10)[start_q]
  start_date  <- as.Date(sprintf("%d-%02d-01", start_year, start_month))
  
  end_date    <- Sys.Date()
  end_q_start <- floor_date(end_date, "quarter")
  
  fechas_q <- seq(start_date, end_q_start, by = "quarter")
  
  values <- paste0(year(fechas_q), "-", quarter(fechas_q))        # "2025-4"
  labels <- paste0("T", quarter(fechas_q), " ", year(fechas_q))   # "T4 2025"
  
  stats::setNames(values, labels)
}

# Rango del trimestre actual (para mostrarlo en texto)
rango_trimestre_actual <- function(fecha_ref = Sys.Date()) {
  inicio <- floor_date(fecha_ref, "quarter")
  fin    <- ceiling_date(fecha_ref, "quarter") - days(1)
  list(inicio = inicio, fin = fin)
}

# Rango del trimestre actual en formato SQL (>= inicio, < fin_exclusivo)
rango_trimestre_actual_sql <- function(fecha_ref = Sys.Date()) {
  inicio   <- floor_date(fecha_ref, "quarter")
  fin_excl <- ceiling_date(fecha_ref, "quarter")
  
  list(
    inicio_sql   = format(inicio,   "%Y-%m-%d"),
    fin_excl_sql = format(fin_excl, "%Y-%m-%d")
  )
}

# Rango de un trimestre específico Año + Trimestre en formato SQL
rango_trimestre_desde_ano_q_sql <- function(ano, trimestre) {
  mes_inicio <- c(1, 4, 7, 10)[trimestre]
  inicio     <- as.Date(sprintf("%d-%02d-01", ano, mes_inicio))
  fin_excl   <- inicio %m+% months(3)   # inicio del siguiente trimestre
  
  list(
    inicio_sql   = format(inicio,   "%Y-%m-%d"),
    fin_excl_sql = format(fin_excl, "%Y-%m-%d")
  )
}