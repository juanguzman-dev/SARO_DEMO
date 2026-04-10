
# Importación de Librerias ------------------------------------------------


library(shiny)
library(AzureStor)
library(odbc)
library(dplyr)
library(DBI)
library(stringr)
library(purrr)
library(shinyWidgets)
library(shinydashboard)
library(shinycustomloader)
library(reactable)
library(lubridate)
library(crayon)
library(shinymanager)
library(shinyjs)
library(DT)
library(glue)
library(openxlsx)
library(shinyalert)
library(tidyr)
library(plotly)
library(htmlwidgets)
library(ggplot2)
library(bslib)
library(digest)
library(scales)
library(bizdays)
library(timeDate)
library(shinyBS)          
library(httr)
library(jsonlite)
library(emayili)
library(scales)
library(dplyr)
# Fecha_corte = as.Date("2025-11-30")
# Fecha_corte = as.Date("2025-10-31")


# Información Previa ------------------------------------------------------

ruta_ipc_rds <- "Coltefinanciera/SARO/Data_RCP/IPC.rds"

# ---- 1) Descargar IPC.rds desde el blob (NO actualiza, solo lee) ----
tmp_in <- tempfile(fileext = ".rds")
storage_download(cont, ruta_ipc_rds, tmp_in, overwrite = TRUE)
tabla_ipc <- readRDS(tmp_in)

# ---- 2) Usar tabla_ipc para el umbral del año del corte (mes anterior) ----
anio_objetivo <- lubridate::year(as.Date(Fecha_corte))

ultimo_valor <- tabla_ipc %>%
  dplyr::filter(Anio == anio_objetivo) %>%
  dplyr::pull(Valor)

# Si no existe el año o viene NA: toma el último Valor disponible hasta ese año
if (length(ultimo_valor) == 0 || is.na(ultimo_valor)) {
  ultimo_valor <- tabla_ipc %>%
    dplyr::filter(!is.na(Valor), Anio <= anio_objetivo) %>%
    dplyr::arrange(dplyr::desc(Anio)) %>%
    dplyr::slice(1) %>%
    dplyr::pull(Valor)
}

# Si aún así no hay nada, usa el máximo no-NA como último recurso
if (length(ultimo_valor) == 0 || is.na(ultimo_valor)) {
  ultimo_valor <- max(tabla_ipc$Valor, na.rm = TRUE)
}


tabla_eventos <- data.frame(
  Codigo = c(
    11, 12, 13, 14,
    21, 22, 23,
    31, 32, 33, 34,
    41, 42, 43, 44, 45,
    51, 52, 53,
    61, 62,
    71, 72, 73, 74, 75, 76, 77, 78
  ),
  Descripcion = c(
    "Actividades no Autorizadas",
    "Hurto y Fraude Interno",
    "Seguridad de los sistemas",
    "Otros",
    "Hurto y Fraude Externo",
    "Seguridad de los sistemas",
    "Otros",
    "Relaciones Laborales",
    "Higiene y Seguridad laboral",
    "Desigualdad y Discriminación",
    "Otros",
    "Indebida Divulgación de Información y Abuso de Confianza",
    "Prácticas Empresariales o de Mercado Improcedentes",
    "Productos inadecuados",
    "Actividades de Asesoramiento",
    "Otros",
    "Desastres naturales",
    "Otros acontecimientos",
    "Otras causas externas",
    "Sistemas",
    "Otros",
    "Recepción, Ejecución y Mantenimiento de Operaciones",
    "Seguimiento y Presentación de Informes",
    "Aceptación de Clientes y Documentación",
    "Gestión de Cuentas de Clientes",
    "Incumplimiento de la regulación vigente",
    "Acuerdos y Convenios Comerciales",
    "Proveedores",
    "Otros"
  ),
  stringsAsFactors = FALSE
)



# 1. Cálculo del Componente de Perdida ------------------------------------


# 1.1 Descargue de la tabla de Eventos ----------------------------------------


con_pronus_dg <- dbConnect(odbc::odbc(),
                           Driver = "ODBC Driver 17 for SQL Server",
                           server = "coltefinanciera-rcp-server.database.windows.net",
                           database = "ColtefinancieraDB_PRD",
                           UID = 'admin_colte',
                           PWD = 'Pronus2024*',
                           timeout = 20)

eros_pendientes = dbReadTable(con_pronus_dg, "CasosEROS")

eros_despues_noviembre2025 <- eros_pendientes %>% 
  filter(
    !(is.na(FechaRegistro) & 
        is.na(FechaRecuperacion) & 
        is.na(FechaRecuperacionOtros))
  ) %>% 
  select(ID_Caso, RON2, FechaRegistro, QBruta, FechaRecuperacion, QSeguros, FechaRecuperacionOtros, QOtros, Pneta)


fecha_inicio <- as.Date("2025-11-01")

eros_despues_noviembre20252 = eros_despues_noviembre2025 %>% 
  filter(
    (!is.na(FechaRegistro) & FechaRegistro >= fecha_inicio) |
      (!is.na(FechaRecuperacion) & FechaRecuperacion >= fecha_inicio) |
      (!is.na(FechaRecuperacionOtros) & FechaRecuperacionOtros >= fecha_inicio)
  )

eros_despues_noviembre20253 <- eros_despues_noviembre20252 %>% 
  mutate(Referencia = str_extract(ID_Caso, "\\d{4}")) %>% 
  select(Referencia, FechaRegistro, QBruta, RON2, FechaRecuperacion, QSeguros, FechaRecuperacionOtros, QOtros) %>% 
  mutate(FechaRecuperacion = coalesce(FechaRecuperacion, FechaRecuperacionOtros)) %>% 
  select(-FechaRecuperacionOtros) %>% 
  mutate(Fecha = coalesce(FechaRegistro, FechaRecuperacion)) %>% 
  filter(
    Fecha <= Fecha_corte &
      Fecha >= Fecha_corte %m-% months(60)
  ) %>%
  mutate(Referencia = as.numeric(Referencia)) %>% 
  left_join(tabla_eventos, by = c("RON2" = "Descripcion")) %>% 
  mutate(RON2 = Codigo) %>% 
  select(-Codigo)

archivo_termporal = paste0(tempfile(),'xlsx')
storage_download(cont, "Coltefinanciera/SARO/Verro/CalculoIPI/historico.xlsx", fname,overwrite=T)
eros_hasta_octubre2025 <- read_excel(fname)

eros_hasta_octubre20251 <- eros_hasta_octubre2025 %>% 
  select(
    Referencia,
    Fecha_de_registro_contable,
    Cuantia_bruta,
    Clase_de_riesgo_operacional_nivel_2,
    Fecha_de_recuperacion,
    Cuantia_recuperada_por_seguros,
    Cuantia_de_otras_recuperaciones
  ) %>%
  mutate(
    Fecha_de_registro_contable = as.Date(Fecha_de_registro_contable),
    Fecha_de_recuperacion      = as.Date(Fecha_de_recuperacion),
    Fecha = coalesce(Fecha_de_registro_contable, Fecha_de_recuperacion)
  ) %>% 
  filter(
    Fecha <= Fecha_corte &
      Fecha >= Fecha_corte %m-% months(60)
  )

colnames(eros_despues_noviembre20253) <- colnames(eros_hasta_octubre20251)
eros_totales = eros_hasta_octubre20251 %>%
  bind_rows(eros_despues_noviembre20253)


# Calculo eros totales  ---------------------------------------------------

anio_bucket <- function(fecha, fecha_corte) {
  dplyr::case_when(
    !is.na(fecha) &
      fecha >= (fecha_corte %m-% years(1) + days(1)) &
      fecha <=  fecha_corte ~ 5,
    
    !is.na(fecha) &
      fecha >= (fecha_corte %m-% years(2) + days(1)) &
      fecha <= (fecha_corte %m-% years(1)) ~ 4,
    
    !is.na(fecha) &
      fecha >= (fecha_corte %m-% years(3) + days(1)) &
      fecha <= (fecha_corte %m-% years(2)) ~ 3,
    
    !is.na(fecha) &
      fecha >= (fecha_corte %m-% years(4) + days(1)) &
      fecha <= (fecha_corte %m-% years(3)) ~ 2,
    
    !is.na(fecha) &
      fecha >= (fecha_corte %m-% years(5) + days(1)) &
      fecha <= (fecha_corte %m-% years(4)) ~ 1,
    
    TRUE ~ NA_integer_
  )
}

# ============================================================
# Buckets EXACTOS como Excel (SI.CONJUNTO con FIN.MES)
# ============================================================

anio_bucket_excel <- function(fecha, fecha_corte) {
  fc <- ceiling_date(as.Date(fecha_corte), "month") - days(1)  # fin de mes del corte
  f  <- as.Date(fecha)
  
  dplyr::case_when(
    is.na(f) ~ NA_integer_,
    f > fc ~ NA_integer_,
    f >= (fc %m-% months(12) + days(1)) ~ 5L,
    f >= (fc %m-% months(24) + days(1)) ~ 4L,
    f >= (fc %m-% months(36) + days(1)) ~ 3L,
    f >= (fc %m-% months(48) + days(1)) ~ 2L,
    f >= (fc %m-% months(60) + days(1)) ~ 1L,
    TRUE ~ NA_integer_
  )
}

eros_totales2_nuevo <- eros_totales %>%
  mutate(
    Fecha_de_registro_contable = as.Date(Fecha_de_registro_contable),
    Fecha_de_recuperacion      = as.Date(Fecha_de_recuperacion),
    
    Fecha_de_registro_contable = if_else(
      !is.na(Fecha_de_registro_contable) & Fecha_de_registro_contable <= as.Date("1901-01-01"),
      as.Date(NA), Fecha_de_registro_contable
    ),
    Fecha_de_recuperacion = if_else(
      !is.na(Fecha_de_recuperacion) & Fecha_de_recuperacion <= as.Date("1901-01-01"),
      as.Date(NA), Fecha_de_recuperacion
    ),
    
    Anio_perdida      = anio_bucket_excel(Fecha_de_registro_contable, Fecha_corte),
    Anio_recuperacion = anio_bucket_excel(Fecha_de_recuperacion,      Fecha_corte),
    
    Anio_perdida_num      = coalesce(Anio_perdida, 0L),
    Anio_recuperacion_num = coalesce(Anio_recuperacion, 0L),
    
    Ref_perdida = if_else(!is.na(Anio_perdida),
                          paste0(Referencia, "-", Anio_perdida),
                          NA_character_),
    Ref_recuperacion = if_else(!is.na(Anio_recuperacion),
                               paste0(Referencia, "-", Anio_recuperacion),
                               NA_character_),
    
    LLAVE2P = paste0(Referencia, "-", Anio_perdida_num),
    LLAVE3R = paste0(Referencia, "-", Anio_recuperacion_num),
    
    Perdida_neta =
      coalesce(Cuantia_bruta, 0) -
      coalesce(Cuantia_recuperada_por_seguros, 0) -
      coalesce(Cuantia_de_otras_recuperaciones, 0)
  )

# ------------------------------------------------------------
# Helper base R para convertir montos a numérico (robusto a . y ,)
# ------------------------------------------------------------
to_num <- function(x) {
  x <- as.character(x)
  x <- gsub("\\s", "", x)
  x <- gsub("[^0-9,\\.-]", "", x)
  has_dot   <- grepl("\\.", x)
  has_comma <- grepl(",", x)
  x[has_dot & has_comma] <- gsub("\\.", "", x[has_dot & has_comma])
  x[has_dot & has_comma] <- sub(",", ".", x[has_dot & has_comma], fixed = TRUE)
  x[!has_dot & has_comma] <- sub(",", ".", x[!has_dot & has_comma], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

# ------------------------------------------------------------
# Fecha de corte para inyectar en TODOS los DF (para filtros futuros)
# ------------------------------------------------------------
Fecha_Corte_run <- if (exists("Fecha_corte")) {
  as.Date(Fecha_corte)
} else if (exists("Fecha_Corte")) {
  as.Date(Fecha_Corte)
} else if (exists("Fecha_corte_calculo")) {
  as.Date(Fecha_corte_calculo)
} else {
  stop("No encuentro Fecha_corte / Fecha_Corte / Fecha_corte_calculo en el ambiente.")
}

# 1) DF de PÉRDIDA (agrupado por LLAVE2P)  -> monto_perdida
eros_ref_perdida <- eros_totales2_nuevo %>%
  mutate(
    LLAVE2P = as.character(LLAVE2P),
    `Año Perdida` = suppressWarnings(as.integer(sub(".*-", "", LLAVE2P))),
    Perdida_bruta = coalesce(to_num(Cuantia_bruta), 0)
  ) %>%
  group_by(LLAVE2P, `Año Perdida`) %>%
  summarise(
    monto_perdida = sum(Perdida_bruta, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Ref_Año_Perdida = LLAVE2P) %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

# 2) DF de RECUPERACIÓN (agrupado por LLAVE3R) -> monto_recuperacion
eros_ref_recuperacion <- eros_totales2_nuevo %>%
  mutate(
    LLAVE3R = as.character(LLAVE3R),
    `Año Recuperación` = suppressWarnings(as.integer(sub(".*-", "", LLAVE3R))),
    Recuperaciones = coalesce(to_num(Cuantia_recuperada_por_seguros), 0) +
      coalesce(to_num(Cuantia_de_otras_recuperaciones), 0)
  ) %>%
  group_by(LLAVE3R, `Año Recuperación`) %>%
  summarise(
    monto_recuperacion = sum(Recuperaciones, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Ref_Año_Recuperacion = LLAVE3R) %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

# Proceso de referencias unicas -------------------------------------------

extraer_anio_llave <- function(x) suppressWarnings(as.integer(sub(".*-", "", x)))
extraer_ref_llave  <- function(x) suppressWarnings(as.integer(sub("-.*$", "", x)))

eventos <- eros_ref_perdida %>%
  filter(!grepl("-0$", Ref_Año_Perdida)) %>%
  rename(eventos = Ref_Año_Perdida) %>%
  select(-`Año Perdida`) %>%
  # eros_ref_perdida ya trae Fecha_Corte; la mantenemos y la dejamos de primera
  relocate(Fecha_Corte)

recup_por_llave <- eros_ref_recuperacion %>%
  group_by(Ref_Año_Recuperacion) %>%
  summarise(`monto recuperación` = sum(monto_recuperacion, na.rm = TRUE), .groups = "drop")

eventos <- eventos %>%
  left_join(recup_por_llave, by = c("eventos" = "Ref_Año_Recuperacion")) %>%
  mutate(`monto recuperación` = coalesce(`monto recuperación`, 0))

eventos <- eventos %>%
  mutate(
    anio_perdida = extraer_anio_llave(eventos),
    anio_recuperacion = if_else(coalesce(`monto recuperación`, 0) > 0, anio_perdida, 0L)
  )

eventos <- eventos %>%
  mutate(
    NETO1 = coalesce(monto_perdida, 0) - coalesce(`monto recuperación`, 0),
    NETO2 = if_else(NETO1 <= ultimo_valor, 0, NETO1),
    a = if_else(NETO2 >= ultimo_valor, "a", "0"),
    b = {
      tmp <- if_else(coalesce(monto_perdida, 0) < ultimo_valor, "b", "0")
      if_else(a == "0" & tmp == "0", "b", tmp)
    }
  )

mes_es <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")

fecha_causa_por_llave <- eros_totales2_nuevo %>%
  mutate(LLAVE2P = paste0(Referencia, "-", coalesce(Anio_perdida, 0L))) %>%
  group_by(LLAVE2P) %>%
  summarise(
    fecha_mes = suppressWarnings(min(Fecha_de_registro_contable, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(
    fecha_mes = if_else(is.infinite(fecha_mes), as.Date(NA), as.Date(fecha_mes)),
    mes_anio = if_else(
      is.na(fecha_mes),
      NA_character_,
      paste0(mes_es[lubridate::month(fecha_mes)], "-", sprintf("%02d", lubridate::year(fecha_mes) %% 100))
    )
  ) %>%
  select(LLAVE2P, mes_anio)

eventos <- eventos %>%
  left_join(fecha_causa_por_llave, by = c("eventos" = "LLAVE2P"))

lookup_nivel2 <- eros_totales2_nuevo %>%
  mutate(
    CodigoN2 = suppressWarnings(as.integer(as.character(Clase_de_riesgo_operacional_nivel_2))),
    NIVEL2 = tabla_eventos$Descripcion[match(CodigoN2, tabla_eventos$Codigo)],
    NIVEL2 = if_else(is.na(NIVEL2), as.character(Clase_de_riesgo_operacional_nivel_2), NIVEL2)
  ) %>%
  group_by(Referencia, NIVEL2) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Referencia) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Referencia, NIVEL2)

# Añadir NIVEL2 a eventos (una sola columna)
eventos <- eventos %>%
  mutate(Referencia = extraer_ref_llave(eventos)) %>%
  left_join(lookup_nivel2, by = "Referencia") %>%
  select(-Referencia)

# Asegurar Fecha_Corte como primera columna en eventos (por si se movió)
eventos <- eventos %>% relocate(Fecha_Corte)

table2_a <- eventos %>%
  mutate(Anio_bucket = extraer_anio_llave(eventos)) %>%
  filter(a == "a") %>%
  group_by(Anio_bucket) %>%
  summarise(total_a = sum(NETO2, na.rm = TRUE), .groups = "drop") %>%
  arrange(Anio_bucket)

# A (segmentado por NIVEL2)
table2_a_base <- eventos %>%
  mutate(
    Referencia = extraer_ref_llave(eventos),
    Anio_bucket = extraer_anio_llave(eventos)
  ) %>%
  filter(a == "a") %>%
  group_by(Anio_bucket, NIVEL2) %>%
  summarise(
    BRUTA = sum(coalesce(monto_perdida, 0), na.rm = TRUE),
    RECUP = sum(coalesce(`monto recuperación`, 0), na.rm = TRUE),
    NETO  = sum(coalesce(NETO2, 0), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(tipo = "a")

# B base (NO acumulado todavía)
table2_b_base <- eventos %>%
  mutate(
    Referencia = extraer_ref_llave(eventos),
    Anio_bucket = extraer_anio_llave(eventos)
  ) %>%
  filter(a != "a") %>%
  group_by(Anio_bucket, NIVEL2) %>%
  summarise(
    BRUTA = sum(coalesce(monto_perdida, 0), na.rm = TRUE),
    RECUP = sum(coalesce(`monto recuperación`, 0), na.rm = TRUE),
    NETO  = sum(coalesce(monto_perdida, 0), na.rm = TRUE) - sum(coalesce(`monto recuperación`, 0), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(NETO = pmax(0, NETO))

# Selección de acumulables (B)
acumulables_b <- table2_b_base %>%
  filter(BRUTA >= ultimo_valor)

table2_b_base_acum <- acumulables_b %>%
  select(Anio_bucket, NIVEL2, BRUTA, RECUP, NETO) %>%
  mutate(tipo = "b")

table2_b <- acumulables_b %>%
  group_by(Anio_bucket) %>%
  summarise(total_b = sum(NETO, na.rm = TRUE), .groups = "drop") %>%
  arrange(Anio_bucket)

# ---- Unimos A y B en una sola tabla tipo imagen (ACUMULADOS por NIVEL2) ----
tabla_ab_acumulado_nivel <- bind_rows(
  # ---- A (ya viene agregado por Anio_bucket + NIVEL2) ----
  table2_a_base %>%
    transmute(
      Fecha_Corte = Fecha_Corte_run,
      tipo,
      Anio_bucket,
      NIVEL2,
      anio_acumulacion  = Anio_bucket,
      anio_perdida      = Anio_bucket,
      anio_recuperacion = if_else(RECUP > 0, Anio_bucket, 0L),
      BRUTA, RECUP, NETO
    ),
  
  # ---- B (solo acumulables; ya viene agregado por Anio_bucket + NIVEL2) ----
  table2_b_base_acum %>%
    transmute(
      Fecha_Corte = Fecha_Corte_run,
      tipo,
      Anio_bucket,
      NIVEL2,
      anio_acumulacion  = Anio_bucket,
      anio_perdida      = Anio_bucket,
      anio_recuperacion = if_else(RECUP > 0, Anio_bucket, 0L),
      BRUTA, RECUP, NETO
    )
) %>%
  arrange(tipo, Anio_bucket, NIVEL2) %>%
  mutate(
    anio_acumulacion = if_else(is.infinite(anio_acumulacion), NA_integer_, as.integer(anio_acumulacion)),
    anio_perdida     = if_else(is.infinite(anio_perdida), NA_integer_, as.integer(anio_perdida)),
    anio_recuperacion = if_else(is.infinite(anio_recuperacion), 0L, as.integer(anio_recuperacion)),
    Fecha_Corte = Fecha_Corte_run
  ) %>%
  relocate(Fecha_Corte) %>%
  arrange(tipo, anio_acumulacion, desc(NETO))

tabla_final_anual <- full_join(table2_a, table2_b, by = "Anio_bucket") %>%
  mutate(
    total_a = coalesce(total_a, 0),
    total_b = coalesce(total_b, 0),
    total_anual = total_a + total_b,
    Fecha_Corte = Fecha_Corte_run
  ) %>%
  relocate(Fecha_Corte) %>%
  arrange(Anio_bucket)

# Formatos punto para ver visualmente -------------------------------------

fmt_punto <- function(x) format(round(x, 0), big.mark = ".", decimal.mark = ",", scientific = FALSE)

tabla_ab_acumulado_nivel_v <- tabla_ab_acumulado_nivel %>%
  mutate(
    BRUTA = fmt_punto(BRUTA),
    RECUP = fmt_punto(RECUP),
    NETO  = fmt_punto(NETO)
  )

tabla_final_anual_v <- tabla_final_anual %>%
  mutate(
    total_a     = fmt_punto(total_a),
    total_b     = fmt_punto(total_b),
    total_anual = fmt_punto(total_anual)
  )

suma_5y <- sum(tabla_final_anual$total_anual, na.rm = TRUE)
promedio_5y <- suma_5y / 5
CP_nuevo <- promedio_5y * 15

C = CP_nuevo/CIN

IPI <- dplyr::case_when(
  C >= 0   & C <= 0.2 ~ 0.7,
  C > 0.2 & C <= 0.4 ~ 0.8,
  C > 0.4 & C <= 0.7 ~ 0.9,
  C > 0.7 & C <= 1.0 ~ 1.0,
  C > 1.0 & C <= 1.4 ~ 1.1,
  C > 1.4 & C <= 1.8 ~ 1.2,
  C > 1.8 & C <= 2.3 ~ 1.3,
  C > 2.3 & C <= 2.9 ~ 1.4,
  C > 2.9 & C <= 3.6 ~ 1.5,
  C > 3.6 & C <= 4.4 ~ 1.6,
  C > 4.4              ~ 1.7,
  TRUE                 ~ NA_real_
)


# DF "variables" en R (con Fecha_Corte) para guardar en bases

variables <- data.frame(
  Fecha_Corte = Fecha_Corte_run,
  Promedio5Y  = promedio_5y,
  CP          = CP_nuevo,
  C           = C,
  IPI         = IPI,
  check.names = FALSE
)

# Creación excel de reporte -----------------------------------------------

# meses_es <- c("enero","febrero","marzo","abril","mayo","junio",
#               "julio","agosto","septiembre","octubre","noviembre","diciembre")
# 
# fecha_mes_anterior <- floor_date(Sys.Date(), "month") - days(1)
# mes_anterior <- meses_es[month(fecha_mes_anterior)]
# 
# nombre_archivo <- paste0("reporte de eventos ", mes_anterior, ".xlsx")
# 
# wb <- createWorkbook()
# 
# addWorksheet(wb, "Eventos")
# writeData(wb, "Eventos", eventos, withFilter = TRUE)
# freezePane(wb, "Eventos", firstRow = TRUE)
# setColWidths(wb, "Eventos", cols = 1:ncol(eventos), widths = "auto")
# # 
# # addWorksheet(wb, "Acumulados por nivel")
# # writeData(wb, "Acumulados por nivel", tabla_ab_acumulado_nivel_v, withFilter = TRUE)
# # freezePane(wb, "Acumulados por nivel", firstRow = TRUE)
# # setColWidths(wb, "Acumulados por nivel", cols = 1:ncol(tabla_ab_acumulado_nivel_v), widths = "auto")
# # 
# # addWorksheet(wb, "Acumulados total")
# # writeData(wb, "Acumulados total", tabla_final_anual_v, withFilter = TRUE)
# # freezePane(wb, "Acumulados total", firstRow = TRUE)
# # setColWidths(wb, "Acumulados total", cols = 1:ncol(tabla_final_anual_v), widths = "auto")
# # 
# # addWorksheet(wb, "variables")
# # writeData(wb, "variables", variables, withFilter = TRUE)
# # freezePane(wb, "variables", firstRow = TRUE)
# # setColWidths(wb, "variables", cols = 1:ncol(variables), widths = "auto")
# # 
# saveWorkbook(wb, nombre_archivo, overwrite = TRUE)
# 
# file.path(getwd(), nombre_archivo)


# CREACIÓN DE HISTORICOS Y GUARDADO EN BASES ------------------------------

# 0) Fecha de corte (asegura que exista)
Fecha_Corte_run <- if (exists("Fecha_corte")) {
  as.Date(Fecha_corte)
} else if (exists("Fecha_Corte")) {
  as.Date(Fecha_Corte)
} else if (exists("Fecha_corte_calculo")) {
  as.Date(Fecha_corte_calculo)
} else {
  stop("No encuentro Fecha_corte / Fecha_Corte / Fecha_corte_calculo en el ambiente.")
}

# 1) Asegurar que TODOS los DF a historizar tengan Fecha_Corte como primera columna
#    (si ya existe, la sobreescribe para evitar inconsistencias)
eros_totales2_nuevo <- eros_totales2_nuevo %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

eventos <- eventos %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

table2_a <- table2_a %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

table2_b <- table2_b %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

tabla_ab_acumulado_nivel_v <- tabla_ab_acumulado_nivel_v %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

tabla_final_anual_v <- tabla_final_anual_v %>%
  mutate(Fecha_Corte = Fecha_Corte_run) %>%
  relocate(Fecha_Corte)

# 2) DF de variables (histórico)
df_variables <- data.frame(
  Fecha_Corte = Fecha_Corte_run,
  Promedio5Y  = promedio_5y,
  CP          = CP_nuevo,
  C           = C,
  IPI         = IPI,
  check.names = FALSE
)

# # 3) Inicializar históricos si no existen (primera corrida)
# if (!exists("eros_totales2_nuevo_historico")) eros_totales2_nuevo_historico <- eros_totales2_nuevo[0, ]
# if (!exists("eventos_historico")) eventos_historico <- eventos[0, ]
# if (!exists("table2_a_historico")) table2_a_historico <- table2_a[0, ]
# if (!exists("table2_b_historico")) table2_b_historico <- table2_b[0, ]
# if (!exists("tabla_ab_acumulado_nivel_v_historico")) tabla_ab_acumulado_nivel_v_historico <- tabla_ab_acumulado_nivel_v[0, ]
# if (!exists("tabla_final_anual_v_historico")) tabla_final_anual_v_historico <- tabla_final_anual_v[0, ]
# if (!exists("df_variables_historico")) df_variables_historico <- df_variables[0, ]

# 4) Append (bind_rows) de la corrida actual al histórico
eros_totales2_nuevo_historico <- eros_totales2_nuevo_historico %>% bind_rows(eros_totales2_nuevo)
eventos_historico <- eventos_historico %>% bind_rows(eventos)
table2_a_historico <- table2_a_historico %>% bind_rows(table2_a)
table2_b_historico <- table2_b_historico %>% bind_rows(table2_b)
tabla_ab_acumulado_nivel_v_historico <- tabla_ab_acumulado_nivel_v_historico %>% bind_rows(tabla_ab_acumulado_nivel_v)
tabla_final_anual_v_historico <- tabla_final_anual_v_historico %>% bind_rows(tabla_final_anual_v)
df_variables_historico <- df_variables_historico %>% bind_rows(df_variables)

# 5) (Opcional pero recomendado) Deduplicación por Fecha_Corte
#    Mantiene la última ocurrencia de cada Fecha_Corte (por si re-corren el mismo corte)
# keep_last_by_fc <- function(df) {
#   if (!("Fecha_Corte" %in% names(df))) return(df)
#   df %>%
#     arrange(Fecha_Corte) %>%
#     group_by(Fecha_Corte) %>%
#     slice_tail(n = 1) %>%
#     ungroup()
# }

# Nota: para tablas con múltiples filas por Fecha_Corte (eventos, eros_totales2_nuevo, tabla_ab...),
# NO aplicamos keep_last_by_fc porque perderías filas. Solo lo aplicamos a df_variables.
# df_variables_historico <- keep_last_by_fc(df_variables_historico)

# 6) Empaquetar y guardar en RDS en blob (NUEVO nombre para no pisar bases_IPI)
Cargar <- c(
  "eros_totales2_nuevo_historico",
  "eventos_historico",
  "table2_a_historico",
  "table2_b_historico",
  "tabla_ab_acumulado_nivel_v_historico",
  "tabla_final_anual_v_historico",
  "df_variables_historico"
)

bases <- list()
for (i in Cargar) {
  bases[[i]] <- get(i)
}

saveData_IPISFC <- function(bases) {
  temp_file <- tempfile()
  saveRDS(bases, file = paste0(temp_file, ".rds"))
  storage_multiupload(
    cont,
    paste0(temp_file, ".rds"),
    file.path("Coltefinanciera/SARO/Data_RCP/bases_IPISFC.rds")
  )
}

saveData_IPISFC(bases)

