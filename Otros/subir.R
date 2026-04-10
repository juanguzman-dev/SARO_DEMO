rm(list = ls())

library(readxl)
library(DBI)
library(dplyr)
library(AzureStor)
library(openxlsx)
library(lubridate)


bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases.rds",fname,overwrite=T)
bases=readRDS(fname)
list2env(bases,envir = .GlobalEnv)


fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/Seguimiento_Eventos/Matriz de seguimiento a eventos 13-05-2025.xlsx", fname)
seguimiento_anterior <- read_excel(fname, skip = 3) %>% 
  select(-`...3`) %>% 
  rename(ID = "NÚMERO EVENTO",
         NOTIFICADO = "EVENTO NOTIFICADO A CONTABILIDAD",
         TIPO_INFO = "TIPO DE INFORMACIÓN",
         MOTIVO_CIERRE = "MOTIVO CIERRE") %>% 
  mutate(ID = as.numeric(ID))

fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/EROS historicos/EROS 09.05.2025.xlsx", fname)
Tipo_id <- read_excel(fname)

Tipo_id <- Tipo_id[-c(1,1), ]
colnames(Tipo_id) <- Tipo_id[1, ]
Tipo_id <- Tipo_id[-1, ]

Tipo_id = Tipo_id %>% 
  select(`NUMERO DEL REGISTRO`, `TIPO DE CASO`, `GESTOR DEL CASO`) %>% 
  rename(ID = `NUMERO DEL REGISTRO`) %>% 
  group_by(ID) %>% 
  slice(1) %>% 
  mutate(ID = as.numeric(ID))

faltantes <- seguimiento_anterior %>%
  anti_join(Tipo_id, by = "ID")


seguimiento_anterior <- seguimiento_anterior %>% 
  left_join(Tipo_id %>% select("ID", "TIPO DE CASO"), by = 'ID') %>% 
  mutate(ID_sin = ID,
         ID = paste0("CE-", ID, "-", `TIPO DE CASO`))

# seguimiento_anterior2 <- seguimiento_anterior %>% 
#   select(-`TIPO DE CASO`, -ID_sin) %>% 
#   rename(ID_Caso = ID,
#          FechaReportado = FECHA,
#          Estado = ESTADO,
#          Seguimiento = SEGUIMIENTO,
#          Notificado = NOTIFICADO,
#          Usuario = USUARIO,
#          Tipo_info = TIPO_INFO,
#          Motivo_cierre = MOTIVO_CIERRE) %>% 
#   mutate(ID_Caso = gsub("[^0-9]", "", ID_Caso))
# 
# dbs <- c("ColtefinancieraDB","ColtefinancieraDBpruebas", "ColtefinancieraDB")
# 
# for (db in dbs) {
#   con_pronus_dg <- dbConnect(odbc::odbc(),
#                              Driver = "ODBC Driver 17 for SQL Server",
#                              server = "coltefinanciera-rcp-server.database.windows.net",
#                              database = paste0(db),
#                              UID = 'admin_colte',
#                              PWD = 'Pronus2024*',
#                              timeout = 20)
#   
#   #dbExecute(con_pronus_dg, "DELETE FROM SeguimientoEROS;")
#   #dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_anterior2, append = TRUE, encoding = 'latin1')
#   print(paste0("Se imprimio ", db))
# }

# Prueba 2, crear tabla de SQL para guardar la info vieja e ir guardando lo nuevo en este formato


# ESTE NO FUNCIONO YA QUE CAMBIAN LOS ESTADOS NO ES EXACTAMENTE IGUAL
# Prueba 1 no migrar la tabla completa a CasosEROS sino solo los finalizados y tener esta tabla constante
# y mover lo que se haga de CasosEROS en e futuro al formato de esta tabla y hacer bind rows


fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/EROS historicos/EROS 09.05.2025.xlsx", fname)
Tipo_id <- read_excel(fname)

Tipo_id <- Tipo_id[-c(1,1), ]
colnames(Tipo_id) <- Tipo_id[1, ]
Tipo_id <- Tipo_id[-1, ]

Tipo_id <- Tipo_id %>% 
  rename(ID = `NUMERO DEL REGISTRO`) %>% 
  mutate(ID = trimws(ID)) %>%
  mutate(ID = as.numeric(ID)) %>%
  group_by(ID) %>% 
  slice(1) %>% 
  mutate(ID = as.numeric(ID))




seguimiento_anterior3 <- seguimiento_anterior %>% 
  #filter(ESTADO %in% c('Cerrado', 'Reportado', 'Asignado', 'En estudio', 'Finalizado')) %>% 
  filter(ESTADO %in% c('Reportado', 'Finalizado', 'Cerrado')) %>% 
  #filter(ESTADO %in% c('Finalizado', 'Cerrado')) %>% 
  mutate(ID_sin = as.numeric(ID_sin)) %>% 
  left_join(Tipo_id, by = c('ID_sin' = 'ID')) %>% 
  mutate(
    FechaI = as.numeric(`FECHA DE INICIO`),
    FechaF = as.numeric(`FECHA DE FINALIZACIÓN`),
    FechaD = as.numeric(`FECHA DE DESCUBRIMIENTO`),
    FechaReportado = as.POSIXct(as.numeric(`FECHA DE REGISTRO EN LA MATRIZ`)*86400,origin = "1899-12-30", tz = "UTC"),
    # FechaReportado = FECHA,
    FechaRegistro = as.numeric(`FECHA CONTABLE`),
    FechaRecuperacion = as.numeric(`FECHA RECUPERACION POR SEGUROS`),
    FechaRecuperacionOtros = as.numeric(`FECHA OTRAS RECUPERACIONES`),
  ) %>% 
  mutate(
    FechaI = as.POSIXct(FechaI * 86400, origin = "1899-12-30", tz = "UTC") + hours(5),
    FechaF = as.POSIXct(FechaF * 86400, origin = "1899-12-30", tz = "UTC") + hours(5),
    FechaD = as.POSIXct(FechaD * 86400, origin = "1899-12-30", tz = "UTC") + hours(5),
    FechaReportado = FechaReportado + hours(5),
    FechaRegistro = as.POSIXct(FechaRegistro * 86400, origin = "1899-12-30", tz = "UTC"),
    FechaRecuperacion = as.POSIXct(FechaRecuperacion * 86400, origin = "1899-12-30", tz = "UTC"),
    FechaRecuperacionOtros = as.POSIXct(FechaRecuperacionOtros * 86400, origin = "1899-12-30", tz = "UTC"),
    ID_Subproceso = sub(".*(PR-.*)", "\\1", `CÓDIGO DEL RIESGO`)
  ) %>% 
  rename(RON1 = "NIVEL 1",
         RON2 = "NIVEL 2",
         RON3 = "NIVEL 3",
         Linea1 = "LÍNEA OPERATIVA NIVEL 1",
         Linea2 = "LÍNEA OPERATIVA NIVEL 2",
         Descripcion_Ero = "EVENTO DE RIESGO ASOCIADO",
         Producto = PRODUCTO,
         TipoPerdida = "TIPO PÉRDIDA",
         Divisa = "DIVISA",
         QBruta = "CUANTÍA BRUTA",
         QSeguros = "CUANTÍA RECUPERADO POR SEGUROS",
         QOtros = "CUANTÍA DE OTRAS RECUPERACIONES",
         RTotal = "CUANTÍA TOTAL RECUPERADA",
         Prioridad = PRIORIDAD,
         Area = "ÁREA RELACIONADA",
         Canal = CANAL,
         Riesgo = "CÓDIGO DEL RIESGO",
         CuentaPUCperdida = "CUENTA PUC MONTO PÉRDIDA",
         CuentaPUCseguros = "CUENTA PUC MONTO RECUPERADO POR SEGUROS",
         CuentaPUCotros = "CUENTA PUC MONTO RECUPERADO",
         GestorCaso = "GESTOR DEL CASO",
         Usuario = "USUARIO",
         Estado = "ESTADO.x",
         ID_Caso = ID,
         Tipo = "TIPO DE CASO.x",
         Municipio = "ZONA GEOGRÁFICA"
         ) %>% 
  mutate(
    QSeguros = as.numeric(QSeguros),
    QOtros = as.numeric(QOtros),
    QBruta = as.numeric(QBruta),
    QSeguros = ifelse(is.na(QSeguros), 0, QSeguros),
    QOtros = ifelse(is.na(QOtros), 0, QOtros),
    QBruta = ifelse(is.na(QBruta), 0, QBruta)
  ) %>%
  group_by(ID_Caso) %>% 
  mutate(
    QBruta = if_else(row_number() == 1, QBruta, 0),
    QSeguros = if_else(row_number() == 1, QSeguros, 0),
    QOtros = if_else(row_number() == 1, QOtros, 0),
    RTotal = if_else(row_number() == 1, QSeguros + QOtros, 0),
    Pneta = if_else(row_number() == 1, QBruta - RTotal, 0),
    
    Divisa = if_else(row_number() == 1 & QBruta > 0, "PESOS", NA),
    Divisa_seguros = if_else(row_number() == 1 & QSeguros > 0, "PESOS", NA),
    Divisa_otros = if_else(row_number() == 1 & QOtros > 0, "PESOS", NA),
    
    FechaRegistro = if_else(row_number() == 1, as.Date(FechaRegistro), as.Date(NA)),
    FechaRecuperacion = if_else(row_number() == 1, as.Date(FechaRecuperacion), as.Date(NA)),
    FechaRecuperacionOtros = if_else(row_number() == 1, as.Date(FechaRecuperacionOtros), as.Date(NA)),
    
    CuentaPUCperdida = if_else(row_number() == 1, CuentaPUCperdida, NA),
    CuentaPUCseguros = if_else(row_number() == 1, CuentaPUCseguros, NA),
    CuentaPUCotros = if_else(row_number() == 1, CuentaPUCotros, NA),
    
    TipoPerdida = if_else(row_number() == 1, TipoPerdida, NA),
    Recup = if_else(row_number() == 1 & RTotal > 0, "Si", "No"),
    Iteracion = row_number()
  ) %>% 
  ungroup() %>% 
  left_join(catalogo_sacE %>% 
              select("Nombre.Municipio", "Nombre.Departamento"), by = c("Municipio" = "Nombre.Municipio")) %>% 
  rename(Departamento = "Nombre.Departamento") %>% 
  select(ID_Caso, Tipo, FechaI, FechaF, FechaD, RON1, RON2, RON3, Linea1, Linea2,
         ID_Subproceso, Descripcion_Ero, Producto, TipoPerdida, FechaRegistro,
         Divisa, QBruta, Recup, FechaRecuperacion, QSeguros, QOtros, RTotal,
         Pneta, Iteracion, Departamento, Municipio, Prioridad, Area, Canal, Riesgo,
         CuentaPUCperdida, Divisa_seguros, CuentaPUCseguros, FechaRecuperacionOtros,
         Divisa_otros, CuentaPUCotros, GestorCaso, Usuario, Estado, FechaReportado) %>% 
  rename(
    Proceso = 'ID_Subproceso'
  )

ids_faltantes <- setdiff(seguimiento_anterior$ID, seguimiento_anterior3$ID_Caso)

# Verlos únicos
unique(ids_faltantes)

# fechas_a_forzar <- c("FechaI", "FechaF", "FechaD", "FechaRegistro",
#                      "FechaRecuperacion", "FechaRecuperacionOtros", "FechaReportado")
# 
# seguimiento_anterior3[fechas_a_forzar] <- lapply(seguimiento_anterior3[fechas_a_forzar], function(x) as.Date(x))


# Subir -------------------------------------------------------------------

# SI SE VA A SUBIR AGREGARLE 5 HORAS MÁS A LAS FECHAS PARA QUE QUEDE EN UTC
# UPDATE HistoriaColteEROS
# SET FechaI = DATEADD(HOUR, 5, FechaI),
# FechaF = DATEADD(HOUR, 5, FechaF),
# FechaD = DATEADD(HOUR, 5, FechaD),
# FechaReportado = DATEADD(HOUR, 5, FechaReportado);


dbs <- c("ColtefinancieraDB","ColtefinancieraDBpruebas", "ColtefinancieraDB_PRD")

for (db in dbs) {
  con_pronus_dg <- dbConnect(odbc::odbc(),
                             Driver = "ODBC Driver 17 for SQL Server",
                             server = "coltefinanciera-rcp-server.database.windows.net",
                             database = paste0(db),
                             UID = 'admin_colte',
                             PWD = 'Pronus2024*',
                             timeout = 20)
  
  # Detectar columnas tipo character
  campos_texto <- names(seguimiento_anterior3)[sapply(seguimiento_anterior3, is.character)]
  
  # Asignar VARCHAR(500) a cada columna de texto
  field_types <- setNames(rep("VARCHAR(MAX)", length(campos_texto)), campos_texto)
  
  dbWriteTable(con_pronus_dg, 'HistoriaColteEROS', seguimiento_anterior3, overwrite = TRUE, field.types = field_types)
  print(paste0("Se imprimio ", db))
}


# Riesgos-Controles Inactivos ---------------------------------------------




rm(list = ls())




library(readxl)
library(rio)
library(odbc)
library(DBI)
library(tidyr)
library(stringr)
library(dplyr)
library(AzureStor)
library(lubridate)
library(readr)

bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")

fname <- paste0(tempfile(),'.rds')
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases.rds",fname,overwrite=T)
bases = readRDS(fname)
list2env(bases,envir = .GlobalEnv)


## Riesgos -----------------------------------------------------------------


fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Info Colte/Riesgos-controles_inactivos/Riesgos y controles inactivos manuales 14-11-2025.xlsx",fname,overwrite=T)
riesgos_inactivos <- read_excel(fname, sheet = 1)

riesgos_inactivos_limpio <- riesgos_inactivos %>% 
  mutate(
    Materializado = as.character(NA)
  ) %>% 
  select(ID_Riesgo_Subproceso = "ID_Riesgo",
         Detalle,
         N1 = "Nivel 1",
         N2 = "Nivel 2",
         N3 = "Nivel 3",
         Fecha_inactivacion,
         ID_Riesgo = "ID_Riesgo_Subproceso",
         Materializado,
         Tipo_Impacto,
         Generador = "Agente Generador",
         Prob_Ocurrencia = "Probabilidad Inherente",
         Impacto = "Impacto Inherente",
         Riesgo_Inherente = "Riesgo_Inherente",
         Severidad = "Severidad Inherente",
         Tratamiento = "Tratamiento",
         RelacionadoCon = "Relacionado Con",
         Responsable_riesgo = "Responsable_riesgo",
         Fecha_creacion = "Fecha_creacion") %>% 
  mutate(Fecha_creacion = Fecha_creacion + hours(5),
         Fecha_inactivacion = Fecha_inactivacion + hours(5)) %>% 
  distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)



## Riesgos Viejos ----------------------------------------------------------

determinar_tratamiento <- function(probabilidad, impacto) {

    tratamientos <- list(
      c("A", "A", "Pv", "Pv, Pt", "T, Pv, Pt"),
      c("A", "A", "Pv", "T, Pv, Pt", "T, Pv, Pt"),
      c("A", "Pv, Pt", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt"),
      c("Pv", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt", "E, Pv, Pt"),
      c("Pv", "Pv, Pt", "T, Pv, Pt", "E, Pv, Pt", "E, Pv, Pt")
    )
    
    # Obtener el tratamiento correspondiente
    tratamiento <- tratamientos[[probabilidad]][impacto]
    return(tratamiento)

}
determinar_tratamiento_vec <- Vectorize(determinar_tratamiento)

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Info Colte/Riesgos-controles_inactivos/Riesgos y controles por separado inhabilitado 02-09-2025.xlsx",fname,overwrite=T)
riesgos_inactivos_aplicativo <- read_excel(fname, sheet = 1)

riesgos_inactivos_aplicativo <- riesgos_inactivos_aplicativo %>% 
  dplyr::select(
    4, 5, 7, 8, 9, 23, 1,
    10, 12, 13, 14, 15, 16,
    11, 6, 22
  ) %>% 
  mutate(Materializado = NA) %>% 
  relocate(Materializado, .after = 7) %>% 
  mutate(Tratamiento = determinar_tratamiento_vec(`POSIBILIDAD DE OCURRENCIA`, IMPACTO)) %>% 
  relocate(Tratamiento, .after = 14) %>% 
  mutate(Tratamiento = as.character(Tratamiento)) 

nombres_correctos <- colnames(riesgos_inactivos_limpio) 

# 2. Asignar esos nombres al df inactivo del aplicativo
colnames(riesgos_inactivos_aplicativo) <- nombres_correctos



riesgos_inactivos_aplicativo = riesgos_inactivos_aplicativo %>% 
  mutate(Fecha_creacion = Fecha_creacion + hours(5),
         Fecha_inactivacion = Fecha_inactivacion + hours(5)) %>% 
  distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)
  
# 3. Unir ambos dataframes
riesgos_inactivos_unidos <- dplyr::bind_rows(
  riesgos_inactivos_limpio,
  riesgos_inactivos_aplicativo
)


riesgos_inactivos_unidos = riesgos_inactivos_unidos %>% 
  filter(!is.na(Impacto)) %>% 
  distinct(ID_Riesgo_Subproceso, .keep_all = TRUE)


# Controles -----------------------------------------------------------------



storage_download(cont,"Coltefinanciera/SARO/Info Colte/Riesgos-controles_inactivos/Riesgos y controles inactivos manuales 14-11-2025.xlsx",fname,overwrite=T)
controles_inactivos <- read_excel(fname, sheet = 2)
# 
# storage_download(cont,"Coltefinanciera/SARO/Info Colte/Riesgos-controles_inactivos/Riesgos y controles inhabilitados 14-08-25.xlsx",fname,overwrite=T)
# controles_inactivos_long <- read_excel(fname)



## Controles Nuevos --------------------------------------------------------



controles_inactivos_limpio <- controles_inactivos %>% 
  distinct(ID_Control, .keep_all = TRUE) %>% 
  # left_join(
  #   controles_inactivos_long %>% 
  #     select(`CÓDIGO DEL RIESGO POR SUBPROCESO`, 
  #            `CÓDIGO DEL CONTROL`, `MITIGACIÓN POSIBILIDAD DE OCURRENCIA`,
  #            `MITIGACIÓN IMPACTO`),
  #   by = "CÓDIGO DEL CONTROL"
  # ) %>% 
  mutate(Responsable_control = as.character(NA)) %>% 
  select(ID_Control,
         Nombre_Control,
         Detalle_Control,
         Clase_Control = "Clase Control",
         Tipo_Control = "Tipo Control",
         Doc_Control = "Documentación Control",
         Resp_Control = "Responsable Control",
         Complejidad_Control = "Complejidad Control",
         Autoev_Control = "Autoevaluación Control",
         Evidencia_Aplicacion = "Evidencia Aplicación",
         ID_Riesgo_Subproceso = "ID_Riesgo_Subproceso",
         Mitigacion_Ocurrencia = "Mitigacion_Ocurrencia",
         Mitigacion_Impacto = "Mitigacion_Impacto",
         Responsable_control = Responsable_control,
         Fecha_inactivacion = "Fecha_inactivacion",
         Fecha_creacion = "Fecha_creacion"
  ) %>%
  mutate(Autoev_Control= case_when(Autoev_Control == "Se hace frecuentemente" ~ "Frecuente",
                   Autoev_Control == "Autoevaluación continua" ~ "Continua",
                   TRUE ~ "No se hace"),
         Evidencia_Aplicacion = case_when(Evidencia_Aplicacion == "Evidencia conservada" ~ "Conservada",
                   Evidencia_Aplicacion == "Evidencia no conservada" ~ "No conservada",
                   TRUE ~ "No se deja evidencia")) %>% 
  mutate(Fecha_creacion = Fecha_creacion + hours(5),
         Fecha_inactivacion = Fecha_inactivacion + hours(5),
         Nombre_Control = ifelse(
           Nombre_Control == 'NULL', as.character(NA), Nombre_Control
         ),
         ID_Riesgo_Subproceso = ifelse(
           ID_Riesgo_Subproceso %in% riesgos_inactivos_limpio$ID_Riesgo_Subproceso, 
           ID_Riesgo_Subproceso,
           as.character(NA)
         ))



## Controles Viejitos ------------------------------------------------------



fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Info Colte/Riesgos-controles_inactivos/Riesgos y controles por separado inhabilitado 02-09-2025.xlsx",fname,overwrite=T)
controles_inactivos_aplicativo <- read_excel(fname, sheet = 2)

controles_inactivos_aplicativo <- controles_inactivos_aplicativo %>% 
  dplyr::select(
    1, 2, 3, 4, 6, 8, 10, 12, 14, 16, 18, 20, 19
  ) %>% 
  mutate(ID_Riesgo_Subproceso = NA) %>% 
  relocate(ID_Riesgo_Subproceso, .after = 10) %>% 
  mutate(Mitigacion_Ocurrencia = 0,
         Mitigacion_Impacto = 0) %>% 
  relocate(Mitigacion_Ocurrencia, .after = 11) %>% 
  relocate(Mitigacion_Impacto, .after = 12) %>% 
  mutate(Responsable_Control = NA) %>% 
  relocate(Responsable_Control, .after = 13) %>% 
  select(-`CALIFICACIÓN DEL DISEÑO`)
  
nombres_correctos <- colnames(controles_inactivos_limpio)

# 2. Asignar esos nombres al df inactivo del aplicativo
colnames(controles_inactivos_aplicativo) <- nombres_correctos  
  


controles_inactivos_aplicativo = controles_inactivos_aplicativo %>% 
  mutate(Autoev_Control= case_when(Autoev_Control == "Se hace frecuentemente" ~ "Frecuente",
                                   Autoev_Control == "Autoevaluación continua" ~ "Continua",
                                   TRUE ~ "No se hace"),
         Evidencia_Aplicacion = case_when(Evidencia_Aplicacion == "Evidencia conservada" ~ "Conservada",
                                          Evidencia_Aplicacion == "Evidencia no conservada" ~ "No conservada",
                                          TRUE ~ "No se deja evidencia")) %>% 
  mutate(Fecha_creacion = Fecha_creacion + hours(5),
         Fecha_inactivacion = Fecha_inactivacion + hours(5),
         Nombre_Control = ifelse(
           Nombre_Control == 'NULL', as.character(NA), Nombre_Control
         ))
  
controles_inactivos_unidos <- dplyr::bind_rows(
  controles_inactivos_limpio,
  controles_inactivos_aplicativo
)


controles_inactivos_unidos = controles_inactivos_unidos %>% 
  filter(!is.na(Tipo_Control))
# Subida Riesgos y Controles------------------------------------------------------------------



dbs <- c("ColtefinancieraDB_PRD")
dbs <- c("ColtefinancieraDB","ColtefinancieraDBpruebas", "ColtefinancieraDB_PRD")

for (db in dbs) {
  con_pronus_dg <- dbConnect(odbc::odbc(),
                             Driver = "ODBC Driver 17 for SQL Server",
                             server = "coltefinanciera-rcp-server.database.windows.net",
                             database = paste0(db),
                             UID = 'admin_colte',
                             PWD = 'Pronus2024*',
                             timeout = 20)
  # 
  dbExecute(con_pronus_dg, "DELETE FROM dbo.RiesgosInactivos;")
  dbExecute(con_pronus_dg, "DELETE FROM dbo.ControlesInactivos;")
  
  dbWriteTable(con_pronus_dg, 'RiesgosInactivos', riesgos_inactivos_unidos, append = T)
  dbWriteTable(con_pronus_dg, 'ControlesInactivos', controles_inactivos_unidos, append = T)
  print(paste0("Se imprimio ", db))
}
