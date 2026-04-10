# 1. Limpiar ambiente --------------------------------------------------------

rm(list = ls())

# 2. Cargamos Librerias ----------------------------------------------------------

library(AzureStor)
library(odbc)
library(dplyr)
library(DBI)
library(stringr)
library(purrr)
library(shinyWidgets)
library(shinycustomloader)
library(reactable)
library(lubridate)
library(crayon)
library(shinymanager)
library(shinyjs)
library(glue)
library(openxlsx)
library(shinyalert)
library(tidyr)
library(htmlwidgets)
library(readxl)
library(bizdays)
library(timeDate)


# Codigo ------------------------------------------------------------------


bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")


fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/Riesgos-Controles/Riesgos Inhabilitados por Subproceso 07072025.xls", fname)
riesgos_inactivos <- read_excel(fname) 

riesgos_inactivos_2 = riesgos_inactivos %>% 
  mutate(
    Modificado_clean = gsub("[()]", "", Modificado),
    Fecha_inactivacion = dmy_hm(Modificado_clean),
    ID_Riesgo = str_extract(Nombre, "^R0*([1-9][0-9]*)") %>%    # extrae con ceros
      str_replace("^R0*", ""),
    Materializado = as.character(NA),
    Tipo_Impacto = as.character(NA),
    Generador = as.character(NA),
    Prob_Ocurrencia = as.numeric(NA),
    Impacto = as.numeric(NA),
    Riesgo_Inherente = as.numeric(NA),
    Severidad = as.character(NA),
    Tratamiento = as.character(NA),
    RelacionadoCon = as.character(NA),
    Responsable_riesgo = as.character(NA),
    Fecha_creacion = as.Date(NA),
  ) %>% 
  select(Nombre, "Detalle del riesgo", "Nivel 1", "Nivel 2", "Nivel 3", Fecha_inactivacion,
         ID_Riesgo, Materializado, Tipo_Impacto, Generador, Prob_Ocurrencia, Impacto,
         Riesgo_Inherente, Severidad, Tratamiento, RelacionadoCon, Responsable_riesgo,
         Fecha_creacion) %>% 
  rename(ID_Riesgo_Subproceso = Nombre,
         Detalle = "Detalle del riesgo",
         N1 = "Nivel 1",
         N2 = "Nivel 2",
         N3 = "Nivel 3")


dbs <- c("ColtefinancieraDBpruebas","ColtefinancieraDB")
#dbs <- c("ColtefinancieraDB")

for (db in dbs) {
  
  con_pronus_dg <- dbConnect(odbc::odbc(),
                             Driver = "ODBC Driver 17 for SQL Server",
                             server = "coltefinanciera-rcp-server.database.windows.net",
                             database = paste0(db),
                             UID = 'admin_colte',
                             PWD = 'Pronus2024*',
                             timeout = 20)
  
  
  
  dbWriteTable(con_pronus_dg, 'RiesgosInactivos', riesgos_inactivos_2, append = TRUE, encoding = 'latin1')
  print(paste0("Se imprimio ", db))
}
