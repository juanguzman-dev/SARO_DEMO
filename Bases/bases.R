
# Limpieza de área de trabajo ---------------------------------------------

rm(list = ls())

# Librerías ---------------------------------------------------------------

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
#library(timetk)

options(scipen = 999)

# Verro -------------------------------------------------------------------


bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")

fname <- paste0(tempfile(),'.rds')
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases.rds",fname,overwrite=T)
bases = readRDS(fname)
list2env(bases,envir = .GlobalEnv)

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases_IPI.rds",fname,overwrite=T)
bases=readRDS(fname)
list2env(bases,envir = .GlobalEnv)

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases_IPISFC.rds",fname,overwrite=T)
bases=readRDS(fname)
list2env(bases,envir = .GlobalEnv)

# Ejemplo '2025-mes anterior-01' 
#FECHA_CORTE_VERRO = floor_date(Sys.Date() %m-% months(1), unit = "month")   # Se automatizo

# hoy <- as.Date(format(Sys.Date(), "%Y-%m-01")) - 1

hoy <- Sys.Date()
# hoy = as.Date("2025-11-30")
# hoy = as.Date("2025-11-30")
primer_dia_mes_actual <- as.Date(format(hoy, "%Y-%m-01"))

Fecha_corte = primer_dia_mes_actual - days(1)

fecha_corte = Fecha_corte

mes_abb <- toupper(gsub("\\.", "", format(Fecha_corte, "%b")))
anio    <- format(Fecha_corte, "%Y")       
mes_anio <- paste0(mes_abb, anio)              
NOMBRE_ARCHIVO_VERRO <- paste0(
  "Coltefinanciera/SARO/Mayores/",
  "LIBRO MAYOR ENERO 2020-",
  mes_anio,
  ".xlsx"
)


NOMBRE_ARCHIVO_VERRO

source(file = 'Bases/VerRo/Verro Version Sergio.R')
source(file = 'Bases/Tablas normativa/tabla_norma.R')

# Otros inputs ------------------------------------------------------------



storage_download(cont,"Coltefinanciera/SARO/Divipola/divi.csv",fname,overwrite=T)
divi <- read.csv(fname)

storage_download(cont,"Coltefinanciera/SARO/CuentasContables/cuentas_corregidas.xlsx",fname,overwrite=T)
cuentas_contables <- read_excel(fname)

storage_download(cont,"Coltefinanciera/SARO/Campos_api/campos_estandar.xlsx",fname,overwrite=T)
campos_estandar <- read_excel(fname)

storage_download(cont,"Coltefinanciera/SARO/Campos_api/Catalogos.xlsx",fname,overwrite=T)
catalogo_sacE <- read_excel(fname, sheet = 2)

storage_download(cont,"Coltefinanciera/SARO/People_soft/CONSULTA IFRS-MARZO 2025.xlsx",fname,overwrite=T)
conciliacion_soft <- read_excel(fname) %>% 
  filter(str_detect(`Descr Línea`, "^[0-9]+-")) %>%   # Solo valores que comienzan con número-
  mutate(ID = str_extract(`Descr Línea`, "^[0-9]+")) %>% 
  select("Nº Línea", Cuenta, Moneda, Impte, Ref,
         "Descr Línea", "Tipo Doc", UN, Asiento, 
         "F Asnto", Año, Periodo, Contab, Orig,
         "F Contzn", Usuario, ID
  ) 

df_mayores = df_mayores_arreglado

Cargar=c('df_verro', 'divi', 'cuentas_contables', 'campos_estandar','lineas_negocio', 'catalogo_sacE', 'df_mayores', 
         'conciliacion_soft')

bases=list()
for (i in Cargar) {
  bases[[i]]=get(i)
}

saveData <- function(bases) { # Se puede improvisar esta seccion del codigo
  temp_file = tempfile()
  saveRDS(bases, file = paste0(temp_file,'.rds'))
  storage_multiupload(cont,paste0(temp_file,'.rds'), file.path("Coltefinanciera/SARO/Data_RCP/bases.rds"))
}

saveData(bases)
  