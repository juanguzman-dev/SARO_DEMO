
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

# Fecha_corte = as.Date("2025-11-30")
# Fecha_corte = as.Date("2025-10-31")


# Información Previa ------------------------------------------------------



tabla_ipc <- data.frame(
  Anio = c(2021,2022, 2023, 2024, 2025, 2026),
  IPC = c(0.0562,0.1312, 0.0928, 0.0520, 0.0510, NA),
  Valor = c(20000000, 22624000, 24723507, 26009130, 27335595, NA)
)

ultimo_valor = max(tabla_ipc$Valor, na.rm = T)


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



##2da pregunta: Deberían estar solo los EROS finalizados o tambien los no finalizados?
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
# 
eros_totales = eros_hasta_octubre20251 %>%
  bind_rows(eros_despues_noviembre20253)



eros_totales2 <- eros_totales %>% 
  mutate(
    Año = case_when(
      Fecha >= (Fecha_corte %m-% years(1) + days(1)) &
        Fecha <=  Fecha_corte ~ 5,
      
      Fecha >= (Fecha_corte %m-% years(2) + days(1)) &
        Fecha <= (Fecha_corte %m-% years(1)) ~ 4,
      
      Fecha >= (Fecha_corte %m-% years(3) + days(1)) &
        Fecha <= (Fecha_corte %m-% years(2)) ~ 3,
      
      Fecha >= (Fecha_corte %m-% years(4) + days(1)) &
        Fecha <= (Fecha_corte %m-% years(3)) ~ 2,
      
      Fecha >= (Fecha_corte %m-% years(5) + days(1)) &
        Fecha <= (Fecha_corte %m-% years(4)) ~ 1,
      
      TRUE ~ NA_integer_
    )
  ) %>% 
  mutate(
    Perdida_neta =
      coalesce(Cuantia_bruta, 0) -
      coalesce(Cuantia_recuperada_por_seguros, 0) -
      coalesce(Cuantia_de_otras_recuperaciones, 0)
  )




componente_a_preliminar  <- eros_totales2 %>% 
  group_by(Referencia, Año) %>% 
  summarise(Perdida_neta = sum(Perdida_neta, na.rm = T)) %>% 
  filter(Perdida_neta >= ultimo_valor) %>% 
  ungroup()


componente_a = componente_a_preliminar %>% 
  group_by(Año) %>% 
  summarise(Perdida_año = sum(Perdida_neta, na.rm = T))


#1.3  Componente perdida b ----------------------------------------------------

componente_b_preliminar <- eros_totales2 %>% 
  filter(!(Referencia %in% componente_a_preliminar$Referencia))  




componente_b_preliminar2 = componente_b_preliminar %>% 
  group_by(Año, Clase_de_riesgo_operacional_nivel_2) %>% 
  summarise(Perdida_año = sum(Cuantia_bruta, na.rm = T)) %>% 
  filter(Perdida_año >= ultimo_valor)

componente_b = componente_b_preliminar2  %>% 
  group_by(Año) %>% 
  summarise(Perdida_año_b = sum(Perdida_año, na.rm = T))




# Suma componentes a y b --------------------------------------------------

componente_total <- componente_a %>% 
  full_join(componente_b, by = "Año") %>% 
  mutate(
    perdida_a_b = coalesce(Perdida_año, 0) + coalesce(Perdida_año_b, 0)
  )


suma_perdida_completa = sum(componente_total$perdida_a_b, na.rm = T)

promedio_perdida = suma_perdida_completa/5

CP = promedio_perdida*15

C = CP/CIN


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






## Base Completa de los Eros

eros_totales2 = eros_totales2 %>% 
  mutate(fecha_corte = Fecha_corte) %>% 
  select(Referencia,Clase_de_riesgo_operacional_nivel_2, Fecha, Cuantia_bruta,
         Cuantia_recuperada_por_seguros, Cuantia_de_otras_recuperaciones, Año, Perdida_neta, fecha_corte)

componente_a_preliminar = componente_a_preliminar %>% 
  mutate(fecha_corte = fecha_corte)

componente_b_preliminar2 = componente_b_preliminar2 %>% 
  mutate(fecha_corte = fecha_corte)


componente_total = componente_total %>% 
  mutate(fecha_corte = fecha_corte)

df_promedio_perdida <- data.frame(
  promedio_perdida = promedio_perdida,
  Fecha_corte = as.Date(Fecha_corte)
)

df_CP <- data.frame(
  CP = CP,
  Fecha_corte = as.Date(Fecha_corte)
)

df_C = data.frame(
  C = C,
  Fecha_corte = as.Date(Fecha_corte)
)

df_IPI = data.frame(
  IPI = IPI,
  Fecha_corte = as.Date(Fecha_corte)
)

fecha_corte = Fecha_corte

# Construcción del Histórico ----------------------------------------------


eros_totales2_historico = eros_totales2_historico %>% 
  bind_rows(eros_totales2)

componente_a_preliminar_historico = componente_a_preliminar_historico %>% 
  bind_rows(componente_a_preliminar)

componente_b_preliminar2_historico = componente_b_preliminar2_historico %>% 
  bind_rows(componente_b_preliminar2)

componente_total_historico = componente_total_historico %>% 
  bind_rows(componente_total)

df_promedio_perdida_historico = df_promedio_perdida_historico %>% 
  bind_rows(df_promedio_perdida)

df_CP_historico = df_CP_historico %>% 
  bind_rows(df_CP)

df_C_historico = df_C_historico %>% 
  bind_rows(df_C)

df_IPI_historico = df_IPI_historico %>% 
  bind_rows(df_IPI)


Cargar=c('eros_totales2_historico', 'componente_a_preliminar_historico', 'componente_b_preliminar2_historico', 'componente_total_historico', 'df_promedio_perdida_historico'
         ,'df_CP_historico', 'df_C_historico', 'df_IPI_historico')

bases=list()
for (i in Cargar) {
  bases[[i]]=get(i)
}

saveData <- function(bases) { # Se puede improvisar esta seccion del codigo
  temp_file = tempfile()
  saveRDS(bases, file = paste0(temp_file,'.rds'))
  storage_multiupload(cont,paste0(temp_file,'.rds'), file.path("Coltefinanciera/SARO/Data_RCP/bases_IPI.rds"))
}

saveData(bases)




# eros_totales2_historico = eros_totales2
# componente_a_preliminar_historico = componente_a_preliminar
# componente_b_preliminar2_historico = componente_b_preliminar2
# componente_total_historico = componente_total
# df_promedio_perdida_historico = df_promedio_perdida
# df_CP_historico = df_CP
# df_C_historico = df_C
# df_IPI_historico = df_IPI

