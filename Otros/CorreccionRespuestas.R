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


con_pronus_dg <- dbConnect(odbc::odbc(),
                           Driver = "ODBC Driver 17 for SQL Server",
                           server = "coltefinanciera-rcp-server.database.windows.net",
                           database = "ColtefinancieraDB",
                           UID = 'admin_colte',
                           PWD = 'Pronus2024*',
                           timeout = 20)


bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")






mensajes_ero = dbReadTable(con_pronus_dg, "MensajesBackUp") #%>% 
  #mutate(ID = str_extract(ID_Caso, "(?<=CE-)[0-9]+"))


fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/Mensajes/Histórico de mensajes 09-05-2025.xls", fname)
formato_anterior <- read_excel(fname)


# 1. Eliminar las dos primeras filas
formato_anterior <- formato_anterior[-c(1,2), ]

# 2. Poner la primera fila como nombres de columnas
colnames(formato_anterior) <- formato_anterior[1, ]
formato_anterior <- formato_anterior[-1, ]

# 3. Eliminar columnas donde todo sea NA
formato_anterior <- formato_anterior %>%
  select(where(~ !all(is.na(.))))

# 4. Convertir FECHA_RESPUESTA y FECHA_PREGUNTA
convertir_fecha <- function(x) {
  as.POSIXct(as.numeric(x) * 86400, origin = "1899-12-30", tz = "UTC")
}

formato_anterior <- formato_anterior %>%
  mutate(
    `FECHA RESPUESTA` = convertir_fecha(`FECHA RESPUESTA`),
    `FECHA PREGUNTA` = convertir_fecha(`FECHA PREGUNTA`)
  )

# 5. Asegurar que DIAS HÁBILES TRANSCURRIDOS sea numérico

formato_anterior <- formato_anterior %>%
  mutate(
    `DIAS HÁBILES TRANSCURRIDOS` = as.numeric(`DIAS HÁBILES TRANSCURRIDOS`),
    `FECHA PREGUNTA` = case_when(
      as_date(`FECHA PREGUNTA`) == as_date(`FECHA RESPUESTA`) ~ `FECHA RESPUESTA` - minutes(1),
      format(`FECHA PREGUNTA`, "%H:%M:%S") == "00:00:00" ~ as_datetime(paste0(as_date(`FECHA PREGUNTA`), " 23:59:59")),
      TRUE ~ `FECHA PREGUNTA`
    )
  )

respuestas_ero = formato_anterior

fecha = "12-05-2025"
#fecha = "08-05-2025"
mensajes_ero_nuevo = mensajes_ero %>%
  filter(Timestamp > as.Date(fecha, format = "%d-%m-%Y")) %>% 
  mutate(fecha_calendario = as.Date(Timestamp)) %>% 
  arrange(ID_Caso, Responsable, Timestamp) %>%
  group_by(ID_Caso, Responsable) %>%
  mutate(
    Estado = case_when(
      toupper(Nombre) == toupper(Receptor) & !is.na(Mensaje) ~ "Introducción Manual",
      toupper(Nombre) == toupper(Responsable) & !is.na(Mensaje) ~ "Respondida",
      toupper(Nombre) != toupper(Responsable) & !is.na(Mensaje) &  toupper(Nombre) != toupper(Receptor) ~ "Pendiente",
      TRUE ~ NA
    ),
    anulado_flag = any(is.na(Mensaje)),
    anulado_texto_flag = any(Mensaje == "El caso en este chat ha sido anulado con exitó."),
    # Reasignamos el Estado si hay que anular
    Estado = if_else(anulado_flag | anulado_texto_flag, "Anulado", Estado)
  ) %>%
ungroup() %>%
select(-anulado_flag, -anulado_texto_flag, -fecha_calendario)

mensajes_ero_viejo = mensajes_ero %>%
  filter(Timestamp < as.Date(fecha, format = "%d-%m-%Y"))

# Unir por INFORMACIÓN SOLICITADA
actualizado_1 <- mensajes_ero_viejo %>%
  left_join(respuestas_ero %>% select(`INFORMACIÓN SOLICITADA`, `USUARIO AL QUE SE LE PREGUNTA`,
                                      `ESTADO SOLICITUD DE INFORMACIÓN`),
            by = c("Mensaje" = "INFORMACIÓN SOLICITADA")) %>%
  rename(Responsable1 = `USUARIO AL QUE SE LE PREGUNTA`,
         Estado1 = `ESTADO SOLICITUD DE INFORMACIÓN`)

# Unir por RESPUESTA
actualizado_2 <- actualizado_1 %>%
  left_join(respuestas_ero %>% select(RESPUESTA, `USUARIO AL QUE SE LE PREGUNTA`,
                                      `ESTADO SOLICITUD DE INFORMACIÓN`),
            by = c("Mensaje" = "RESPUESTA")) %>%
  rename(Responsable2 = `USUARIO AL QUE SE LE PREGUNTA`,
         Estado2 = `ESTADO SOLICITUD DE INFORMACIÓN`)

# Consolidar responsables
mensajes_ero_final <- actualizado_2 %>%
  mutate(Responsable = coalesce(Responsable1, Responsable2),
         Estado = coalesce(Estado1, Estado2),
         Responsable = toupper(Responsable)) %>%
  select(-Responsable1, -Responsable2, -Estado1, -Estado2) %>%
  bind_rows(mensajes_ero_nuevo) %>% 
  mutate(Estado = ifelse(
    is.na(Mensaje) & is.na(Estado), 'Anulada', Estado
  ))





# Filtrar los registros con Responsable nulo
mensajes_sin_responsable <- mensajes_ero_final %>% 
  filter(is.na(Responsable))

# Ver cuántos hay (opcional)
nrow(mensajes_sin_responsable)


#dbs <- c("ColtefinancieraDB","ColtefinancieraDBpruebas")
dbs <- c("ColtefinancieraDB")

for (db in dbs) {
  
  con_pronus_dg <- dbConnect(odbc::odbc(),
                             Driver = "ODBC Driver 17 for SQL Server",
                             server = "coltefinanciera-rcp-server.database.windows.net",
                             database = paste0(db),
                             UID = 'admin_colte',
                             PWD = 'Pronus2024*',
                             timeout = 20)
  
  
  dbExecute(con_pronus_dg, "DISABLE TRIGGER trg_EstadoMensajesEROS ON MensajesEROS")
  dbExecute(con_pronus_dg, "DELETE FROM MensajesEROS")
  dbWriteTable(con_pronus_dg, 'MensajesEROS', mensajes_ero_final, append = TRUE, encoding = 'latin1')
  dbExecute(con_pronus_dg, "ENABLE TRIGGER trg_EstadoMensajesEROS ON MensajesEROS")
  print(paste0("Se imprimio ", db))
}






# 1. Extraer el número del ID en df1
df1 <- mensajes_ero_viejo %>%
  mutate(ID_Evento = str_extract(ID_Caso, "(?<=CE-)[0-9]+"))  # extrae solo el número entre "CE-" y el siguiente "-"

# 2. Asegurar que ambas claves sean del mismo tipo
df1 <- df1 %>% mutate(ID_Evento = as.integer(ID_Evento))
df2 <- formato_anterior %>% mutate(ID_Evento = as.integer(`NÚMERO EVENTO`))

# 3. Outer join para ver qué registros no coinciden
outer_diff <- full_join(df1, df2, by = "ID_Evento", suffix = c("_df1", "_df2")) %>%
  filter(is.na(ID_Evento) | is.na(`NÚMERO EVENTO`))  # cambia el nombre según tu df2

# Resultado
print(outer_diff)
