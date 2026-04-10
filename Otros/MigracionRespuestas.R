# 1. Limpiar ambiente --------------------------------------------------------

rm(list = ls())

# 2. Cargamos Librerias ----------------------------------------------------------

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
library(readxl)
library(bizdays)
library(timeDate)



bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")




fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/Mensajes/Histórico de mensajes 09-05-2025.xls", fname)
formato_anterior <- read_excel(fname)


fname <- tempfile()
storage_download(cont, "Coltefinanciera/SARO/Info Colte/EROS historicos/EROS 09.05.2025.xlsx", fname)
Tipo_id <- read_excel(fname)

Tipo_id <- Tipo_id[-c(1,1), ]
colnames(Tipo_id) <- Tipo_id[1, ]
Tipo_id <- Tipo_id[-1, ]

Tipo_id = Tipo_id %>% 
  select(`NUMERO DEL REGISTRO`, `TIPO DE CASO`, `GESTOR DEL CASO`) %>% 
  rename(`ID del Caso` = `NUMERO DEL REGISTRO`) %>% 
  group_by(`ID del Caso`) %>% 
  slice(1)


# Trasnformación ----------------------------------------------------------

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
  mutate(`DIAS HÁBILES TRANSCURRIDOS` = as.numeric(`DIAS HÁBILES TRANSCURRIDOS`))


formato_anterior <- formato_anterior %>%
  mutate(
    `FECHA PREGUNTA` = if_else(
      as_date(`FECHA PREGUNTA`) == as_date(`FECHA RESPUESTA`),
      `FECHA RESPUESTA` - minutes(1),
      `FECHA PREGUNTA`
    ),
    `FECHA PREGUNTA` = if_else(
      format(`FECHA PREGUNTA`, "%H:%M:%S") == "00:00:00",
      as_datetime(paste0(as_date(`FECHA PREGUNTA`), " 23:59:59")),
      `FECHA PREGUNTA`
    )
  )

preguntas = formato_anterior %>% 
  select(`NÚMERO EVENTO`, `INFORMACIÓN SOLICITADA`, `USUARIO QUE PREGUNTA`, `USUARIO AL QUE SE LE PREGUNTA`,`FECHA PREGUNTA`, `ESTADO SOLICITUD DE INFORMACIÓN`) %>% 
  rename(`ID del caso` = `NÚMERO EVENTO`,
         Emisor = `USUARIO QUE PREGUNTA`,
         Receptor = `USUARIO AL QUE SE LE PREGUNTA`,
         Mensaje = `INFORMACIÓN SOLICITADA`,
         Fecha = `FECHA PREGUNTA`
         )
  
respuestas <- formato_anterior %>% 
  mutate(`FECHA RESPUESTA` = if_else(
    is.na(RESPUESTA) | trimws(RESPUESTA) == "", 
    Sys.Date(), 
    `FECHA RESPUESTA`)
  ) %>%
  select(`NÚMERO EVENTO`, RESPUESTA, `USUARIO QUE PREGUNTA`, `USUARIO AL QUE SE LE PREGUNTA`, `FECHA RESPUESTA`, `ESTADO SOLICITUD DE INFORMACIÓN`) %>% 
  rename(
    `ID del caso` = `NÚMERO EVENTO`,
    Emisor = `USUARIO AL QUE SE LE PREGUNTA`,
    Receptor = `USUARIO QUE PREGUNTA`,
    Mensaje = RESPUESTA,
    Fecha = `FECHA RESPUESTA`
  )


# Función para obtener festivos de un año específico
obtener_festivos_colombia <- function(anio) {
  # Festivos fijos
  festivos_fijos <- as.Date(c(
    paste0(anio, "-01-01"),  # Año Nuevo
    paste0(anio, "-05-01"),  # Día del Trabajo
    paste0(anio, "-07-20"),  # Día de la Independencia
    paste0(anio, "-08-07"),  # Batalla de Boyacá
    paste0(anio, "-12-08"),  # Inmaculada Concepción
    paste0(anio, "-12-25")   # Navidad
  ))
  
  # Calcular la fecha de Pascua
  pascua <- as.Date(Easter(anio))
  
  # Festivos relacionados con la Semana Santa
  jueves_santo <- pascua - 3
  viernes_santo <- pascua - 2
  
  # Otros festivos móviles según la Ley Emiliani
  # Aquí puedes agregar la lógica para calcularlos
  
  # Combinar todos los festivos
  festivos <- sort(c(festivos_fijos, jueves_santo, viernes_santo))
  
  return(festivos)
}

# Generar festivos para los años 2016 a 2025
festivos_colombia <- unlist(lapply(2016:2025, obtener_festivos_colombia))

bizdays::create.calendar(
  name = "Colombia",
  weekdays = c("saturday", "sunday"),
  holidays = as.Date(festivos_colombia, origin = "1970-01-01")
)

datos_migrados <- preguntas %>% 
  bind_rows(respuestas) %>%
  arrange(`ID del caso`, Fecha) %>%
  group_by(`ID del caso`) %>%
  mutate(
    `Dias Hábiles Transcurridos` = if_else(
      is.na(lag(Fecha)),
      0,
      bizdays(lag(Fecha), Fecha, "Colombia")
    )
  ) %>% 
  select(-`ESTADO SOLICITUD DE INFORMACIÓN`) %>% 
  mutate(Archivo = NA) %>% 
  select(`ID del caso`, Emisor, Receptor, Mensaje, Archivo, Fecha, `Dias Hábiles Transcurridos`) %>% 
  rename(`ID del Caso` = `ID del caso`)


resultado_final <- datos_migrados %>% 
  left_join(Tipo_id) %>% 
  mutate(`ID del Caso` = paste0("CE","-", `ID del Caso`,"-", `TIPO DE CASO`)) %>% 
  select(-`TIPO DE CASO`, -`Dias Hábiles Transcurridos`) %>% 
  rename(ID_Caso = `ID del Caso`,
         Nombre = Emisor,
         Timestamp = Fecha) %>% 
  mutate(
    Responsable = case_when(
      # Si Nombre es igual al Gestor, entonces Responsable es Receptor en mayúsculas
      Nombre == `GESTOR DEL CASO` ~ str_to_upper(Receptor),
      # Si Receptor es igual al Gestor, entonces Responsable es Nombre en mayúsculas
      Receptor == `GESTOR DEL CASO` ~ str_to_upper(Nombre),
      # En caso contrario, NA
      TRUE ~ NA_character_
    ),
    Datapath = as.character(NA),
    Archivo = as.character(Archivo),
    Mensaje = as.character(Mensaje),
    Receptor = as.character(Receptor),
    Nombre = as.character(Nombre),
    ID_Caso = as.character(ID_Caso),
    Timestamp = as.POSIXct(Timestamp),
    Responsable = as.character(Responsable)
  ) %>%
  select(-`GESTOR DEL CASO`)

# SE QUITO DIAS HABILES TRANSCURRIDOS PERO DEBERIA SER PARTE DE LA BASE DE DATOS?

# Montar a SQL ------------------------------------------------------------


cols <- c("ID_Caso", "Responsable", "Nombre", "Mensaje", "Archivo", "Datapath", "Timestamp", "Receptor")

resultado_final = resultado_final[, cols]

print(str(resultado_final))


#dbs <- c("ColtefinancieraDB","ColtefinancieraDBpruebas","ColtefinancieraDB")
dbs <- c("ColtefinancieraDB")

for (db in dbs) {
  
  con_pronus_dg <- dbConnect(odbc::odbc(),
                             Driver = "ODBC Driver 17 for SQL Server",
                             server = "coltefinanciera-rcp-server.database.windows.net",
                             database = paste0(db),
                             UID = 'admin_colte',
                             PWD = 'Pronus2024*',
                             timeout = 20)
  
  
  
  dbWriteTable(con_pronus_dg, 'MensajesEROS', resultado_final, append = TRUE, encoding = 'latin1')
  print(paste0("Se imprimio ", db))
}
