llave <- "?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D"

bl_endp_key <- storage_endpoint(
  "https://pronuscontrolprdstgeacct.blob.core.windows.net",
  sas = llave
)

cont <- storage_container(bl_endp_key, "rcp")

ruta_saro_demo <- "Demo_RCP/SARO/SARO DATOS SIMULADOS"

leer_rds_azure <- function(nombre_archivo, contenedor = cont, ruta_base = ruta_saro_demo) {
  tmp <- tempfile(fileext = ".rds")
  storage_download(
    contenedor,
    paste0(ruta_base, "/", nombre_archivo),
    tmp,
    overwrite = TRUE
  )
  readRDS(tmp)
}

# Cargar tablas SARO desde Azure ------------------------------------------

credenciales_rero   <- leer_rds_azure("credenciales_rero.rds")
Norma               <- leer_rds_azure("Norma.rds")
Organigrama         <- leer_rds_azure("Organigrama.rds")
OrganigramaSARO     <- leer_rds_azure("OrganigramaSARO.rds")
OrganigramaCOLTE    <- leer_rds_azure("OrganigramaCOLTE.rds")

Riesgos1            <- leer_rds_azure("Riesgos1.rds")
Controles1          <- leer_rds_azure("Controles1.rds")
Casos1              <- leer_rds_azure("Casos1.rds")
Gestor              <- leer_rds_azure("Gestor.rds")
CasosEROS           <- leer_rds_azure("CasosEROS.rds")
EROS                <- leer_rds_azure("EROS.rds")
PlanAccionEROS      <- leer_rds_azure("PlanAccionEROS.rds")
SeguimientoEROS     <- leer_rds_azure("SeguimientoEROS.rds")
MensajesEROS        <- leer_rds_azure("MensajesEROS.rds")
RiesgosInactivos    <- leer_rds_azure("RiesgosInactivos.rds")
ControlesInactivos  <- leer_rds_azure("ControlesInactivos.rds")
HistoriaColteEROS   <- leer_rds_azure("HistoriaColteEROS.rds")
LogsSARO            <- leer_rds_azure("LogsSARO.rds")

CasosEros <- CasosEROS
riesgos_colte <- Riesgos1
controles_colte <- Controles1

credenciales <- credenciales_rero %>%
  mutate(
    Correo = if_else(
      str_detect(Correo, "coltefinanciera.com.co"),
      str_replace(Correo, "(coltefinanciera\\.com\\.co).*", "\\1"),
      Correo
    )
  )

Evento_de_riesgo_operacional <- Norma
EDRO_1_choices <- as.character(unique(Evento_de_riesgo_operacional$Evento_de_riesgo_operacional_1))
EDRO_2_choices <- as.character(unique(Evento_de_riesgo_operacional$Evento_de_riesgo_operacional_2))
EDRO_3_choices <- as.character(unique(Evento_de_riesgo_operacional$Evento_de_riesgo_operacional_3))

organigrama <- Organigrama
organigramaSARO <- OrganigramaSARO
organigramaCOLTE <- OrganigramaCOLTE