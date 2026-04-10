
# Extraer agentes ---------------------------------------------------------

library(stringr)

extraer_base_agentes <- function(texto_generador, lista_agentes) {
  # Crear patrón: detecta "Agente: descripción" de forma segura
  patron <- paste0("(", paste(lista_agentes, collapse = "|"), ")\\s*:\\s*([^,]+)")
  
  # Extraer todas las coincidencias (como matriz)
  matches <- str_match_all(texto_generador, patron)[[1]]
  
  # Validar si hubo matches
  if (nrow(matches) == 0) {
    return(data.frame(AgenteGeneradorLista = character(0), AgenteGeneradorDesc = character(0)))
  }
  
  # Convertir en data.frame
  df <- data.frame(
    AgenteGeneradorLista = trimws(matches[, 2]),
    AgenteGeneradorDesc = trimws(matches[, 3]),
    stringsAsFactors = FALSE
  )
  
  return(df)
}


# Info riesgo consolidado -------------------------------------------------

fn_riesgo_consolidado <- function(id, riesgos) {
  riesgo <- riesgos %>% 
    filter(ID_Riesgo_Subproceso == id)
  
  id_sub <- riesgo$ID_Riesgo_Subproceso
  id_riesgo <- riesgo$ID_Riesgo
  mate <- riesgo$Materializado
  id_macro <- riesgo$ID_Macroproceso
  macro <- riesgo$Macroproceso
  id_pro <- riesgo$ID_Proceso
  detalle_pro <- riesgo$Detalle_Proceso
  id_subpro <- riesgo$ID_Subproceso
  subpro <- riesgo$Subproceso
  detalle <- riesgo$Detalle
  n1 <- riesgo$N1
  n2 <- riesgo$N2
  n3 <- riesgo$N3
  tipo_imp <- riesgo$Tipo_Impacto
  gen <- riesgo$Generador
  prob <- riesgo$Prob_Ocurrencia
  imp <- riesgo$Impacto
  inherente <- riesgo$Riesgo_Inherente
  severidad <- riesgo$Severidad
  trata <- riesgo$Tratamiento
  relacionado <- riesgo$RelacionadoCon
  resp <- riesgo$Responsable_riesgo
  fecha <- riesgo$fecha_creacion

  return(list(
    ID_Riesgo_Subproceso = id_sub, ID_Riesgo = id_riesgo, Materializado = mate, ID_Macroproceso = id_macro,
    Macroproceso = macro, ID_Proceso = id_pro, Detalle_Proceso = detalle_pro, ID_Subproceso = id_subpro,
    Subproceso = subpro, Detalle = detalle, N1 = n1, N2 = n2, N3 = n3, Tipo_Impacto = tipo_imp,
    Generador = gen, Prob_Ocurrencia = prob, Impacto = imp, Riesgo_Inherente = inherente, Severidad = severidad,
    Tratamiento = trata, RelacionadoCon = relacionado, Responsable_riesgo = resp, fecha_creacion = fecha
  ))
}

# Info riesgo consolidado general ----------------------------------------

fn_riesgo_consolidado_general <- function(id, riesgos) {
  riesgos <- dbReadTable(con_pronus_dg, "Riesgos1")
  riesgo <- riesgos %>% 
    filter(ID_Riesgo == id)
  riesgo = head(riesgo, 1)
  
  id_riesgo <- riesgo$ID_Riesgo
  mate <- riesgo$Materializado
  detalle <- riesgo$Detalle
  n1 <- riesgo$N1
  n2 <- riesgo$N2
  n3 <- riesgo$N3
  tipo_imp <- riesgo$Tipo_Impacto
  gen <- riesgo$Generador
  relacionado <- riesgo$RelacionadoCon
  
  return(list(
    ID_Riesgo = id_riesgo, Materializado = mate, 
    Detalle = detalle, N1 = n1, N2 = n2, N3 = n3, Tipo_Impacto = tipo_imp,
    Generador = gen, RelacionadoCon = relacionado
  ))
}



# Info control consolidado ------------------------------------------------

fn_control_consolidado <- function(id, controles, riesgo) {
  control <- controles %>% 
    filter(ID_Control == id & ID_Riesgo_Subproceso == riesgo)
  
  id_control <- control$ID_Control
  nombre_control <- control$Controln
  detalle_control <- control$Detalle_Control
  clase_control <- control$Clase_Control
  tipo_control <- control$Tipo_Control
  doc_control <- control$Doc_Control
  resp_control <- control$Resp_Control
  complejidad <- control$Complejidad_Control
  autoevaluacion <- control$Autoev_Control
  evidencia <- control$Evidencia_Aplicacion
  id_riesgo_subproceso <- control$ID_Riesgo_Subproceso
  mitigacion_prob <- control$Mitigacion_Ocurrencia
  mitigacion_impacto <- control$Mitigacion_Impacto
  responsable_control <- control$Responsable_control
  fecha_creacion <- control$fecha_creacion
  
  return(list(ID_Control = id_control, Controln = nombre_control, Detalle_Control = detalle_control,
    Clase_Control = clase_control, Tipo_Control = tipo_control, Doc_Control = doc_control, Resp_Control = resp_control,
    Complejidad_Control = complejidad, Autoev_Control = autoevaluacion, Evidencia_Aplicacion = evidencia,
    ID_Riesgo_Subproceso = id_riesgo_subproceso, Mitigacion_Ocurrencia = mitigacion_prob, Mitigacion_Impacto = mitigacion_impacto,
    Responsable_control = responsable_control, fecha_creacion = fecha_creacion
  ))
}


# Info control consolidado general ----------------------------------------

fn_control_consolidado_general <- function(id, controles) {
  control <- controles %>% 
    filter(ID_Control == id)
  
  control = head(control,1)
  
  id_control <- control$ID_Control
  nombre_control <- control$Controln
  detalle_control <- control$Detalle_Control
  clase_control <- control$Clase_Control
  tipo_control <- control$Tipo_Control
  doc_control <- control$Doc_Control
  resp_control <- control$Resp_Control
  complejidad <- control$Complejidad_Control
  autoevaluacion <- control$Autoev_Control
  evidencia <- control$Evidencia_Aplicacion
  responsable_control <- control$Responsable_control
  
  return(list(ID_Control = id_control, Controln = nombre_control, Detalle_Control = detalle_control,
              Clase_Control = clase_control, Tipo_Control = tipo_control, Doc_Control = doc_control, Resp_Control = resp_control,
              Complejidad_Control = complejidad, Autoev_Control = autoevaluacion, Evidencia_Aplicacion = evidencia,
              Responsable_control = responsable_control
  ))
}


# Info control consolidado por subproceso ---------------------------------

fn_control_consolidado_subproceso <- function(id_control, id_riesgo, controles) {
  
  control <- controles %>% 
    filter(ID_Control == id_control) %>% 
    filter(ID_Riesgo_Subproceso == id_riesgo)
  
  id_control <- control$ID_Control
  nombre_control <- control$Controln
  detalle_control <- control$Detalle_Control
  clase_control <- control$Clase_Control
  tipo_control <- control$Tipo_Control
  doc_control <- control$Doc_Control
  resp_control <- control$Resp_Control
  complejidad <- control$Complejidad_Control
  autoevaluacion <- control$Autoev_Control
  evidencia <- control$Evidencia_Aplicacion
  responsable_control <- control$Responsable_control
  mitigacion_ocurrencia <- control$Mitigacion_Ocurrencia
  mitigacion_impacto <- control$Mitigacion_Impacto
  
  return(list(ID_Control = id_control, Controln = nombre_control, Detalle_Control = detalle_control,
              Clase_Control = clase_control, Tipo_Control = tipo_control, Doc_Control = doc_control, Resp_Control = resp_control,
              Complejidad_Control = complejidad, Autoev_Control = autoevaluacion, Evidencia_Aplicacion = evidencia,
              Responsable_control = responsable_control, Mitigacion_ocurrencia = mitigacion_ocurrencia, 
              Mitigacion_impacto = mitigacion_impacto
  ))
}

# Info evento consolidado -------------------------------------------------

fn_evento_consolidado <- function(id, eventos) {
  ero <- eventos %>%
    filter(ID_Ero == id) %>% 
    mutate(across(where(is.character), str_trim))
  
  return(list(
    ID_Ero = ero$ID_Ero,
    Tipo = ero$Tipo,
    Nombre = ero$Nombre,
    FechaI = ero$FechaI,
    FechaF = ero$FechaF,
    FechaD = ero$FechaD,
    RON1 = ero$RON1,
    RON2 = ero$RON2,
    RON3 = ero$RON3,
    Linea1 = ero$Linea1,
    Linea2 = ero$Linea2,
    Proceso = ero$Proceso,
    Descripcion_Ero = ero$Descripcion_Ero,
    Producto = ero$Producto,
    TipoPerdida = ero$TipoPerdida,
    FechaRegistro = ero$FechaRegistro,
    Divisa = ero$Divisa,
    QBruta = ero$QBruta,
    FechaRecuperacion = ero$FechaRecuperacion,
    QSeguros = ero$QSeguros,
    QOtros = ero$QOtros,
    Zona_geografica = ero$Zona_geografica,
    Prioridad = ero$Prioridad,
    Area = ero$Area,
    Canal = ero$Canal,
    RTotal = ero$RTotal,
    Pneta = ero$Pneta,
    Recup = ero$Recup,
    FechaReportado = ero$FechaReportado,
    Estado = ero$Estado,
    Codigo_riesgo = ero$Codigo_riesgo,
    detalle_riesgo = ero$detalle_riesgo,
    RelacionadoCon = ero$RelacionadoCon,
    CuentaPUCperdida = ero$CuentaPUCperdida,
    CuentaPUCotros = ero$CuentaPUCotros,
    CuentaPUCseguros = ero$CuentaPUCseguros,
    FechaRecuperacionOtros = ero$FechaRecuperacionOtros,
    RegistradoPor = ero$RegistradoPor,
    Requiere_plan = ero$Requiere_plan,
    Descripcion_plan = ero$Descripcion_plan,
    responsable_plan = ero$responsable_plan,
    controles_creados = ero$controles_creados,
    controles_fallados = ero$controles_fallados,
    subproceso_plan = ero$subproceso_plan,
    riesgo_materializado = ero$riesgo_materializado,
    evento_relacionado = ero$evento_relacionado,
    aplicativos_afectados = ero$aplicativos_afectados,
    afecta_continuidad = ero$afecta_continuidad,
    causa_evento = ero$causa_evento,
    tipo_impacto = ero$tipo_impacto,
    nombre_subproceso = ero$nombre_subproceso
  ))
}



fn_tabla_controles_modificar_riesgo <- function(controles, riesgos, riesgo) {
  controles_matriz <- controles %>% 
    select(ID_Control, ID_Riesgo_Subproceso, Detalle_Control) %>% 
    left_join(riesgos %>% select(ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso")
  
  controles_asociados <- controles_matriz %>% 
    filter(ID_Riesgo_Subproceso == riesgo) %>% 
    arrange(ID_Control)
  
  tabla <- datatable(
    controles_asociados %>% 
      select(ID_Control, Detalle_Control) %>% 
      rename("ID Control" = ID_Control,
             "Descripción" = Detalle_Control),
    selection = list(mode = "single", target = "row"),
    options = list(
      dom = 'Bfrtip',
      scrollX = TRUE,
      scrollY = '300px',
      autoWidth = TRUE,
      pageLength = 30,
      lengthMenu = list(c(5, 10, 25, -1), c('5', '10', '25', 'All')),
      columnDefs = list(
        list(className = 'dt-center', targets = 0),
        list(width = '80px', targets = 0),
        list(targets = 1, render = JS(
          "function(data, type, row, meta) {",
          "  return '<div style=\"max-height: 100px; overflow-y: auto; white-space: normal;\">' + data + '</div>';",
          "}")
        )
      )
    ),
    class = "stripe hover compact",
    rownames = FALSE
  )
  

  return(list(data = controles_asociados, table = tabla))
}


capitalize_first <- function(x) {
  x <- trimws(tolower(x))
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}