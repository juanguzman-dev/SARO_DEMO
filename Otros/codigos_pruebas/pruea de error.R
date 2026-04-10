"R669-PR-M10-P2-01"
output$control_riesgo_residual_proy <- renderText({
  if(input$colte_tipo_control == "" | input$colte_clase_control == "" | 
     input$colte_documentacion_control == "" | input$colte_evidencia_control == "" | 
     input$colte_complejidad_control == "" | input$colte_autoevaluacion == "" | 
     input$colte_responsable_control == "" | input$control_mitigacion_ocurrencia == "" |
     input$control_mitigacion_impacto == "" | input$alaga_riesgo_asociar == "" |
     is.na(as.numeric(input$control_mitigacion_ocurrencia)) |
     is.na(as.numeric(input$control_mitigacion_impacto))){
    return("Faltan datos por registrar")
  }
  else {
    # controles_actuales <- controles_colte[controles_colte$ID_Riesgo_Subproceso == "R652-PR-M4-P1-01", ]
    controles_actuales <- controles_colte[controles_colte$ID_Riesgo_Subproceso == "R660-PR-M3-12-02", ]
    
    control_nuevo <- data.frame(
      ID_Riesgo_Subproceso = "R660-PR-M3-12-02",
      Tipo_Control = "Detectivo",
      Clase_Control = "Automático",
      Doc_Control = "Si",
      Evidencia_Aplicacion = "Conservada",
      Complejidad_Control = "Alta",
      Autoev_Control = "Continua",
      Resp_Control = "Si",
      Mitigacion_Ocurrencia = 0,
      Mitigacion_Impacto = 10
    )
    
    todos_controles <- bind_rows(controles_actuales, control_nuevo)
    
    riesgos_proj <- fn_calificacion_controles_alaga(todos_controles, riesgos_colte)
    
    riesgo_especifico <- riesgos_proj %>%
      filter(ID_Riesgo_Subproceso == "R660-PR-M3-12-02")
    
    texto <- paste0(
      round(riesgo_especifico$Riesgo_Residual, 2)
    )
    
    return(texto) 
  }
})



controles = todos_controles

riesgos = riesgos_colte
casos = dbReadTable(con_pronus_dg, "Casos1")


fn_calificacion_controles_alaga2 <- function(controles, riesgos, casos){
  resultados <- data.frame(
    ID_Riesgo_Subproceso = character(),
    Probabilidad_Residual = numeric(),
    Impacto_Residual = numeric()
  )
  
  base_controles <- controles %>%
    rowwise() %>%
    mutate(
      Calificacion_Control = as.numeric(fn_calificacion_control(
        Tipo = Tipo_Control,
        Clase = Clase_Control,
        Documentacion = Doc_Control,
        Evidencia = Evidencia_Aplicacion,
        Complejidad = Complejidad_Control, 
        Autoevaluacion = Autoev_Control,
        Responsable = Resp_Control
      ))/100,
      Probabilidad_Acumulada = round(Calificacion_Control * as.numeric(Mitigacion_Ocurrencia)/100, 2),
      Impacto_Acumulado      = round(Calificacion_Control * as.numeric(Mitigacion_Impacto)/100, 2)
    ) %>% 
    ungroup()
  
  # 2) IDs a buscar
  ids <- base_controles %>% distinct(ID_Riesgo_Subproceso)
  
  # 3) Intento 1: usar 'riesgos'
  riesgos_filtrados <- riesgos %>% 
    select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% 
    filter(!is.na(Prob_Ocurrencia)) %>% 
    semi_join(ids, by = "ID_Riesgo_Subproceso")
  
  # 4) Si no hay filas, intento 2: usar 'Casos'
  join_source <- if (nrow(riesgos_filtrados) > 0) {
    riesgos_filtrados
  } else {
    casos %>% 
      # Filtrar solo los que tienen CR- al inicio
      filter(grepl("^CR-", ID_Caso)) %>% 
      select(-ID_Riesgo_Subproceso) %>% 
      # Quitar el prefijo CR-
      mutate(ID_Caso = gsub("^CR-", "", ID_Caso)) %>% 
      rename(ID_Riesgo_Subproceso = ID_Caso) %>% 
      group_by(ID_Riesgo_Subproceso) %>% 
      filter(Iteracion == max(Iteracion, na.rm = TRUE)) %>% 
      slice(1) %>% 
      ungroup() %>% 
      filter(!is.na(Prob_Ocurrencia)) %>% 
      select(Prob_Ocurrencia, Impacto, ID_Riesgo_Subproceso) %>% 
      semi_join(ids, by = "ID_Riesgo_Subproceso")
  }
  
  # 5) Join final
  controles_matriz <- base_controles %>% 
    left_join(join_source, by = "ID_Riesgo_Subproceso")
  
  
  for (i in unique(controles_matriz$ID_Riesgo_Subproceso)) {
    prob_acumulada <- 0
    imp_acumulado <- 0
    controles_asociados <- controles_matriz %>% filter(ID_Riesgo_Subproceso == i)
    if (nrow(controles_asociados) == 0) {
      prob_acumulada <- NA
      imp_acumulado <- NA
    } 
    else {
      for (j in 1:nrow(controles_asociados)) {
        prob_acumulada <- prob_acumulada + round(as.numeric(controles_asociados$Probabilidad_Acumulada[j]), 2)
        imp_acumulado  <- imp_acumulado  + round(as.numeric(controles_asociados$Impacto_Acumulado[j]),2)
        #print(sprintf("Prob acumulada: %.4f, Impacto acumulado: %.4f", prob_acumulada, imp_acumulado))
        
        prob = as.numeric(controles_asociados$Prob_Ocurrencia[j])
        imp  = as.numeric(controles_asociados$Impacto[j])
      }
      
      prob_acumulada <- min(1, prob_acumulada)   #SE PONE EL MINIMO PORQUE NO TIENE SENTIDO UN VALOR NEGATIVO
      imp_acumulado  <- min(1, imp_acumulado)
      
      #print(sprintf("ANTES del cálculo: Prob = %.4f, Imp = %.4f", prob, imp))
      #print(sprintf("Prob acumulada: %.4f", prob_acumulada))
      
      prob_acumulada = prob * (1 - prob_acumulada)
      imp_acumulado  = imp  * (1 - imp_acumulado)
      
      #print(sprintf("DESPUÉS del cálculo: Probabilidad residual = %.4f", prob_acumulada))
      
    }
    resultados <- rbind(resultados, data.frame(
      ID_Riesgo_Subproceso = i,
      Probabilidad_Residual = round(prob_acumulada, 2),
      Impacto_Residual = round(imp_acumulado, 2)
    ))
    
  }
  
  Riesgos_residuales = riesgos %>% 
    left_join(resultados, by = "ID_Riesgo_Subproceso") %>% 
    # left_join(controles_matriz %>% 
    #             select(Probabilidad_Acumulada, Impacto_Acumulado, ID_Riesgo_Subproceso), by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Probabilidad_Residual = case_when(
        is.na(Probabilidad_Residual) ~ as.numeric(Prob_Ocurrencia), 
        TRUE ~ Probabilidad_Residual
      ),
      Impacto_Residual = case_when(
        is.na(Impacto_Residual) ~ as.numeric(Impacto), 
        TRUE ~ Impacto_Residual
      ),
      Riesgo_Residual = round(Probabilidad_Residual * Impacto_Residual, 2)
    )
  
  return(Riesgos_residuales)
}
