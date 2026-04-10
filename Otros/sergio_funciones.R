riesgos <- dbReadTable(con_pronus_dg, "Riesgos1")
proceso = 'Todos'
controles <- dbReadTable(con_pronus_dg, "Controles1")


matriz_inherente_LAFT_v2 <- function(controles,riesgos, subproceso, proceso) {

  db <- fn_calificacion_controles_alaga(controles, riesgos)
  
  if (proceso == "Todos") {
    db <- db
  } else {
    db <- db %>%
      filter(Detalle_Proceso == proceso)
  }
  
  if (subproceso == "Todos") {
    db <- db
  } else {
    db <- db %>%
      filter(Subproceso == subproceso)
  }
  
  datos <- data.frame(
    x1 = c(0, 0, 0, 0, 1, 1, 2, 3, 2, 3, 4, 4, 3, 2, 1, 1, 0, 1, 2, 2, 3, 4, 4, 3, 4),
    x2 = c(1, 1, 1, 1, 2, 2, 3, 4, 3, 4, 5, 5, 4, 3, 2, 2, 1, 2, 3, 3, 4, 5, 5, 4, 5),
    y1 = c(0, 1, 2, 3, 0, 1, 0, 0, 2, 3, 4, 0, 1, 1, 2, 3, 4, 4, 4, 3, 2, 2, 1, 4, 3),
    y2 = c(1, 2, 3, 4, 1, 2, 1, 1, 3, 4, 5, 1, 2, 2, 3, 4, 5, 5, 5, 4, 3, 3, 2, 5, 4),
    Riesgo = c(
      "menor", "menor", "moderado", "moderado", "menor", "moderado", "moderado", "moderado",
      "significativo", "extremo", "extremo", "moderado", "significativo", "moderado", "moderado", "significativo", # 16
      "moderado", "significativo", "extremo", "significativo", "significativo", "extremo",
      "significativo", "extremo", "extremo"
    )
  )
  
  colores <- c(
    "nulo" = "#00B050", "menor" = "#92D050",
    "moderado" = "#FFFF00", "significativo" = "#FFC000",
    "extremo" = "#FF0000"
  )
  df_contador <- expand.grid(
    severidad_impacto = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
    severidad_probabilidad = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta")
  )
  
  
  
  db_cualitativo <- db %>%
    mutate(
      # --- Severidad de probabilidad ---
      severidad_probabilidad = case_when(
        Prob_Ocurrencia >= 0 & Prob_Ocurrencia <= 1 ~ "Nula",
        Prob_Ocurrencia > 1 & Prob_Ocurrencia <= 2 ~ "Remoto",
        Prob_Ocurrencia > 2 & Prob_Ocurrencia <= 3 ~ "Moderada",
        Prob_Ocurrencia > 3 & Prob_Ocurrencia <= 4 ~ "Alta",
        Prob_Ocurrencia > 4 ~ "Muy Alta",
        TRUE ~ NA_character_
      ),
      
      # --- Severidad de impacto ---
      severidad_impacto = case_when(
        Impacto >= 0 & Impacto <= 1 ~ "Muy Bajo",
        Impacto > 1 & Impacto <= 2 ~ "Bajo",
        Impacto > 2 & Impacto <= 3 ~ "Medio",
        Impacto > 3 & Impacto <= 4 ~ "Alto",
        Impacto > 4 ~ "Muy Alto",
        TRUE ~ NA_character_
      ),
      
      # --- Severidad total del riesgo ---
      severidad_riesgo = case_when(
        # Aceptable
        (severidad_probabilidad == "Nula"   & severidad_impacto %in% c("Muy Bajo", "Bajo")) |
          (severidad_probabilidad == "Remoto" & severidad_impacto %in% c("Muy Bajo")) ~ "Aceptable",
        
        # Tolerable
        (severidad_probabilidad == "Nula"       & severidad_impacto %in% c("Medio", "Alto", "Muy Alto")) |
          (severidad_probabilidad == "Remoto"     & severidad_impacto %in% c("Bajo", "Medio")) |
          (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Muy Bajo", "Bajo")) |
          (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Muy Bajo")) |
          (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Muy Bajo")) ~ "Tolerable",
        
        # Grave
        (severidad_probabilidad == "Remoto"     & severidad_impacto %in% c("Alto", "Muy Alto")) |
          (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Medio", "Alto")) |
          (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Bajo", "Medio")) |
          (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Bajo")) ~ "Grave",
        
        # Inaceptable
        (severidad_probabilidad == "Moderada"   & severidad_impacto %in% c("Muy Alto")) |
          (severidad_probabilidad == "Alta"       & severidad_impacto %in% c("Alto", "Muy Alto")) |
          (severidad_probabilidad == "Muy Alta"   & severidad_impacto %in% c("Medio", "Alto", "Muy Alto")) ~ "Inaceptable",
        
        TRUE ~ ".."
      )
    ) %>%
    mutate(
      # Ordenar las categorías (opcional)
      severidad_riesgo = factor(
        severidad_riesgo,
        levels = c("Aceptable", "Tolerable", "Grave", "Inaceptable", ".."),
        ordered = TRUE
      )
    )
  
  
  db_floor = db_cualitativo %>%
    group_by(severidad_probabilidad,severidad_impacto) %>%
    reframe(conteo = n())
  
  df_contador = df_contador %>%
    left_join(db_floor)
  
  x_center <- rep(seq(0.5, 4.5, by = 1), each = 5)
  y_center <- rep(seq(0.5, 4.5, by = 1), times = 5)
  
  df_resultante <- data.frame(x_center = x_center, y_center = y_center)
  
  counts1 <- cbind(df_contador, df_resultante)
  counts1$conteo1 <- ifelse(counts1$conteo == 0, NA, counts1$conteo)
  
  tabla_matriz <- df_contador %>%
    mutate(
      severidad_probabilidad = factor(
        severidad_probabilidad,
        levels = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta"),
        ordered = TRUE
      ),
      severidad_impacto = factor(
        severidad_impacto,
        levels = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
        ordered = TRUE
      )
    ) %>%
    pivot_wider(
      names_from = severidad_impacto,
      values_from = conteo
    ) %>%
    arrange(desc(severidad_probabilidad))
  
  # Añadir fila de encabezados
  tabla_matriz <- tabla_matriz %>%
    rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))
  
  
  
  matriz_riesgo_inherente <- ggplot() +
    # Intercambiamos los ejes en los datos, pero mantenemos la orientación visual
    geom_rect(
      data = datos,
      mapping = aes(
        xmin = y1, xmax = y2,   # <-- eje X (Impacto)
        ymin = x1, ymax = x2,   # <-- eje Y (Probabilidad)
        fill = Riesgo
      )
    ) +
    scale_fill_manual(values = colores, guide = "none") +  # 🔸 Oculta la leyenda
    geom_text(
      data = counts1,
      aes(
        x = y_center,  # <-- centro X
        y = x_center,  # <-- centro Y
        label = conteo1
      ),
      size = 5, color = "black", vjust = 0.5, hjust = 0.5
    ) +
    labs(
      x = "Impacto",
      y = "Probabilidad",
      title = "Matriz de Riesgo Inherente"
    ) +
    # EJE X (Impacto)
    scale_x_continuous(
      limits = c(0, 5),
      breaks = seq(0.5, 4.5, by = 1),
      labels = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
      expand = expansion(mult = c(0, 0))
    ) +
    # EJE Y (Probabilidad)
    scale_y_continuous(
      limits = c(0, 5),
      breaks = seq(0.5, 4.5, by = 1),
      labels = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta"),
      expand = expansion(mult = c(0, 0))
    ) +
    theme(
      panel.background = element_rect(fill = "transparent"),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.title.x = element_text(size = 12),
      axis.title.y = element_text(size = 12),
      axis.text.x = element_text(vjust = 1, hjust = 0.5, size = 10),
      axis.text.y = element_text(hjust = 0.5, vjust = 0.5, size = 10),
      plot.title = element_text(hjust = 0.5, colour = "#A21824", size = 18),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text = element_text(colour = "#707070"),
      text = element_text(colour = "#707070")
    )
  
  
  return(list(grafica = ggplotly(matriz_riesgo_inherente), tabla_matriz = tabla_matriz))
}





matriz_residual_LAFT_v2 <- function(controles,riesgos, subproceso, proceso) {
  # riesgos <- dbReadTable(con_pronus_dg, "Riesgos1")
  # proceso <- 'Todos'
  # subproceso = 'PLANEAR PROCESO DE TI'
  # controles <- dbReadTable(con_pronus_dg, "Controles1")
  db <- fn_calificacion_controles_alaga_matriz(controles, riesgos)
  
  if (proceso == "Todos") {
    db <- db
  } else {
    db <- db %>%
      filter(Detalle_Proceso == proceso)
  }
  
  if (subproceso == "Todos") {
    db <- db
  } else {
    db <- db %>%
      filter(Subproceso == subproceso)
  }
  
  datos <- data.frame(
    x1 = c(0, 0, 0, 0, 1, 1, 2, 3, 2, 3, 4, 4, 3, 2, 1, 1, 0, 1, 2, 2, 3, 4, 4, 3, 4),
    x2 = c(1, 1, 1, 1, 2, 2, 3, 4, 3, 4, 5, 5, 4, 3, 2, 2, 1, 2, 3, 3, 4, 5, 5, 4, 5),
    y1 = c(0, 1, 2, 3, 0, 1, 0, 0, 2, 3, 4, 0, 1, 1, 2, 3, 4, 4, 4, 3, 2, 2, 1, 4, 3),
    y2 = c(1, 2, 3, 4, 1, 2, 1, 1, 3, 4, 5, 1, 2, 2, 3, 4, 5, 5, 5, 4, 3, 3, 2, 5, 4),
    Riesgo = c(
      "menor", "menor", "moderado", "moderado", "menor", "moderado", "moderado", "moderado",
      "significativo", "extremo", "extremo", "moderado", "significativo", "moderado", "moderado", "significativo", # 16
      "moderado", "significativo", "extremo", "significativo", "significativo", "extremo",
      "significativo", "extremo", "extremo"
    )
  )
  # datos <- datos %>%
  #   mutate(
  #     x_center = (x1 + x2) / 2,
  #     y_center = (y1 + y2) / 2
  #   )
  
  colores <- c(
    "nulo" = "#00B050", "menor" = "#92D050",
    "moderado" = "#FFFF00", "significativo" = "#FFC000",
    "extremo" = "#FF0000"
  )
  
  df_contador <- expand.grid(
    severidad_impacto_residual = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
    severidad_probabilidad_residual = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta")
  )
  
  db_cualitativo <- db %>%
    mutate(
      # --- Severidad de probabilidad ---
      severidad_probabilidad_residual = case_when(
        Probabilidad_Residual >= 0 & Probabilidad_Residual <= 1 ~ "Nula",
        Probabilidad_Residual > 1 & Probabilidad_Residual <= 2 ~ "Remoto",
        Probabilidad_Residual > 2 & Probabilidad_Residual <= 3 ~ "Moderada",
        Probabilidad_Residual > 3 & Probabilidad_Residual <= 4 ~ "Alta",
        Probabilidad_Residual > 4 ~ "Muy Alta",
        TRUE ~ NA_character_
      ),
      
      # --- Severidad de impacto ---
      severidad_impacto_residual = case_when(
        Impacto_Residual >= 0 & Impacto_Residual <= 1 ~ "Muy Bajo",
        Impacto_Residual > 1 & Impacto_Residual <= 2 ~ "Bajo",
        Impacto_Residual > 2 & Impacto_Residual <= 3 ~ "Medio",
        Impacto_Residual > 3 & Impacto_Residual <= 4 ~ "Alto",
        Impacto_Residual > 4 ~ "Muy Alto",
        TRUE ~ NA_character_
      ),
      
      # --- Severidad total del riesgo ---
      severidad_riesgo_residual = case_when(
        # Aceptable
        (severidad_probabilidad_residual == "Nula"   & severidad_impacto_residual %in% c("Muy Bajo", "Bajo")) |
          (severidad_probabilidad_residual == "Remoto" & severidad_impacto_residual %in% c("Muy Bajo")) ~ "Aceptable",
        
        # Tolerable
        (severidad_probabilidad_residual == "Nula"       & severidad_impacto_residual %in% c("Medio", "Alto", "Muy Alto")) |
          (severidad_probabilidad_residual == "Remoto"     & severidad_impacto_residual %in% c("Bajo", "Medio")) |
          (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Muy Bajo", "Bajo")) |
          (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Muy Bajo")) |
          (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Muy Bajo")) ~ "Tolerable",
        
        # Grave
        (severidad_probabilidad_residual == "Remoto"     & severidad_impacto_residual %in% c("Alto", "Muy Alto")) |
          (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Medio", "Alto")) |
          (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Bajo", "Medio")) |
          (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Bajo")) ~ "Grave",
        
        # Inaceptable
        (severidad_probabilidad_residual == "Moderada"   & severidad_impacto_residual %in% c("Muy Alto")) |
          (severidad_probabilidad_residual == "Alta"       & severidad_impacto_residual %in% c("Alto", "Muy Alto")) |
          (severidad_probabilidad_residual == "Muy Alta"   & severidad_impacto_residual %in% c("Medio", "Alto", "Muy Alto")) ~ "Inaceptable",
        
        TRUE ~ ".."
      )
    ) %>%
    mutate(
      # Ordenar las categorías (opcional)
      severidad_riesgo_residual = factor(
        severidad_riesgo_residual,
        levels = c("Aceptable", "Tolerable", "Grave", "Inaceptable", ".."),
        ordered = TRUE
      )
    )
  
  
  
  db_floor = db_cualitativo %>%
    group_by(severidad_probabilidad_residual,severidad_impacto_residual) %>%
    reframe(conteo = n())
  
  df_contador = df_contador %>%
    left_join(db_floor)
  
  x_center <- rep(seq(0.5, 4.5, by = 1), each = 5)
  y_center <- rep(seq(0.5, 4.5, by = 1), times = 5)
  
  df_resultante <- data.frame(x_center = x_center, y_center = y_center)
  
  
  counts1 <- cbind(df_contador, df_resultante)
  counts1$conteo1 <- ifelse(counts1$conteo == 0, NA, counts1$conteo)
  
  tabla_matriz <- df_contador %>%
    pivot_wider(
      names_from = severidad_impacto_residual,
      values_from = conteo
    ) %>%
    arrange(desc(severidad_probabilidad_residual))
  
  # Añadir fila de encabezados
  tabla_matriz <- tabla_matriz %>%
    rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))
  
  tema_matriz <- theme(
    panel.background  = element_rect(fill = "transparent"),
    plot.background   = element_rect(fill = "transparent", color = NA),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    axis.title.x      = element_text(size = 12, colour = "#707070"),
    axis.title.y      = element_text(size = 12, colour = "#707070"),
    axis.text.x       = element_text(vjust = 1, hjust = 0.5, size = 10, colour = "#707070"),
    axis.text.y       = element_text(hjust = 0.5, vjust = 0.5, size = 10, colour = "#707070"),
    plot.title        = element_text(hjust = 0.5, colour = "#A21824", size = 18),
    plot.subtitle     = element_text(hjust = 0.5, colour = "#707070"),
    legend.position   = "none",
    text              = element_text(colour = "#707070")
  )
  
  matriz_riesgo_residual <- ggplot() +
    geom_rect(
      data = datos,
      mapping = aes(
        xmin = y1, xmax = y2,   # Impacto en X (igual que Inherente)
        ymin = x1, ymax = x2,   # Probabilidad en Y
        fill = Riesgo
      )
    ) +
    scale_fill_manual(values = colores, guide = "none") +
    geom_text(
      data = counts1,
      aes(x = y_center, y = x_center, label = conteo1),
      size = 5, color = "black", vjust = 0.5, hjust = 0.5
    ) +
    labs(
      x = "Impacto",
      y = "Probabilidad",
      title = "Matriz de Riesgo Residual"
    ) +
    scale_x_continuous(
      limits = c(0, 5),
      breaks = seq(0.5, 4.5, by = 1),
      labels = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
      expand = expansion(mult = c(0, 0))
    ) +
    scale_y_continuous(
      limits = c(0, 5),
      breaks = seq(0.5, 4.5, by = 1),
      labels = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta"),
      expand = expansion(mult = c(0, 0))
    ) +
    tema_matriz
  
  
  return(list(grafica = ggplotly(matriz_riesgo_residual), tabla_matriz = tabla_matriz))
}





























