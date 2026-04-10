
#Riesgos y Controles por subproceso----
grafica1 <- function(cont_riesgos_controles) {
  
 graph <-  plot_ly(cont_riesgos_controles, x = ~num_riesgos, y = ~Macroproceso, type = 'bar',
                  name = '# Riesgos', orientation = 'h',
                  marker = list(color = '#E7B040')) %>%
  add_trace(x = ~num_controles, name = '# Controles',
            marker = list(color = '#FE4902')) %>%
  layout(xaxis = list(title = '# de Riesgos y Controles'),
         yaxis = list(title = 'Macroproceso'),
         barmode = 'group')
 return (graph)}

# Función Matriz Inherente ----
matriz_inherente_LAFT <- function(controles,riesgos, subproceso, proceso) {
  # riesgos <- dbReadTable(con_pronus_dg, "Riesgos1")
  # proceso = 'Todos'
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

  colores <- c(
    "nulo" = "#00B050", "menor" = "#92D050",
    "moderado" = "#FFFF00", "significativo" = "#FFC000",
    "extremo" = "#FF0000"
  )

  df_contador <- data.frame(
    impacto = rep(1:5, each = 5),
    probabilidad = rep(1:5, times = 5)
  )

  db_floor = db %>%
    mutate(impacto = ceiling(Impacto),
           probabilidad = ceiling(Prob_Ocurrencia)) %>%
    group_by(impacto,probabilidad) %>%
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
      names_from = impacto,
      values_from = conteo
    ) %>%
    arrange(desc(probabilidad))

  # Añadir fila de encabezados
  tabla_matriz <- tabla_matriz %>%
    rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))

  matriz_riesgo_inherente <- ggplot() +
    geom_rect(
      data = datos,
      mapping = aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2, fill = Riesgo)
    ) +
    scale_fill_manual(values = colores) +
    geom_text(
      data = counts1,
      aes(x = x_center, y = y_center, label = conteo1),
      size = 5, color = "black", vjust = 0.5, hjust = 0.5
    ) +
    labs(
      x = "Impacto",
      y = "Probabilidad",
      fill = "Riesgo",
      title = "Matriz de Riesgo Inherente",
      subtitle = "Riesgo LAFT"
    ) +
    theme(
      panel.background = element_rect(fill = "transparent"),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "none",
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.title = element_text(hjust = 0.5, colour = "#A21824", size = 18),
      plot.subtitle = element_text(hjust = 0.5),
      legend.title = element_text(hjust = 0.5, colour = "#A21824", size = 14),
      legend.text = element_text(colour = "#404040"),
      axis.text = element_text(colour = "#707070"),
      text = element_text(colour = "#707070")
    )

  return(list(grafica = ggplotly(matriz_riesgo_inherente), tabla_matriz = tabla_matriz))
}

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
    rename_with(~ c("Severidad Probabilidad/Severidad Impacto", "Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"))
  
  
  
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
    ) +
    guides(fill = "none", colour = "none") +   # <- apaga la guía del fill (y color por si acaso)
    theme(legend.position = "none")   
  
  
  return(list(grafica = ggplotly(matriz_riesgo_inherente), tabla_matriz = tabla_matriz))
}



# Función Matriz Residual ----
matriz_residual_LAFT <- function(controles,riesgos, subproceso, proceso) {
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
  datos <- datos %>%
    mutate(
      x_center = (x1 + x2) / 2,
      y_center = (y1 + y2) / 2
    )

  colores <- c(
    "nulo" = "#00B050", "menor" = "#92D050",
    "moderado" = "#FFFF00", "significativo" = "#FFC000",
    "extremo" = "#FF0000"
  )

  df_contador <- data.frame(
    impacto = rep(1:5, each = 5),
    probabilidad = rep(1:5, times = 5)
  )
  #   db_floor = db %>% 
  #     mutate(impacto = ceiling(Impacto_Residual),
  #            probabilidad = ceiling(Probabilidad_Residual)) %>% 
  #     group_by(impacto,probabilidad) %>% 
  #     reframe(conteo = n())
  
  db_floor = db %>% 
    mutate(probabilidad = case_when(
      Probabilidad_Residual >= 1 ~ floor(Probabilidad_Residual),
      TRUE ~ ceiling(Probabilidad_Residual)
    ),
    impacto = case_when(
      Impacto_Residual >= 1 ~ floor(Impacto_Residual),
      TRUE ~ ceiling(Impacto_Residual)
    )) %>% 
    group_by(impacto,probabilidad) %>%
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
      names_from = impacto,
      values_from = conteo
    ) %>%
    arrange(desc(probabilidad))

  # Añadir fila de encabezados
  tabla_matriz <- tabla_matriz %>%
    rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))

  matriz_riesgo_residual <- ggplot() +
    geom_rect(
      data = datos,
      mapping = aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2, fill = Riesgo)
    ) +
    scale_fill_manual(values = colores) +
    geom_text(
      data = counts1,
      aes(x = x_center, y = y_center, label = conteo1),
      size = 5, color = "black", vjust = 0.5, hjust = 0.5
    ) +
    labs(
      x = "Impacto",
      y = "Probabilidad",
      fill = "Riesgo",
      title = "Matriz de Riesgo residual",
      subtitle = "Riesgo LAFT"
    ) +
    theme(
      panel.background = element_rect(fill = "transparent"),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "none",
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.title = element_text(hjust = 0.5, colour = "#A21824", size = 18),
      plot.subtitle = element_text(hjust = 0.5),
      legend.title = element_text(hjust = 0.5, colour = "#A21824", size = 14),
      legend.text = element_text(colour = "#404040"),
      axis.text = element_text(colour = "#707070"),
      text = element_text(colour = "#707070")
    )
  #db_floor = db
  # # Paso 1: grilla fina
  # grid_fina <- expand.grid(
  #   x = seq(0, 5, by = 0.01),
  #   y = seq(0, 5, by = 0.01)
  # )
  # 
  # # Paso 2: riesgo
  # grid_fina <- grid_fina %>%
  #   mutate(riesgo = x * y,
  #          categoria = case_when(
  #            riesgo > 12 ~ "Inaceptable",
  #            riesgo > 6  ~ "Grave",
  #            riesgo > 2  ~ "Tolerable",
  #            riesgo >= 0 ~ "Aceptable",
  #            TRUE ~ NA_character_
  #          ))
  # 
  # # Colores
  # colores_cat <- c(
  #   "Inaceptable" = "#FF0000",
  #   "Grave" = "#FFC000",
  #   "Tolerable" = "#FFFF00",
  #   "Aceptable" = "#00B050"
  # )
  # 
  # # Paso 3: grafico
  # # Plot: base + puntos
  # ggplot() +
  #   geom_raster(data = grid_fina, aes(x, y, fill = categoria)) +
  #   scale_fill_manual(values = colores_cat) +
  #   # Riesgos graficados encima
  #   geom_point(data = db_floor,
  #              aes(x = Impacto_Residual, y = Probabilidad_Residual),
  #              size = 4, shape = 21, fill = "black", color = "white") +
  #   geom_text(data = db_floor,
  #             aes(x = Impacto_Residual, y = Probabilidad_Residual,
  #                 label = round(Riesgo_Residual,2)),
  #             vjust = -1, color = "black") +
  #   coord_fixed(ratio = 1) +
  #   labs(
  #     
  #     
  #     
  #     title = "Matriz de Riesgo residual",
  #     subtitle = "Riesgo LAFT",
  #     x = "Impacto", y = "Probabilidad"
  #   ) +
  #   theme_minimal()

  return(list(grafica = ggplotly(matriz_riesgo_residual), tabla_matriz = tabla_matriz))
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
    mutate(
      severidad_probabilidad_residual = factor(
        severidad_probabilidad_residual,
        levels = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta"),
        ordered = TRUE
      ),
      severidad_impacto_residual = factor(
        severidad_impacto_residual,
        levels = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
        ordered = TRUE
      )
    ) %>% 
    pivot_wider(
      names_from = severidad_impacto_residual,
      values_from = conteo
    ) %>%
    arrange(desc(severidad_probabilidad_residual))
  
  tabla_matriz <- tabla_matriz %>%
    rename_with(~ c("Severidad Probabilidad Residual/Severidad Impacto Residual", "Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"))
  
  
  # tabla_matriz <- df_contador %>%
  #   mutate(
  #     severidad_probabilidad = factor(
  #       severidad_probabilidad,
  #       levels = c("Nula", "Remoto", "Moderada", "Alta", "Muy Alta"),
  #       ordered = TRUE
  #     ),
  #     severidad_impacto = factor(
  #       severidad_impacto,
  #       levels = c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy Alto"),
  #       ordered = TRUE
  #     )
  #   ) %>%
  #   pivot_wider(
  #     names_from = severidad_impacto,
  #     values_from = conteo
  #   ) %>%
  #   arrange(desc(severidad_probabilidad))
  # 
  # 
  # 
  # # Añadir fila de encabezados
  # tabla_matriz <- tabla_matriz %>%
  #   rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))
  # 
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





# matriz_riesgo_LAFT <- function(controles, riesgos, subproceso, proceso, tipo = c("inherente", "residual")) {
#   tipo <- match.arg(tipo)
#   
#   db <- fn_calificacion_controles_alaga(controles, riesgos)
#   
#   if (proceso != "Todos") {
#     db <- db %>% filter(Detalle_Proceso == proceso)
#   }
#   if (subproceso != "Todos") {
#     db <- db %>% filter(Subproceso == subproceso)
#   }
#   
#   datos <- data.frame(
#     x1 = c(0, 0, 0, 0, 1, 1, 2, 3, 2, 3, 4, 4, 3, 2, 1, 1, 0, 1, 2, 2, 3, 4, 4, 3, 4),
#     x2 = c(1, 1, 1, 1, 2, 2, 3, 4, 3, 4, 5, 5, 4, 3, 2, 2, 1, 2, 3, 3, 4, 5, 5, 4, 5),
#     y1 = c(0, 1, 2, 3, 0, 1, 0, 0, 2, 3, 4, 0, 1, 1, 2, 3, 4, 4, 4, 3, 2, 2, 1, 4, 3),
#     y2 = c(1, 2, 3, 4, 1, 2, 1, 1, 3, 4, 5, 1, 2, 2, 3, 4, 5, 5, 5, 4, 3, 3, 2, 5, 4),
#     Riesgo = c(
#       "menor", "menor", "moderado", "moderado", "menor", "moderado", "moderado", "moderado",
#       "significativo", "extremo", "extremo", "moderado", "significativo", "moderado", "moderado", "significativo",
#       "moderado", "significativo", "extremo", "significativo", "significativo", "extremo",
#       "significativo", "extremo", "extremo"
#     )
#   )
#   
#   colores <- c(
#     "nulo" = "#00B050", "menor" = "#92D050",
#     "moderado" = "#FFFF00", "significativo" = "#FFC000",
#     "extremo" = "#FF0000"
#   )
#   
#   df_contador <- data.frame(
#     impacto = rep(1:5, each = 5),
#     probabilidad = rep(1:5, times = 5)
#   )
#   
#   # Escoger columnas según tipo
#   if (tipo == "inherente") {
#     db_floor <- db %>% 
#       mutate(
#         impacto = pmin(pmax(as.integer(ceiling(Impacto)), 1), 5),
#         probabilidad = pmin(pmax(as.integer(ceiling(Prob_Ocurrencia)), 1), 5)
#       )
#     titulo <- "Matriz de Riesgo Inherente"
#   } else {
#     db_floor <- db %>% 
#       mutate(
#         impacto = pmin(pmax(as.integer(ceiling(Impacto_Residual)), 1), 5),
#         probabilidad = pmin(pmax(as.integer(ceiling(Probabilidad_Residual)), 1), 5)
#       )
#     titulo <- "Matriz de Riesgo Residual"
#   }
#   
#   db_floor <- db_floor %>% 
#     group_by(impacto, probabilidad) %>% 
#     reframe(conteo = n())
#   
#   df_contador <- df_contador %>% left_join(db_floor) %>% mutate(conteo = ifelse(is.na(conteo), 0, conteo))
#   
#   x_center <- rep(seq(0.5, 4.5, by = 1), each = 5)
#   y_center <- rep(seq(0.5, 4.5, by = 1), times = 5)
#   
#   df_resultante <- data.frame(x_center = x_center, y_center = y_center)
#   
#   counts1 <- cbind(df_contador, df_resultante)
#   counts1$conteo1 <- ifelse(counts1$conteo == 0, NA, counts1$conteo)
#   
#   tabla_matriz <- df_contador %>%
#     pivot_wider(
#       names_from = impacto,
#       values_from = conteo
#     ) %>%
#     arrange(desc(probabilidad)) %>%
#     rename_with(~ c("Probabilidad/Impacto", "1", "2", "3", "4", "5"))
#   
#   # agregar la categoría de riesgo a cada celda replicando lo que hacía "datos"
#   df_contador <- df_contador %>%
#   mutate(
#     Riesgo = case_when(
#       # zona verde (nulo / menor)
#       #(probabilidad == 4 & impacto == 1) ~ "nulo",
#       (probabilidad %in% 1:2 & impacto %in% 1:2) ~ "menor",
# 
#       # zona amarilla (moderado)
#       (probabilidad %in% 3:5 & impacto == 1) ~ "moderado",
#       (probabilidad %in% 2:3 & impacto == 2) ~ "moderado",
#       (probabilidad %in% 1:2 & impacto == 3) ~ "moderado",
#       (probabilidad == 1 & impacto %in% 4:5) ~ "moderado",
# 
#       # zona naranja (significativo)
#       (probabilidad %in% 4:5 & impacto == 2) ~ "significativo",
#       (probabilidad %in% 3:4 & impacto == 3) ~ "significativo",
#       (probabilidad %in% 2:3 & impacto == 4) ~ "significativo",
#       (probabilidad == 2 & impacto == 5) ~ "significativo",
# 
#       # zona roja (extremo)
#       (probabilidad == 5 & impacto >= 3) ~ "extremo",
#       (probabilidad == 4 & impacto >= 4) ~ "extremo",
#       (probabilidad == 3 & impacto == 5) ~ "extremo",
# 
#       TRUE ~ "moderado" # fallback de seguridad
#     )
#   )
#   
#   grafico <- ggplot(df_contador, aes(x = impacto, y = probabilidad, fill = Riesgo)) +
#     geom_tile(color = "grey80") +
#     geom_text(aes(label = conteo), color = "black", size = 5, vjust = 0.5, hjust = 0.5) +
#     scale_fill_manual(values = colores) +
#     labs(
#       x = "Impacto",
#       y = "Probabilidad",
#       fill = "Riesgo",
#       title = titulo,
#       subtitle = "Riesgo LAFT"
#     ) +
#     theme(
#       panel.background = element_rect(fill = "transparent"),
#       plot.background = element_rect(fill = "transparent", color = NA),
#       panel.grid.major = element_blank(),
#       panel.grid.minor = element_blank(),
#       legend.position = "none",
#       axis.text.x = element_blank(),
#       axis.ticks.x = element_blank(),
#       axis.text.y = element_blank(),
#       axis.ticks.y = element_blank(),
#       plot.title = element_text(hjust = 0.5, colour = "#A21824", size = 18),
#       plot.subtitle = element_text(hjust = 0.5),
#       legend.title = element_text(hjust = 0.5, colour = "#A21824", size = 14),
#       legend.text = element_text(colour = "#404040"),
#       axis.text = element_text(colour = "#707070"),
#       text = element_text(colour = "#707070")
#     )
# 
#   return(list(grafica = ggplotly(grafico), tabla_matriz = tabla_matriz))
# }


tabla_reactiva_riesgos <- function(riesgos, controles, string){
  
  # controles = dbReadTable(con_pronus_dg, "ControlesInactivos")
  # riesgos = dbReadTable(con_pronus_dg, "RiesgosInactivos")
  # string = "Inactivo"
  if (string == 'Activo') {
    var1 = 'fecha_creacion.x'
    var2 = 'fecha_modificacion.x'
    var3 = 'fecha_creacion.y'
    var4 = 'fecha_modificacion.y'
  } else {
    var1 = 'Fecha_creacion.x'
    var2 = 'Fecha_inactivacion.x'
    var3 = 'Fecha_creacion.y'
    var4 = 'Fecha_inactivacion.y'
  }
  controles = controles %>%
    mutate(
      CC = case_when(
        Clase_Control == 'Automático' ~ 100,
        Clase_Control == 'Semiautomático' ~ 40,
        TRUE ~ 20  # Valor por defecto para cualquier otro caso
      ),
      TC = case_when(
        Tipo_Control == 'Correctivo' ~ 20,
        Tipo_Control == 'Preventivo' ~ 100,
        Tipo_Control == 'Detectivo' ~ 70,
        TRUE ~ 10 
      ),
      DC = case_when(
        Doc_Control == 'Si' ~ 100,
        TRUE ~ 10
      ),
      RE = case_when(
        Resp_Control == 'Si' ~ 100,
        TRUE ~ 20
      ),
      CA = case_when(
        Complejidad_Control == 'Baja' ~ 100,
        Complejidad_Control == 'Media' ~ 40,
        TRUE ~ 10
      ),
      AC = case_when(
        Autoev_Control == 'Continua' ~ 100,
        Autoev_Control == 'Frecuente' ~ 40,
        TRUE ~ 0
      ),
      EA = case_when(
        Evidencia_Aplicacion == 'Conservada' ~ 100,
        Evidencia_Aplicacion == 'No conservada' ~ 40,
        TRUE ~ 10
      )
    ) %>% 
    mutate(calificacion_diseño = TC*0.2 + CC*0.25 + DC*0.1 + EA*0.1 + CA*0.1 + AC*0.15 + RE*0.1)
  
  respuesta <- fn_calificacion_controles_alaga(controles, riesgos) %>%
    left_join(controles, by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Severidad_Riesgo_Residual = calculo_severidad_gestor(Riesgo_Residual),
      calificacion_diseño = calificacion_diseño/100,
      Probabilidad_Acumulada = calificacion_diseño * as.numeric(Mitigacion_Ocurrencia)/100,
      Impacto_Acumulado = calificacion_diseño * as.numeric(Mitigacion_Impacto)/100,
    ) %>% 
    mutate(across(
      all_of(c(var1, var2, var3, var4)),
      ~ format(as.POSIXct(.x, tz = "UTC"), tz = "America/Bogota", format = "%Y-%m-%d %H:%M")
    )) %>%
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
    Severidad = case_when(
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
      Severidad_Riesgo_Residual = case_when(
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
    )
  respuesta_ordenada <- respuesta %>%
    mutate(ID_Riesgo = as.numeric(gsub("R", "", ID_Riesgo))) %>%  # Eliminar la "R" y convertir a número
    arrange(ID_Riesgo) %>% 
    distinct(ID_Riesgo_Subproceso, .keep_all = T)
  
  return(respuesta_ordenada)
}


tabla_reactiva_riesgos_completa <- function(){
  
  riesgos <- Riesgos1
  
  controles <- Controles1 %>%
    mutate(
      CC = case_when(
        Clase_Control == "Automático" ~ 100,
        Clase_Control == "Semiautomático" ~ 40,
        TRUE ~ 20
      ),
      TC = case_when(
        Tipo_Control == "Correctivo" ~ 20,
        Tipo_Control == "Preventivo" ~ 100,
        Tipo_Control == "Detectivo" ~ 70,
        TRUE ~ 10
      ),
      DC = case_when(
        Doc_Control == "Si" ~ 100,
        TRUE ~ 10
      ),
      RE = case_when(
        Resp_Control == "Si" ~ 100,
        TRUE ~ 20
      ),
      CA = case_when(
        Complejidad_Control == "Baja" ~ 100,
        Complejidad_Control == "Media" ~ 40,
        TRUE ~ 10
      ),
      AC = case_when(
        Autoev_Control == "Continua" ~ 100,
        Autoev_Control == "Frecuente" ~ 40,
        TRUE ~ 0
      ),
      EA = case_when(
        Evidencia_Aplicacion == "Conservada" ~ 100,
        Evidencia_Aplicacion == "No conservada" ~ 40,
        TRUE ~ 10
      ),
      calificacion_diseño = TC * 0.2 + CC * 0.25 + DC * 0.1 + EA * 0.1 + CA * 0.1 + AC * 0.15 + RE * 0.1
    )
  
  respuesta <- fn_calificacion_controles_alaga(controles, riesgos) %>%
    left_join(controles, by = "ID_Riesgo_Subproceso") %>% 
    mutate(
      Severidad_Riesgo_Residual = calculo_severidad_gestor(Riesgo_Residual),
      calificacion_diseño = round(calificacion_diseño / 100, 2),
      Probabilidad_Acumulada = round(calificacion_diseño * suppressWarnings(as.numeric(Mitigacion_Ocurrencia)) / 100, 2),
      Impacto_Acumulado = round(calificacion_diseño * suppressWarnings(as.numeric(Mitigacion_Impacto)) / 100, 2),
      
      fecha_creacion.x = format(
        as.POSIXct(fecha_creacion.x, tz = "UTC"),
        tz = "America/Bogota",
        format = "%Y-%m-%d %H:%M:%S"
      ),
      fecha_modificacion.x = format(
        as.POSIXct(fecha_modificacion.x, tz = "UTC"),
        tz = "America/Bogota",
        format = "%Y-%m-%d %H:%M:%S"
      ),
      fecha_creacion.y = format(
        as.POSIXct(fecha_creacion.y, tz = "UTC"),
        tz = "America/Bogota",
        format = "%Y-%m-%d %H:%M:%S"
      ),
      fecha_modificacion.y = format(
        as.POSIXct(fecha_modificacion.y, tz = "UTC"),
        tz = "America/Bogota",
        format = "%Y-%m-%d %H:%M:%S"
      )
    )
  
  respuesta_ordenada <- respuesta %>%
    mutate(ID_Riesgo = as.numeric(gsub("R", "", ID_Riesgo))) %>% 
    arrange(ID_Riesgo)
  
  return(respuesta_ordenada)
}

calculo_severidad_gestor <- Vectorize(function(riesgo) {
  if (is.na(riesgo)) return(NA_character_)
  if (riesgo >= 0 & riesgo <= 2) {
    return("Riesgo Aceptable")
  } else if (riesgo > 2 & riesgo <= 6) {
    return("Riesgo Tolerable")
  } else if (riesgo > 6 & riesgo <= 12) {
    return("Riesgo Grave")
  } else {
    return("Riesgo Inaceptable")
  }
})


# Fechas Eros ------------------------------------------------------------------

mes_trimestre <- function(fecha) {
  sapply(quarter(fecha), function(q) {
    switch(q,
           "1" = "-01",
           "2" = "-04",
           "3" = "-07",
           "4" = "-10"
    )
  })
}



# Dataframe descarga eros -------------------------------------------------

fn_df_tabla_ero <- function(ERO, eros_pendientes, riesgos_colte) {
  # ERO <- dbReadTable(con_pronus_dg, "EROS")
  # eros_pendientes = dbReadTable(con_pronus_dg, "CasosEROS")
  # riesgos_colte = dbReadTable(con_pronus_dg, "Riesgos1")
  
  min_fechas <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    summarise(FechaReportado_min = min(FechaReportado, na.rm = TRUE), .groups = "drop") %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso))))
  
  registrado_inicial = eros_pendientes %>% 
    group_by(ID_Caso) %>%
    filter(Iteracion == min(Iteracion)) %>% 
    reframe(registrado = Usuario) %>% 
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso))))
  
  contabilidad <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    filter(!is.na(TipoPerdida)) %>%
    mutate(CuentaPUCperdida = paste(na.omit(CuentaPUCperdida), collapse = ", "),
           CuentaPUCotros = paste(na.omit(CuentaPUCotros), collapse = ", "),
           CuentaPUCseguros = paste(na.omit(CuentaPUCseguros), collapse = ", "),
           QBruta = sum(QBruta),
           RTotal = sum(RTotal),
           Pneta = sum(Pneta),
           QOtros = sum(QOtros),
           QSeguros = sum(QSeguros),
           Recup = ifelse(
             any(RTotal > 0), 'Sí', 'No'
           ),
           FechaRegistro = paste(unique(na.omit(FechaRegistro)), collapse = ", "),
           FechaRecuperacion = paste(unique(na.omit(FechaRecuperacion)), collapse = ", "),
           FechaRecuperacionOtros = paste(unique(na.omit(FechaRecuperacionOtros)), collapse = ", ")) %>%
    filter(FechaReportado == max(FechaReportado)) %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso)))
    )
  
  eros_pendiente_ajustados <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    filter(Iteracion == max(Iteracion)) %>%
    ungroup() %>% 
    select(-FechaReportado) %>% 
    filter(Estado != 'Cerrado') %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso)))) %>% 
    rename(ID_Ero = ID_Caso,
           Nombre = GestorCaso,
           Zona_geografica = Municipio,
           Codigo_riesgo = Riesgo,
           RegistradoPor = Usuario) %>% 
    left_join(riesgos_colte %>% 
                select(ID_Riesgo_Subproceso, Detalle, RelacionadoCon, Tipo_Impacto),
              by = c('Codigo_riesgo' = 'ID_Riesgo_Subproceso')) %>% 
    rename(detalle_riesgo = Detalle,
           tipo_impacto = Tipo_Impacto) %>% 
    select(-TipoPerdida, -FechaRegistro, -Divisa, -QBruta, -Recup, -FechaRecuperacion,
           -QSeguros, -QOtros, -RTotal, -Pneta, -CuentaPUCperdida, -CuentaPUCseguros,
           -CuentaPUCotros, -Divisa_seguros, -Divisa_otros, -FechaRecuperacionOtros) %>% 
    left_join(contabilidad %>% 
                select(ID_Caso, TipoPerdida, FechaRegistro, Divisa, QBruta, Recup, FechaRecuperacion,
                       QSeguros, QOtros, RTotal, Pneta, CuentaPUCperdida, CuentaPUCseguros,
                       CuentaPUCotros, Divisa_seguros, Divisa_otros, FechaRecuperacionOtros),
              by = c('ID_Ero' = 'ID_Caso')) %>% 
    left_join(min_fechas, by = c('ID_Ero' = 'ID_Caso')) %>%
    left_join(organigrama %>% 
                select(Subproceso, ID_Subproceso, ID_Proceso), by = c("Proceso" = "ID_Subproceso")) %>% 
    left_join(registrado_inicial, by = c('ID_Ero' = 'ID_Caso')) %>% 
    select(-RegistradoPor) %>% 
    rename(RegistradoPor = registrado) %>% 
    mutate(nombre_subproceso = str_to_title(Subproceso),
           Proceso = ID_Proceso,
           FechaReportado = FechaReportado_min) %>% 
    select(-FechaReportado_min, -Subproceso, -ID_Proceso)
  
  columnas_faltantes <- c("Requiere_plan", "Descripcion_plan", "responsable_plan", "controles_creados", 
                          "controles_fallados", "subproceso_plan", "riesgo_materializado", "evento_relacionado", 
                          "aplicativos_afectados", "afecta_continuidad", "causa_evento")
  
  for (col in columnas_faltantes) {
    eros_pendiente_ajustados[[col]] <- NA
  }
  
  columnas <- c("ID_Ero", "Tipo", "Nombre", "FechaI", 
                "FechaF", "FechaD", "RON1", "RON2", 
                "RON3", "Linea1", "Linea2", "Proceso", 
                "Descripcion_Ero", "Producto", "TipoPerdida", "FechaRegistro", 
                "Divisa", "QBruta", "FechaRecuperacion", "QSeguros", 
                "QOtros", "Zona_geografica", "Prioridad", "Area", 
                "Canal", "RTotal", "Pneta", "Recup", 
                "FechaReportado", "Estado", "Codigo_riesgo", "detalle_riesgo", 
                "RelacionadoCon", "CuentaPUCperdida", "CuentaPUCotros", "CuentaPUCseguros", 
                "FechaRecuperacionOtros", "RegistradoPor", "Requiere_plan", "Descripcion_plan", 
                "responsable_plan", "controles_creados", "controles_fallados", "subproceso_plan", 
                "riesgo_materializado", "evento_relacionado", "aplicativos_afectados", "afecta_continuidad", 
                "causa_evento", "tipo_impacto", "nombre_subproceso")
  
  eros_pendiente_ajustados = eros_pendiente_ajustados[, columnas]
  
  ERO = ERO %>% 
    mutate(Requiere_plan = as.character(Requiere_plan),
           FechaRegistro = as.character(FechaRegistro),
           FechaRecuperacion = as.character(FechaRecuperacion),
           FechaRecuperacionOtros = as.character(FechaRecuperacionOtros), 
           ID_Ero = as.numeric(ID_Ero))
  
  eros_pendiente_ajustados <- eros_pendiente_ajustados %>%
    mutate(across(all_of(columnas_faltantes), as.character),
           ID_Ero = as.numeric(ID_Ero))
  
  # Asegurar que eros_pendiente_ajustados tenga los mismos tipos de columnas que ERO
  for (col in intersect(names(ERO), names(eros_pendiente_ajustados))) {
    tipo_ero <- typeof(ERO[[col]])
    
    eros_pendiente_ajustados[[col]] <- switch(
      tipo_ero,
      "character" = as.character(eros_pendiente_ajustados[[col]]),
      eros_pendiente_ajustados[[col]]  # por defecto, sin convertir
    )
  }
  
  ERO <- ERO %>%
    bind_rows(eros_pendiente_ajustados) %>% 
    mutate(Nombre = ifelse(Nombre == "NA", Nombre, str_to_title(Nombre)), 
           RegistradoPor = ifelse(RegistradoPor == "SAC-E", RegistradoPor, str_to_title(RegistradoPor)))
  
  return(ERO)
}


fn_df_tabla_ero2 <- function(ERO, eros_pendientes, riesgos_colte, riesgos_inactivos) {
  # ERO <- dbReadTable(con_pronus_dg, "EROS")
  # eros_pendientes = dbReadTable(con_pronus_dg, "CasosEROS")
  # riesgos_colte = dbReadTable(con_pronus_dg, "Riesgos1")
  
  min_fechas <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    summarise(FechaReportado_min = min(FechaReportado, na.rm = TRUE), .groups = "drop") %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso))))
  
  registrado_inicial = eros_pendientes %>% 
    group_by(ID_Caso) %>%
    filter(Iteracion == min(Iteracion)) %>% 
    reframe(registrado = Usuario) %>% 
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso))))
  
  contabilidad <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    filter(!is.na(TipoPerdida)) %>%
    mutate(CuentaPUCperdida = paste(na.omit(CuentaPUCperdida), collapse = ", "),
           CuentaPUCotros = paste(na.omit(CuentaPUCotros), collapse = ", "),
           CuentaPUCseguros = paste(na.omit(CuentaPUCseguros), collapse = ", "),
           QBruta = sum(QBruta),
           RTotal = sum(RTotal),
           Pneta = sum(Pneta),
           QOtros = sum(QOtros),
           QSeguros = sum(QSeguros),
           Recup = ifelse(
             any(RTotal > 0), 'Sí', 'No'
           ),
           FechaRegistro = paste(unique(na.omit(FechaRegistro)), collapse = ", "),
           FechaRecuperacion = paste(unique(na.omit(FechaRecuperacion)), collapse = ", "),
           FechaRecuperacionOtros = paste(unique(na.omit(FechaRecuperacionOtros)), collapse = ", ")) %>%
    filter(FechaReportado == max(FechaReportado)) %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso)))
    )
  
  riesgos_colte_completo_activos = riesgos_colte %>% 
    select(ID_Riesgo_Subproceso, Detalle, RelacionadoCon, Tipo_Impacto)
  
  riesgos_colte_completo_inactivos = riesgos_inactivos %>% 
    select(ID_Riesgo_Subproceso, Detalle, RelacionadoCon, Tipo_Impacto)
  
  riesgos_completos_colte = riesgos_colte_completo_activos %>%
    bind_rows(riesgos_colte_completo_inactivos)
  
  eros_pendiente_ajustados <- eros_pendientes %>%
    group_by(ID_Caso) %>%
    filter(Iteracion == max(Iteracion)) %>%
    ungroup() %>% 
    select(-FechaReportado) %>% 
    filter(Estado != 'Cerrado') %>%
    mutate(ID_Caso = as.character(as.integer(gsub("[^0-9]", "", ID_Caso)))) %>% 
    rename(ID_Ero = ID_Caso,
           Nombre = GestorCaso,
           Zona_geografica = Municipio,
           Codigo_riesgo = Riesgo,
           RegistradoPor = Usuario) %>% 
    left_join(riesgos_completos_colte %>% 
                select(ID_Riesgo_Subproceso, Detalle, RelacionadoCon, Tipo_Impacto),
              by = c('Codigo_riesgo' = 'ID_Riesgo_Subproceso')) %>% 
    rename(detalle_riesgo = Detalle,
           tipo_impacto = Tipo_Impacto) %>% 
    select(-TipoPerdida, -FechaRegistro, -Divisa, -QBruta, -Recup, -FechaRecuperacion,
           -QSeguros, -QOtros, -RTotal, -Pneta, -CuentaPUCperdida, -CuentaPUCseguros,
           -CuentaPUCotros, -Divisa_seguros, -Divisa_otros, -FechaRecuperacionOtros) %>% 
    left_join(contabilidad %>% 
                select(ID_Caso, TipoPerdida, FechaRegistro, Divisa, QBruta, Recup, FechaRecuperacion,
                       QSeguros, QOtros, RTotal, Pneta, CuentaPUCperdida, CuentaPUCseguros,
                       CuentaPUCotros, Divisa_seguros, Divisa_otros, FechaRecuperacionOtros),
              by = c('ID_Ero' = 'ID_Caso')) %>% 
    left_join(min_fechas, by = c('ID_Ero' = 'ID_Caso')) %>%
    left_join(organigrama %>% 
                select(Subproceso, ID_Subproceso, ID_Proceso), by = c("Proceso" = "ID_Subproceso")) %>% 
    left_join(registrado_inicial, by = c('ID_Ero' = 'ID_Caso')) %>% 
    select(-RegistradoPor) %>% 
    rename(RegistradoPor = registrado) %>% 
    mutate(nombre_subproceso = str_to_title(Subproceso),
           Proceso = ID_Proceso,
           FechaReportado = FechaReportado_min) %>% 
    select(-FechaReportado_min, -Subproceso, -ID_Proceso)
  
  columnas_faltantes <- c("Requiere_plan", "Descripcion_plan", "responsable_plan", "controles_creados", 
                          "controles_fallados", "subproceso_plan", "riesgo_materializado", "evento_relacionado", 
                          "aplicativos_afectados", "afecta_continuidad", "causa_evento")
  
  for (col in columnas_faltantes) {
    eros_pendiente_ajustados[[col]] <- NA
  }
  
  columnas <- c("ID_Ero", "Tipo", "Nombre", "FechaI", 
                "FechaF", "FechaD", "RON1", "RON2", 
                "RON3", "Linea1", "Linea2", "Proceso", 
                "Descripcion_Ero", "Producto", "TipoPerdida", "FechaRegistro", 
                "Divisa", "QBruta", "FechaRecuperacion", "QSeguros", 
                "QOtros", "Zona_geografica", "Prioridad", "Area", 
                "Canal", "RTotal", "Pneta", "Recup", 
                "FechaReportado", "Estado", "Codigo_riesgo", "detalle_riesgo", 
                "RelacionadoCon", "CuentaPUCperdida", "CuentaPUCotros", "CuentaPUCseguros", 
                "FechaRecuperacionOtros", "RegistradoPor", "Requiere_plan", "Descripcion_plan", 
                "responsable_plan", "controles_creados", "controles_fallados", "subproceso_plan", 
                "riesgo_materializado", "evento_relacionado", "aplicativos_afectados", "afecta_continuidad", 
                "causa_evento", "tipo_impacto", "nombre_subproceso")
  
  eros_pendiente_ajustados = eros_pendiente_ajustados[, columnas]
  
  ERO = ERO %>% 
    mutate(Requiere_plan = as.character(Requiere_plan),
           FechaRegistro = as.character(FechaRegistro),
           FechaRecuperacion = as.character(FechaRecuperacion),
           FechaRecuperacionOtros = as.character(FechaRecuperacionOtros), 
           ID_Ero = as.numeric(ID_Ero))
  
  eros_pendiente_ajustados <- eros_pendiente_ajustados %>%
    mutate(across(all_of(columnas_faltantes), as.character),
           ID_Ero = as.numeric(ID_Ero))
  
  # Asegurar que eros_pendiente_ajustados tenga los mismos tipos de columnas que ERO
  for (col in intersect(names(ERO), names(eros_pendiente_ajustados))) {
    tipo_ero <- typeof(ERO[[col]])
    
    eros_pendiente_ajustados[[col]] <- switch(
      tipo_ero,
      "character" = as.character(eros_pendiente_ajustados[[col]]),
      eros_pendiente_ajustados[[col]]  # por defecto, sin convertir
    )
  }
  
  ERO <- ERO %>%
    bind_rows(eros_pendiente_ajustados) %>% 
    mutate(Nombre = ifelse(Nombre == "NA", Nombre, str_to_title(Nombre)), 
           RegistradoPor = ifelse(RegistradoPor == "SAC-E", RegistradoPor, str_to_title(RegistradoPor)))
  
  return(ERO)
}



fn_df_descarga_ero <- function(ERO, plan_accion_pendiente, organigrama) {
  plan_accion_pendiente2 <- plan_accion_pendiente %>%
    arrange(ID) %>% 
    separate_rows(ERO, sep = ",") %>%
    mutate(Requiere_plan = "Si",
           Estado_plan = ifelse(FechaFin > Sys.time(), "Vigente", "Vencido")) %>%
    left_join(organigrama %>% 
                select(Macroproceso, Detalle_Proceso, Subproceso, ID_Subproceso), by = 'Subproceso') %>% 
    rename(FechaRegistro_plan = FechaRegistro,
           Area_plan_ = Area,
           Requiere_plan_accion = Requiere_plan,
           Estado_plan_ = Estado_plan) %>% 
    group_by(ERO) %>%
    slice(1) %>%
    ungroup() %>% 
    mutate(ERO = as.numeric(ERO))
  
  
  # Crear las columnas faltantes en ERO para evitar errores de "no encontrado"
  columnas_nuevas <- c(
    "Fecha_creacion_plan", "Fecha_fin_plan", "objetivos_plan",
    "Seguimiento_plan", "Area_plan", "Estado_plan"
  )
  
  # Crear las columnas faltantes en ERO y llenarlas con NA inicialmente
  ERO[columnas_nuevas] <- NA
  
  # Unir los datos de ERO con plan_accion_pendiente2
  ERO <- ERO %>%
    left_join(plan_accion_pendiente2, by = c("ID_Ero" = "ERO")) %>%
    mutate(
      Fecha_creacion_plan = coalesce(Fecha_creacion_plan, FechaRegistro_plan),
      Fecha_fin_plan = coalesce(Fecha_fin_plan, FechaFin),
      Descripcion_plan = coalesce(Descripcion_plan, Descripcion),
      objetivos_plan = coalesce(objetivos_plan, Objetivo),
      responsable_plan = coalesce(responsable_plan, Responsable),
      Seguimiento_plan = coalesce(Seguimiento_plan, Seguimiento),
      Area_plan = coalesce(Area_plan, Area_plan_),
      Estado_plan = coalesce(
        Estado_plan_,
        ifelse(FechaFin > Sys.time(), "Vigente", "Vencido")
      ),
      controles_creados = coalesce(controles_creados, Contcreados),
      controles_fallados = coalesce(controles_fallados, Contfallados),
      subproceso_plan = coalesce(subproceso_plan, ID_Subproceso),
      riesgo_materializado = coalesce(riesgo_materializado, Riesgo),
      aplicativos_afectados = coalesce(aplicativos_afectados, Appafectados),
      afecta_continuidad = coalesce(afecta_continuidad, Continuidad),
      causa_evento = coalesce(causa_evento, causa)
    ) %>%
    mutate(
      FechaReportado = format(as.POSIXct(FechaReportado, tz = "UTC"), tz = "America/Bogota", "%Y-%m-%d"),
      FechaI = format(
        as.POSIXct(FechaI, tz = "UTC", tryFormats = c(
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%d"
        )),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      ),
      FechaF = format(
        as.POSIXct(FechaF, tz = "UTC", tryFormats = c(
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%d"
        )),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      ),
      FechaD = format(
        as.POSIXct(FechaD, tz = "UTC", tryFormats = c(
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%d"
        )),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      ),
      FechaRegistro = format(
        as.POSIXct(
          ifelse(is.na(FechaRegistro) | FechaRegistro == "" | grepl(",", FechaRegistro), NA_character_, FechaRegistro),
          tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")
        ),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      ),
      FechaRecuperacion = format(
        as.POSIXct(
          ifelse(is.na(FechaRecuperacion) | FechaRecuperacion == "" | grepl(",", FechaRecuperacion), NA_character_, FechaRecuperacion),
          tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")
        ),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      ),
      FechaRecuperacionOtros = format(
        as.POSIXct(
          ifelse(is.na(FechaRecuperacionOtros) | FechaRecuperacionOtros == "" | grepl(",", FechaRecuperacionOtros), NA_character_, FechaRecuperacionOtros),
          tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")
        ),
        tz = "America/Bogota", "%Y-%m-%d %H:%M:%S"
      )
    ) %>%
    mutate(across(
      c(QSeguros, QOtros, RTotal, Pneta),#, CuentaPUCperdida, CuentaPUCotros, CuentaPUCseguros),
      ~ as.numeric(.x)
    ))
  
  plan_accion_eventos <- plan_accion_pendiente %>%
    separate_rows(ERO, sep = ",") %>%
    left_join(plan_accion_pendiente, by = "ID", suffix = c("", "_completo")) %>%
    rename(evento_relacionado = ERO_completo) %>% 
    select(ERO, evento_relacionado) %>% 
    mutate(ERO = as.numeric(ERO))
  
  
  ERO <- ERO %>%
    left_join(plan_accion_eventos, by = c("ID_Ero" = "ERO")) %>%
    mutate(evento_relacionado = coalesce(evento_relacionado.x, evento_relacionado.y)) %>%
    select(-evento_relacionado.x, -evento_relacionado.y)
  
  
  cols <- c("FechaReportado", "ID_Ero", "Tipo","Nombre", "Estado","Codigo_riesgo", "Proceso", "nombre_subproceso", "detalle_riesgo", "RON1",
            "RON2", "RON3", "Canal", "Zona_geografica", "tipo_impacto", "RelacionadoCon", "QBruta", "QSeguros", "QOtros", "RTotal", "Pneta",
            "Descripcion_Ero", "Area", "FechaI", "FechaF", "FechaD", "Linea1","Linea2", "TipoPerdida",
            "Producto", "Divisa", "CuentaPUCperdida", "CuentaPUCotros", "CuentaPUCseguros", "FechaRegistro", 
            "FechaRecuperacion", "FechaRecuperacionOtros", "RegistradoPor", "Prioridad", "Fecha_creacion_plan", "Requiere_plan",
            "Fecha_fin_plan", "Descripcion_plan", "objetivos_plan", "responsable_plan", "Seguimiento_plan", "Estado_plan", "Area_plan",
            "controles_creados", "controles_fallados", "subproceso_plan", "Subproceso", "Macroproceso", "Detalle_Proceso", "riesgo_materializado", "evento_relacionado",
            "aplicativos_afectados", "afecta_continuidad", "causa_evento")
  # Mantener únicamente las columnas en el orden deseado (opcional)
  ERO <- ERO %>% select(all_of(cols)) %>% 
    arrange(ID_Ero)
  
  ERO = ERO[,cols]
  
  return(ERO)
}


# Funcion riesgo controles ------------------------------------------------

fn_cambiar_nombre_ryc <- function(matriz_descarga) {
  
  cols <- c("ID_Riesgo", "Materializado", "ID_Riesgo_Subproceso", "ID_Macroproceso", "Macroproceso", "ID_Proceso", "Detalle_Proceso",
            "ID_Subproceso", "Subproceso", "Detalle","Responsable_riesgo", "N1", "N2", "N3", "Tipo_Impacto", "RelacionadoCon", "Generador",
            "Prob_Ocurrencia", "Impacto", "Riesgo_Inherente", "Severidad", "Tratamiento", "ID_Control","Controln", "Detalle_Control", 
            "Clase_Control", "CC", "Tipo_Control", "TC", "Doc_Control", "DC", "Resp_Control", "RE", "Complejidad_Control", "CA", "Autoev_Control", "AC",
            "Evidencia_Aplicacion", "EA", "calificacion_diseño", "fecha_creacion.x", "fecha_modificacion.x", "Mitigacion_Ocurrencia", "Mitigacion_Impacto", "Probabilidad_Acumulada", 
            "Impacto_Acumulado", "Probabilidad_Residual", "Impacto_Residual", "Riesgo_Residual", "Severidad_Riesgo_Residual", 
            "Responsable_control", "fecha_creacion.y", "fecha_modificacion.y")
  
  
  matriz_descarga = matriz_descarga[, cols]
  print('paso2')
  
  matriz_descarga <- matriz_descarga %>%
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
      Severidad = case_when(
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
      Severidad_Riesgo_Residual = case_when(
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
    select("ID_Riesgo", "Materializado", "ID_Riesgo_Subproceso", "ID_Macroproceso", "Macroproceso", "ID_Proceso", "Detalle_Proceso",
  "ID_Subproceso", "Subproceso", "Detalle","Responsable_riesgo", "N1", "N2", "N3", "Tipo_Impacto", "RelacionadoCon", "Generador",
  "Prob_Ocurrencia","severidad_probabilidad", "Impacto","severidad_impacto", "Riesgo_Inherente", "Severidad", "Tratamiento", "ID_Control","Controln", "Detalle_Control", 
  "Clase_Control", "CC", "Tipo_Control", "TC", "Doc_Control", "DC", "Resp_Control", "RE", "Complejidad_Control", "CA", "Autoev_Control", "AC",
  "Evidencia_Aplicacion", "EA", "calificacion_diseño", "fecha_creacion.x", "fecha_modificacion.x", "Mitigacion_Ocurrencia", "Mitigacion_Impacto", "Probabilidad_Acumulada", 
  "Impacto_Acumulado", "Probabilidad_Residual","severidad_probabilidad_residual", "Impacto_Residual","severidad_impacto_residual", "Riesgo_Residual", "Severidad_Riesgo_Residual", 
  "Responsable_control", "fecha_creacion.y", "fecha_modificacion.y")
  
  
  
  
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Proceso"] <- "ID Proceso"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "severidad_probabilidad"] <- "Severidad Probabilidad de Ocurrencia"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "severidad_impacto"] <- "Severidad Impacto"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "severidad_probabilidad_residual"] <- "Severidad Probabilidad Residual"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "severidad_impacto_residual"] <- "Severidad Impacto Residual"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Severidad"] <- "Severidad Riesgo Inherente"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Severidad_Riesgo_Residual"] <- "Severidad Riesgo Residual"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Generador"] <- "Agente Generador"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Prob_Ocurrencia"] <- "Probabilidad de Ocurrencia"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Controln"] <- "Nombre del Control"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Doc_Control"] <- "Documentacion del Control"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Resp_Control"] <- "Responsabilidad Ejecucion"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Autoev_Control"] <- "Autoevaluacion de Aplicación"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "N1"] <- "Nivel 1"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "N2"] <- "Nivel 2"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "N3"] <- "Nivel 3"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Detalle"] <- "Detalle del Riesgo"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Nivel_Inherente"] <- "Severidad"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "RelacionadoCon"] <- "Relacionado Con"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Responsable_riesgo"] <- "Responsable del Riesgo"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "calificacion_diseño"] <- "Calificación del Diseño"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Probabilidad_Acumulada"] <- "Mitigación de Ocurrencia Acumulado"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "Impacto_Acumulado"] <- "Mitigación de Impacto Acumulado"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "fecha_creacion.x"] <- "Fecha Creación Riesgo"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "fecha_creacion.y"] <- "Fecha Creación Controles"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "fecha_modificacion.x"] <- "Fecha Modificación Riesgo"
  colnames(matriz_descarga)[colnames(matriz_descarga) == "fecha_modificacion.y"] <- "Fecha Modificación Controles"
  
  matriz_descarga <- matriz_descarga %>%
    dplyr::filter(!is.na(ID_Control) & ID_Control != "")

  
  
  return(matriz_descarga)
}
