# ── IPI Nuevo Server ─────────────────────────────────────────────────────────

# 1. Poblar selector de Fecha_Corte ───────────────────────────────────────────
observe({
  fechas_disponibles <- sort(
    unique(df_variables_historico$Fecha_Corte),
    decreasing = TRUE
  )
  updateSelectInput(
    session,
    "ipi_nuevo_fecha_corte",
    choices  = as.character(fechas_disponibles),
    selected = as.character(fechas_disponibles[1])
  )
})

# 2. Reactive central de datos filtrados por Fecha_Corte ──────────────────────
ipi_datos <- reactive({
  req(input$ipi_nuevo_fecha_corte)
  fc <- as.Date(input$ipi_nuevo_fecha_corte)
  list(
    variables    = df_variables_historico |>
      filter(Fecha_Corte == fc),
    eventos      = eventos_historico |>
      filter(Fecha_Corte == fc),
    ab_acumulado = tabla_ab_acumulado_nivel_v_historico |>
      filter(Fecha_Corte == fc),
    final_anual  = tabla_final_anual_v_historico |>
      filter(Fecha_Corte == fc)
  )
})

# 3. KPIs ─────────────────────────────────────────────────────────────────────
output$ipi_kpi_promedio5y <- renderUI({
  vars <- ipi_datos()$variables
  req(nrow(vars) > 0)
  valueBox(
    value    = scales::label_number(
      big.mark = ".", decimal.mark = ","
    )(vars$Promedio5Y),
    subtitle = "Promedio 5 A\u00f1os",
    color    = "red",
    icon     = icon("chart-line"),
    width    = NULL
  )
})

output$ipi_kpi_cp <- renderUI({
  vars <- ipi_datos()$variables
  req(nrow(vars) > 0)
  valueBox(
    value    = scales::label_number(
      big.mark = ".", decimal.mark = ","
    )(vars$CP),
    subtitle = "Componente de P\u00e9rdida (CP)",
    color    = "red",
    icon     = icon("triangle-exclamation"),
    width    = NULL
  )
})

output$ipi_kpi_c <- renderUI({
  vars <- ipi_datos()$variables
  req(nrow(vars) > 0)
  valueBox(
    value    = round(vars$C, 4),
    subtitle = "Valor C",
    color    = "orange",
    icon     = icon("percent"),
    width    = NULL
  )
})

output$ipi_kpi_ipi <- renderUI({
  vars <- ipi_datos()$variables
  req(nrow(vars) > 0)
  valueBox(
    value    = round(vars$IPI, 4),
    subtitle = "IPI",
    color    = "orange",
    icon     = icon("gauge"),
    width    = NULL
  )
})

# 4. Tablas ───────────────────────────────────────────────────────────────────
output$ipi_tabla_eventos <- renderReactable({
  df <- ipi_datos()$eventos |> select(-Fecha_Corte)
  fmt_num <- colFormat(separators = TRUE, digits = 0)
  reactable(
    df,
    striped         = TRUE,
    highlight       = TRUE,
    bordered        = TRUE,
    defaultPageSize = 15,
    resizable       = TRUE,
    columns = list(
      eventos              = colDef(name = "Evento"),
      monto_perdida        = colDef(
        name = "Monto P\u00e9rdida", format = fmt_num
      ),
      `monto recuperación` = colDef(
        name = "Monto Recuperaci\u00f3n", format = fmt_num
      ),
      anio_perdida         = colDef(name = "A\u00f1o P\u00e9rdida"),
      anio_recuperacion    = colDef(name = "A\u00f1o Recuperaci\u00f3n"),
      NETO1                = colDef(name = "Neto 1", format = fmt_num),
      NETO2                = colDef(name = "Neto 2", format = fmt_num),
      a                    = colDef(name = "Comp. A"),
      b                    = colDef(name = "Comp. B"),
      mes_anio             = colDef(name = "Mes/A\u00f1o"),
      NIVEL2               = colDef(name = "Nivel 2")
    )
  )
})

output$ipi_tabla_ab_acumulado <- renderReactable({
  df <- ipi_datos()$ab_acumulado |> select(-Fecha_Corte)
  fmt_num <- colFormat(separators = TRUE, digits = 0)
  reactable(
    df,
    striped         = TRUE,
    highlight       = TRUE,
    bordered        = TRUE,
    defaultPageSize = 15,
    resizable       = TRUE,
    columns = list(
      tipo              = colDef(name = "Tipo"),
      NIVEL2            = colDef(name = "Nivel 2"),
      anio_acumulacion  = colDef(name = "A\u00f1o Acumulaci\u00f3n"),
      anio_perdida      = colDef(name = "A\u00f1o P\u00e9rdida"),
      anio_recuperacion = colDef(name = "A\u00f1o Recuperaci\u00f3n"),
      BRUTA             = colDef(name = "Bruta", format = fmt_num),
      RECUP             = colDef(name = "Recuperaci\u00f3n",
                                 format = fmt_num),
      NETO              = colDef(name = "Neto", format = fmt_num)
    )
  )
})

output$ipi_tabla_final_anual <- renderReactable({
  df <- ipi_datos()$final_anual |> select(-Fecha_Corte)
  fmt_num <- colFormat(separators = TRUE, digits = 0)
  reactable(
    df,
    striped         = TRUE,
    highlight       = TRUE,
    bordered        = TRUE,
    defaultPageSize = 10,
    resizable       = TRUE,
    columns = list(
      Anio_bucket = colDef(name = "A\u00f1o"),
      total_a     = colDef(name = "Total A", format = fmt_num),
      total_b     = colDef(name = "Total B", format = fmt_num),
      total_anual = colDef(name = "Total Anual", format = fmt_num)
    )
  )
})

# 5. Descarga Excel ───────────────────────────────────────────────────────────
output$ipi_download_excel <- downloadHandler(
  filename = function() {
    paste0("IPI_Nuevo_", input$ipi_nuevo_fecha_corte, ".xlsx")
  },
  content = function(file) {
    show("ipi_loading_download")
    on.exit(hide("ipi_loading_download"))

    datos <- ipi_datos()
    wb    <- createWorkbook()

    addWorksheet(wb, "Variables")
    writeData(wb, "Variables", datos$variables)

    addWorksheet(wb, "Eventos")
    writeData(wb, "Eventos", datos$eventos)

    addWorksheet(wb, "AB Acumulado Nivel")
    writeData(wb, "AB Acumulado Nivel", datos$ab_acumulado)

    addWorksheet(wb, "Final Anual")
    writeData(wb, "Final Anual", datos$final_anual)

    saveWorkbook(wb, file, overwrite = TRUE)
  }
)
