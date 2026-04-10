###############################################
#
# UI for IPI Nuevo module
#
###############################################
IPINuevoTab <- tabPanel(
  "IPI Nuevo", value = "IPINuevoUI",
  div(
    class = "container",
    style = "padding:30px;",
    h3("IPI Nuevo — Validación de Resultados CP e IPI", style = "font-weight:600;"),
    hr(),

    # ── 1. Selector de Fecha_Corte ─────────────────────────────────────────
    fluidRow(
      column(
        4,
        selectInput(
          inputId = "ipi_nuevo_fecha_corte",
          label   = "Seleccione el periodo del IPI a correr:",
          choices = NULL
        )
      )
    ),
    br(),

    # ── 2. KPIs: Promedio 5 años, CP, C, IPI ──────────────────────────────
    fluidRow(
      column(3, uiOutput("ipi_kpi_promedio5y")),
      column(3, uiOutput("ipi_kpi_cp")),
      column(3, uiOutput("ipi_kpi_c")),
      column(3, uiOutput("ipi_kpi_ipi"))
    ),
    br(),

    # ── 3. Tabla: eventos (eventos_historico) ──────────────────────────────
    h4("Eventos"),
    fluidRow(
      column(
        12,
        withLoader(reactableOutput("ipi_tabla_eventos"), type = "image", loader = "loader.gif")
      )
    ),
    br(),

    # ── 4. Tabla: tabla_ab_acumulado_nivel_v ──────────────────────────────
    h4("Tabla AB Acumulado Nivel"),
    fluidRow(
      column(
        12,
        withLoader(reactableOutput("ipi_tabla_ab_acumulado"), type = "image", loader = "loader.gif")
      )
    ),
    br(),

    # ── 5. Tabla: tabla_final_anual_v ─────────────────────────────────────
    h4("Tabla Final Anual"),
    fluidRow(
      column(
        12,
        withLoader(reactableOutput("ipi_tabla_final_anual"), type = "image", loader = "loader.gif")
      )
    ),
    br(),

    # ── 6. Botón de descarga Excel ─────────────────────────────────────────
    fluidRow(
      downloadButton(
        "ipi_download_excel",
        "Descargar Excel de Resumen",
        style = "color: white; background-color: #A21824; border-color: #A21824;"
      ),
      align = "center"
    ),
    div(
      id    = "ipi_loading_download",
      "Generando archivo, por favor espera...",
      style = "color: #FE4902; display: none; text-align: center;"
    )
  )
)
