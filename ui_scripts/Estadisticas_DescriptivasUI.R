###############################################
#
# UI for indicator definitions tab
#
###############################################

DescTab <- tabPanel(
  "Estadísticas Descriptivas", value = "EstadisticasDescrivasUI",
  div(
    class = "container",
    style = "padding:30px;",
    h3("Revise Estadísticas Descriptivas", style = "font-weight:600;"),
    hr(),
    tabsetPanel(
      tabPanel(
        "Matrices",
        br(),
        fluidRow(
          p("El objetivo de este módulo es poder observar el mapa de calor asociado a los riesgos identificados. En particular, se pueden observar la cantidad de riesgos asociados por subproceso o sobre la totalidad.")
        ),
        fluidRow(
          column(
            6,
            selectInput(
              "matriz_proceso",
              "Proceso",
              choices = c(unique(riesgos_colte$Detalle_Proceso), "Todos"),
              selected = "Todos"
            ),
            align = 'center'
          ),
          column(
            6,
            selectInput(
              "matriz_subproceso",
              label = "Subroceso",
              choices = NULL,
              selected = "Todos"
            ),
            align = 'center'
          )
        ),
        fluidRow(
          column(6, withLoader(plotlyOutput("matriz_inherente"), type = "image", loader = "loader.gif")),
          column(6, withLoader(plotlyOutput("matriz_residual"), type = "image", loader = "loader.gif"))
        ),
        br(),
        fluidRow(
          downloadButton("downloadMatrix", "Descargar Matriz"),
          align = 'center'
        ),
        div(
          id = "loading_message_residual_inh",
          "Descargando archivo, por favor espera...",
          style = "color: #FE4C02; display: none; text-align: center;"
        )
      ),
      
      tabPanel(
        "Riesgos/Controles",
        br(),
        fluidRow(
          p("El objetivo de este módulo es ayudar al usuario a familiarizarse con el contenido del aplicativo. Permite consultar riesgos activos e inactivos, controles asociados y la información general relacionada."),
          align = "center"
        ),
        br(),
        fluidRow(
          column(4, downloadButton("btn_techdoc_download", "Descargar Matriz Riesgos y Controles Activos")),
          column(4),
          column(4, downloadButton("btn_techdoc_download_inactivos", "Descargar Riesgos y Controles Inactivos"))
        ),
        div(
          id = "loading_message_matriz",
          "Descargando archivo, por favor espera...",
          style = "color: #FE4C02; display: none;"
        ),
        br(),
        br(),
        fluidRow(
          column(
            4,
            div(
              style = "text-align: center;",
              radioButtons(
                inputId = "riesgos_activos_inactivos",
                label = NULL,
                choices = c("Activos", "Inactivos"),
                selected = "Activos",
                inline = TRUE
              )
            )
          )
        ),
        br(),
        tabsetPanel(
          tabPanel(
            "Riesgos",
            br(),
            fluidRow(
              column(
                12,
                withLoader(reactableOutput("tabla_riesgos_ed"), type = "image", loader = "loader.gif")
              )
            )
          ),
          tabPanel(
            "Controles",
            fluidRow(
              column(
                12,
                withLoader(reactableOutput("tabla_controles"), type = "image", loader = "loader.gif")
              )
            )
          )
        )
      ),
      
      tabPanel(
        "Procesos",
        br(),
        fluidRow(
          p("El objetivo de este módulo es permitirle al usuario identificar los procesos de la operación. En particular, el usuario puede observar la cantidad de riesgos asociados a cada subproceso y la descripción de estos."),
          align = "center"
        ),
        fluidRow(
          column(
            4,
            selectInput(
              inputId = "proceso_ed_filtro",
              label = 'Seleccione el Proceso',
              choices = c(unique(riesgos_colte$Detalle_Proceso), ''),
              selected = ''
            )
          )
        ),
        fluidRow(
          column(4, downloadButton("descargar_procesos", "Descargar Procesos"))
        ),
        div(
          id = "loading_message_procesos",
          "Descargando archivo, por favor espera...",
          style = "color: #FE4C02; display: none;"
        ),
        br(),
        fluidRow(
          column(
            12,
            withLoader(reactableOutput("tabla_procesos"), type = "image", loader = "loader.gif")
          )
        )
      )
    )
  )
)