###############################################
#
# UI para la creación de riesgos y controles.
#
###############################################



RiesgosTab <- tabPanel(
  "Riesgos", value = "RiesgosUI",
  div(
    class = "container",
    style = "padding:20px; text-align: center;",
    h3(textOutput('persona4'), style = "font-weight:600;"),
    hr(),
    p("En la gestión de riesgo operacional, los riesgos se refieren a los eventos 
      o situaciones que podrían afectar negativamente la capacidad de una organización
      para lograr sus objetivos operativos. Estos riesgos pueden surgir de una variedad 
      de fuentes, como errores humanos, fallos en los procesos, eventos externos, cambios 
      en el entorno regulatorio, entre otros. Algunos ejemplos comunes de riesgos 
      operacionales incluyen fraudes, errores de procesamiento, interrupciones del 
      servicio, pérdidas financieras, entre otros.",
      style = "font-size:16px; padding:5px"
    ),
    tabsetPanel(
      tabPanel(
        "Crear Riesgo",
        br(),
        fluidRow(actionButton("ReinCampo", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                 ,align = 'right'),
        fluidRow(
          column(
            6,
            h3("Ingrese los campos pertinentes:"),
            align = "center",
            fluidRow(
              style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
              column(6, selectInput(
                "tipo_riesgo",
                label = "Tipo de Riesgo ",
                choices = c('',"Riesgo Operativo"),
                selected = ''
              )), align = "center",
              column(6, selectInput('riesgo_materializado', label = 'Materializado', choices = c('','Si', 'No'), selected = ''))
            ),
            fluidRow(
              column(6, selectInput('macro_proceso_asociado', 'Macropoceso', choices = c('',unique(organigrama$Macroproceso)), selected = '')),
              column(6, selectInput('proceso_asociado', 'Proceso', choices = ''))),
            fluidRow(
              column(12, selectInput('subproceso_asociado', label = "Subproceso Asociado", choices = '')), align = 'center'),
            fluidRow(textAreaInput("risk_descripcion", h3("Descripción del Riesgo"), width = "100%", rows = 5)),
            fluidRow(
              column(4, selectInput("riesgo_cambiar_riesgo_operacional1", label = "Riesgo Operacional Nivel 1:", choices = c('',EDRO_1_choices), selected = NULL)),
              column(4, selectInput("riesgo_cambiar_riesgo_operacional2", label = "Riesgo Operacional Nivel 2:", choices = c('',EDRO_2_choices), selected = NULL)),
              column(4, selectInput("riesgo_cambiar_riesgo_operacional3", label = "Riesgo Operacional Nivel 3:", choices = c('',EDRO_3_choices), selected = NULL))),
            fluidRow(column(6, selectInput('tipo_impacto', label = 'Tipo Impacto', choices = c('',"Pérdida de capital humano","Demandas y costos legales","Disminución directa de activos financieros",
                                                                                               "Ingresos dejados de percibir","Pérdida de mercado","Multas y sanciones","Pérdida o daños de activos físicos",
                                                                                               "Reprocesos","Pérdida reputacional","Sobrecostos","Afectación a la confidencialidad de la información",
                                                                                               "Afectación a la integridad de la información","Afectación a la disponibilidad de la información"),
                                           multiple = T, selected = '')),
                     column(6, selectInput('responsable_r_colte', label = 'Responsable', choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                  filter(APROBADOR == 1) %>% 
                                                                                                                  pull(CARGO))), selected = ''))),
            fluidRow(
              column(12, selectInput('relacionado_con_riesgo', label = 'Relacionado con:', choices = c('SAC', 'SGSI', 'Seguridad Física', 'SGC', 'SGSST', ''), multiple =  T, selected = '')), align = 'center'
            ),
            br(),
            br(),
            fluidRow(
              actionButton("add_agente_btn", "Añadir Agente Generador", 
                           style = "color: white; background-color: #FE4C02; border-color: #FE4C02;"),
              align = 'center'
            ),
            br(),
            fluidRow(
              # Espacio donde se añadirán dinámicamente los selectores y campos de descripción
              uiOutput("dynamic_selectors")
            ),
            br(),
            fluidRow(column(6, numericInput("probabilidad", label = "Probabilidad de Ocurrencia", value = '', step = 1, min = 1, max = 5)),
                     column(6, numericInput("impacto", label = "Impacto Inherente", value = '', step = 1, min = 1, max = 5)),
                     align = "center"
            ),
            fluidRow(
              column(
                4,
                fluidRow(h3("Riesgo Inherente"), textOutput("r_impacto"))
              ),
              column(4, fluidRow(h3('Tratamiento'),textOutput('tratamiento_riesgo'))),
              column(
                4,
                fluidRow(h3("Severidad"), uiOutput("r_nivel"))
              )
            ),
            br(),
            fluidRow(
              column(4),
              column(4, actionButton("riesgos_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
              column(4)
            )
          ),
          column(1),
          column(
            5,
            h3("Información"),
            align = "center",
            fluidRow(
              style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto; margin-left: 10%;",
              p("Esta sección permite la creación de un nuevo riesgo operativo. Una vez diligenciados los campos, se creará un caso que requerirá la aprobación por parte del lidel del proceso y del Coordinador Riesgos para establecerse como un nuevo riesgo oficial.", align = "justify")
            ),
            fluidRow(
              style = "margin: 0 auto; margin-left: 10%;"),
            fluidRow(
              column(4, h3("Macroproceso"), align = 'center'),
              column(4, h3("Proceso"), align = 'center'),
              column(4, h3("Subproceso"), align = 'center')
            ),
            fluidRow(
              column(4, textOutput('MacroProceso'), align = 'center'),
              column(4, textOutput("Proceso"), align = 'center'),
              column(4, textOutput("Subproceso"), align = 'center')
            ),
            fluidRow(
              column(12, h3("Responsable")), align = 'center'
              #column(6, h3("Cargo")) , align = 'center'
            ),
            fluidRow(
              column(6, textOutput("alaga_nombre_responsable")),
              column(
                6, textOutput("nombre_responsable_riesgo")
              ),
              align = 'center'
            ),
            br(),
            fluidRow(h3('Escalas de Riesgos'), align = 'center'),
            fluidRow(
              style = "margin: 0 auto; margin-left: 10%;",
              column(9, img(src = "tabla_escalas3.png"), align = "center"),
              column(3)
            )
          )
        )
      ),


# Asociar Riesgo ----------------------------------------------------------

      tabPanel(
        "Asociar Riesgo",
        align = 'center',
        br(),
        fluidRow(actionButton("ReinCamporiesgoAsociar", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                 ,align = 'right'),
        h3("Elija el riesgo que desea asociar", align = 'center'),
        fluidRow(align = 'center', style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                 column(6, 
                        fluidRow(column(6, selectInput("riesgo_proceso_asociar",label = "Riesgo a Asociar", choices = c(''), selected = '')),
                                 column(6, selectInput("riesgo_asociar_materializado", label = "Materializado", choices = c("Si", "No", ''), selected = '')), 
                                 ),
                        br(),
                        fluidRow(column(6, selectInput('riesgo_asociar_macroproceso', 'Macropoceso', choices = c(''), selected = '')),
                                 column(6, selectInput('riesgo_asociar_proceso', 'Proceso', choices = ''))),
                        fluidRow(column(12, selectInput('riesgo_asociar_subproceso', label = "Subproceso Asociado", choices = '')), align = 'center'),
                        br(),
                        fluidRow(
                          column(2),
                          column(8, selectInput('responsable_r_colte_riesgo_asociar', label = 'Responsable', choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                                      filter(APROBADOR == 1) %>% 
                                                                                                                                      pull(CARGO))), selected = ''), align = 'center'),
                          column(2),
                        ),
                        br(),
                        fluidRow(
                          column(6, h3('Tipo Impacto')),
                          column(6, h3('Relacionado Con')),
                        ),
                        fluidRow(
                          column(6, textOutput('tipo_impacto_asociar')),
                          column(6, textOutput('relacionado_con_asociar')),
                        ),
                        fluidRow(
                          column(4, h3('Riesgo Inherente')),
                          column(4, h3('Tratamiento')),
                          column(4, h3('Severidad'))
                        ),
                        fluidRow(
                          column(4, textOutput('riesgo_inherente_asociar')),
                          column(4, textOutput('tratamiento_asociar')),
                          column(4, textOutput('severidad_asociar'))
                        )
                      ),
                 column(1),
                 column(5, 
                        box(id = "info_asociar_riesgo", width = 12, 
                        fluidRow(
                          h3("Información del Riesgo")
                          ),
                        fluidRow(
                          h3("Descripción del Riesgo")
                          ),
                        fluidRow(textOutput("descripción_riesgo_asociar")),
                        fluidRow(
                          column(4, h3("Riesgo Operacional Nivel 1")),
                          column(4, h3("Riesgo Operacional Nivel 2")),
                          column(4, h3("Riesgo Operacional Nivel 3"))
                        ),
                        fluidRow(
                          column(4, textOutput("ron1_riesgo_asociar")),
                          column(4, textOutput("ron2_riesgo_asociar")),
                          column(4, textOutput("ron3_riesgo_asociar"))
                        ),
                        fluidRow(
                          column(6, h3("ID Macroproceso")),
                          column(6, h3("ID Proceso"))
                        ),
                        fluidRow(
                          column(6, textOutput("id_macroproceso_asociar_riesgo")),
                          column(6, textOutput("id_proceso_asociar_riesgo"))
                        ),
                        fluidRow(
                          column(12,
                                 fluidRow(
                                   h3("ID Subproceso"), textOutput("id_subproceso_asociar_riesgo")
                               )
                           )
                      ),
                      fluidRow(
                        column(6, h3('Probabilidad Ocurrencia')),
                        column(6, h3('Impacto Inherente'))
                      ),
                      fluidRow(
                        column(6, textOutput('prob_ocurrencia_asociar')),
                        column(6, textOutput('imp_asociar'))
                      )
                 )
            )
        ),
        br(),
        fluidRow(
          column(4),
          column(4, actionButton("riesgos_upload_asociar", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
          column(4)
        )
      ),

# Manejo de riesgos -------------------------------------------------------

      tabPanel(
        "Manejo de Riesgos",
        align = 'center',
        br(),
        navlistPanel(
          widths = c(3, 9),
          tabPanel(
            "Activación", value = "activacion_riesgo",
            fluidRow(
              column(3),
              column(6, selectInput("riesgo_general_subproceso", "Tipo de Riesgo",
                                    choices = c("General", "Por subproceso"))),
              column(3)
            ),
            box(id = 'activacion_riesgo_subproceso',
              width = 12, align = 'center',
              h3("Elija el riesgo que desea activar", align = 'center'),
              fluidRow(align = 'center', style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
              fluidRow(
                column(4),
                column(4, selectInput("activar_riesgo_select", "Seleccione el Riesgo", 
                                      choices = NULL)),
                column(4)
              ),
              br()
            ),
            box(
              id = 'activacion_riesgo_general',
              width = 12, align = 'center',
              h3("Elija el riesgo que desea activar", align = 'center'),
              fluidRow(align = 'center', style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
              fluidRow(
                column(4),
                column(4, selectInput("activar_riesgo_select_general", "Seleccione el Riesgo", 
                                      choices = NULL)),
                column(4)
              ),
              br()
            ),
            br(),
            fluidRow(
              column(3),
              column(6, actionButton("activar_riesgo_boton", "Activar", style = "color: white; background-color: #A21824; border-color: #A21824;")),
              column(3)
            )
          ),
          # tabPanel(
          #   "Inactivación", value = "inactivacion_riesgo",
          # )
        )
      )
    )
  )
)
