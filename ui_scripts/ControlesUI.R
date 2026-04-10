###############################################
#
# UI para la creación de riesgos y controles.
#
###############################################



ControlesTab <- tabPanel(
  "Controles", value = "ControlesUI",
  div(
    class = "container", style = "padding:20px; text-align: center;",
    h3(textOutput('persona2')),
    hr(),
    p("Los controles en el contexto del riesgo operacional se refieren a las medidas, procedimientos o acciones implementadas por una organización para mitigar,
      reducir o gestionar los riesgos asociados con sus operaciones. Estos controles están diseñados para prevenir eventos no deseados, minimizar su impacto si ocurren y garantizar la continuidad de las operaciones comerciales.",
      style = "font-size:16px; padding:5px"
    ),
    tabsetPanel(
      tabPanel(
        "Crear Control",
        br(),
        fluidRow(actionButton("ReinCampoControl", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                 ,align = 'right'),
        fluidRow(
          column(
            6,
            align = "center",
            h3("Ingrese los campos pertinentes:"),
            fluidRow(style = "border-top: 1px solid #eee;",
                     column(6, selectInput("alaga_riesgo_asociar", label =  "Riesgo a Asociar", choices = NULL)),
                     column(6, selectInput("responsable_control_UI", label = "Responsable del Control", choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                                 filter(APROBADOR == 1) %>% 
                                                                                                                                 pull(CARGO))), selected = '')
                        )
                     ),
            fluidRow(
              textInput('nombre_control', label = 'Nombre del Control')
            ),
            fluidRow(textAreaInput("colte_control_descripcion", h3("Descripción del Control"), width = "100%", rows = 5)),
            fluidRow(
              column(4, selectInput("colte_clase_control", label = "Clase", choices = c('',"Automático", "Manual", 'Semiautomático'), selected = '')),
              column(4, selectInput("colte_tipo_control", label = "Tipo", choices = c('',"Correctivo", "Detectivo", "Preventivo", "Protección"), selected = '')),
              column(4, selectInput("colte_documentacion_control", label = "Documentación", choices = c('',"Si", "No"), selected = ''))
            ),
            fluidRow(
              column(4, selectInput("colte_responsable_control", label = "Responsable", choices = c('',"Si", "No"), selected = '')),
              column(4, selectInput("colte_complejidad_control", label = "Complejidad", choices = c('',"Alta", "Media", "Baja"), selected = '')),
              column(4, selectInput("colte_autoevaluacion", label = "Autoevaluación", choices = c('',"Continua", "No se hace", "Frecuente"), selected = ''))
            ),
            fluidRow(
              column(4),
              column(4, selectInput("colte_evidencia_control", label = 'Evidencia', choices = c('','Conservada', 'No conservada', 'No se deja evidencia'), selected = '')),
              column(4)
            ),
            fluidRow(
              column(6,numericInput('control_mitigacion_ocurrencia', label = 'Mitigación Ocurrencia', value = NA, min = 0, max = 100, step = 5)),
              column(6,numericInput('control_mitigacion_impacto', label = 'Mitigación Impacto', value = NA, min = 0, max = 100, step = 5))
            ),
            fluidRow(
              column(6, h3("Puntaje del Control"), align = 'center'),
              column(6, h3("Proyección riesgo residual"), align = 'center')
            ),
            fluidRow(
              column(6, textOutput("alaga_control_putaje")),
              column(6, textOutput("control_riesgo_residual_proy"))
            ),
            br(),
            fluidRow(img(src = "tabla_mitigaciones.png")),
            br(),
            fluidRow(
              column(4),
              column(4, actionButton("control_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
              column(4)
            )
          ),
          column(
            1
          ),
          column(
            5,
            align = "center",
            h3("Metodología"),
            fluidRow(
              style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto; margin-left: 10%;",
              p("Esta sección permite la creación de nuevos controles para apoyar en la mitigación de la probabilidad e impacto inherentes que se puedan presentar por riesgos identificados por la entidad.", align = "justify")
            ),
            fluidRow(h3("Métricas de Controles:")),
            fluidRow(
              style = "margin: 0 auto; margin-left: 5%;",
              img(src = "tabla_metodologia_bien.png",
                  width = '96%',
                  height = 'auto'), align = "center"
            ),
            br(),
            fluidRow(
              style = "margin: 0 auto; margin-left: 10%;",
              p("La metodología para la calificación de los controles puede variar dependiendo de las necesidades y características de cada entidad. Pueden existir variables adicionales y/o el peso de cada una puede variar.", align = "justify")
            )
            
          )
        )
      ),

# Asociar control ---------------------------------------------------------

      
      tabPanel("Asociar Control",
               align = 'center',
               br(),
               fluidRow(actionButton("ReinCampoControlAsociar", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                        ,align = 'right'),
               h3("Elija el control que desea asociar", width = 12, align = 'center'),
               fluidRow(style = "border-top: 1px solid #eee;",
                        column(6,
                               selectInput("alaga_controles_asociar",
                                           label = "Control a Asociar",
                                           choices = c(''),
                                           selected ='')),
                        column(6,
                               selectInput("c_riesgo_a_asociar",
                                           label = "Riesgo a Asociar",
                                           choices = c(''),
                                           selected = ''))
               ),
               fluidRow(
                 column(6, numericInput('mit_prob_asociacion_control', label = 'Mitigación Ocurrencia', value = NA, min = 0, max = 100, step = 5)),
                 column(6, numericInput('mit_imp_asociacion_control', label = 'Mitigación Impacto', value = NA, min = 0, max = 100, step = 5))
               ),
               fluidRow(
                 column(4), 
                 column(
                   4, selectInput(inputId = "asociar_control_responsable", labe = "Responsable", 
                                  choices = c('', unique(organigramaCOLTE %>% 
                                                           filter(APROBADOR == 1) %>% 
                                                           pull(CARGO))), selected = ''),
                   align = 'center'
                 ),
                 column(4)
               ),
               br(),
               fluidRow(
                 column(
                   4, verbatimTextOutput("proyeccion_control")
                 ),
                 column(4),
                 column(4, verbatimTextOutput("riesgo_residual_proyectado"))
               ),
               box(id = "asociar_controles_box",width = 12, align = 'center',
               fluidRow(
                 column(6,
                   h3("Información del Control") ,align = 'center',
                   fluidRow(
                     h3("Nombre del Control"), style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"
                     ),
                   fluidRow(
                     textOutput("colte_nombre_control_ui"), align = 'center'
                   ),
                   fluidRow(h3("Descripción del Control:")),
                   fluidRow(textOutput("colte_descripcion_control"), align = 'center'),
                   fluidRow( h3("Clase del Control: "), align = 'center'),
                   fluidRow(textOutput("colte_clase_control_ui")),
                   fluidRow(
                     column(4, h3("Tipo")),
                     column(4, h3("Documentación")),
                     column(4, h3("Responsable"))
                   ),
                   fluidRow(
                     column(4, textOutput("colte_tipo_control_ui")),
                     column(4, textOutput("colte_documentacion_control_ui")),
                     column(4, textOutput("colte_responsable_control_ui"))
                   ),
                   fluidRow(
                     column(4, h3("Complejidad")),
                     column(4, h3("Autoevaluación")),
                     column(4, h3("Evidencia"))
                   ),
                   fluidRow(
                     column(4, textOutput("colte_complejidad_control_ui")),
                     column(4, textOutput("colte_autoev_control_ui")),
                     column(4, textOutput("colte_evidencia_control_ui"))
                   )
                 ),
                 column(6, 
                   h3("Informacion del Riesgo"), align = 'center',
                   fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                            column(6, h3("ID del Proceso")),
                            column(6, h3("Subproceso:")), align = 'center'),
                   fluidRow(column(6, textOutput("alaga_control_id_proceso")),
                            column(6, textOutput("alaga_control_tipo_riesgo"))),
                   fluidRow(h3("Descripción del Riesgo"), align = 'center'),
                   fluidRow(textOutput("alaga_control_descripcion_riesgo"), align = 'center'),
                   fluidRow(
                     column(4, h3("Probabilidad Inherente")),
                     column(4, h3("Impacto Inherente")),
                     column(4, h3("Riesgo Inherente"))
                   ),
                   fluidRow(
                     column(4, textOutput("alaga_control_pi")),
                     column(4, textOutput("alaga_control_ii")),
                     column(4, textOutput("alaga_control_ni"))
                   ),
                   fluidRow(h3("Severidad"), align = 'center'),
                   fluidRow(textOutput("alaga_control_nivel"), align = 'center')
                 )
               )
              ),
               br(),
               fluidRow(
                 column(4),
                 column(4, actionButton("control_asociar_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
                 column(4)
               )),

# Desasociar control ------------------------------------------------------


      tabPanel(
        "Desasociar Control",
        br(),
        fluidRow(actionButton("ReinCampoControlDesasociar", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                 ,align = 'right'),
        h3("Elija el control que desea desasociar", width = 12, align = 'center'),
        fluidRow(style = "border-top: 1px solid #eee;",
                 column(6,
                        selectInput("alaga_controles_desasociar",
                                    label = "Control a Desvincular",
                                    choices = c(''),
                                    selected ='')),
                 column(6,
                        selectInput("riesgo_otro_asociar",
                                    label = "Riesgos Asociados",
                                    choices = c(''),
                                    selected = ''))
        ),
        br(),
        fluidRow(
          column(4),
          column(4, actionButton("control_desasociar_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
          column(4)
        )
      ),
      # tabPanel("Asociar Control",
      #          br(),
      #          fluidRow(actionButton("ReinCampoControlAsociar", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
      #                   ,align = 'right'),
      #          box(h3("Elija el control que desea asociar"), width = 12, align = 'center',
      #              fluidRow(style = "border-top: 1px solid #eee;",
      #                       column(6,
      #                              selectInput("alaga_controles_asociar",
      #                                          label = "Control a Asociar",
      #                                          choices = NULL)),
      #                       column(6,
      #                              selectInput("c_riesgo_a_asociar",
      #                                          label = "Riesgo a Asociar",
      #                                          choices = c(''),
      #                                          selected = ''))
      #              ),
      #              fluidRow(
      #                column(6, numericInput('mit_prob_asociacion_control', label = 'Mitigación Ocurrencia', value = NA, min = 0, max = 100, step = 5)),
      #                column(6, numericInput('mit_imp_asociacion_control', label = 'Mitigación Impacto', value = NA, min = 0, max = 100, step = 5))
      #              )),
      #          box(h3("Información del Control"), width = 5 ,align = 'center',
      #              fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
      #                       h3("Clase del Control: "), align = 'center'),
      #              fluidRow(textOutput("colte_clase_control_ui")),
      #              fluidRow(
      #                column(4, h3("Tipo")),
      #                column(4, h3("Documentación")),
      #                column(4, h3("Responsable"))
      #              ),
      #              fluidRow(
      #                column(4, textOutput("colte_tipo_control_ui")),
      #                column(4, textOutput("colte_documentacion_control_ui")),
      #                column(4, textOutput("colte_responsable_control_ui"))
      #              ),
      #              fluidRow(h3("Descripción del Control:")),
      #              fluidRow(textOutput("colte_descripcion_control"), align = 'center'),
      #              fluidRow(
      #                column(4, h3("Complejidad")),
      #                column(4, h3("Autoevaluación")),
      #                column(4, h3("Evidencia"))
      #              ),
      #              fluidRow(
      #                column(4, textOutput("colte_complejidad_control_ui")),
      #                column(4, textOutput("colte_autoev_control_ui")),
      #                column(4, textOutput("colte_evidencia_control_ui"))
      #              )),
      #          column(1),
      #          box(h3("Informacion del Riesgo"), width = 6 , align = 'center',
      #              fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
      #                       column(6, h3("ID del Proceso")),
      #                       column(6, h3("Subproceso:")), align = 'center'),
      #              fluidRow(column(6, textOutput("alaga_control_id_proceso")),
      #                       column(6, textOutput("alaga_control_tipo_riesgo"))),
      #              fluidRow(h3("Descripción del Riesgo"), align = 'center'),
      #              fluidRow(textOutput("alaga_control_descripcion_riesgo"), align = 'center'),
      #              fluidRow(
      #                column(4, h3("Probabilidad Inherente")),
      #                column(4, h3("Impacto Inherente")),
      #                column(4, h3("Riesgo Inherente"))
      #              ),
      #              fluidRow(
      #                column(4, textOutput("alaga_control_pi")),
      #                column(4, textOutput("alaga_control_ii")),
      #                column(4, textOutput("alaga_control_ni"))
      #              ),
      #              fluidRow(h3("Nivel"), align = 'center'),
      #              fluidRow(textOutput("alaga_control_nivel"), align = 'center')
      #          ),
      #          br(),
      #          fluidRow(
      #            column(4),
      #            column(4, actionButton("control_asociar_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
      #            column(4)
      #          ))

      tabPanel(
        "Manejo de Controles",
        align = 'center',
        br(),
        navlistPanel(
          widths = c(3, 9),
          tabPanel(
            "Activación", value = "activacion_control",
            fluidRow(
              column(3),
              column(6, selectInput("control_general_subproceso", "Tipo de Control",
                                    choices = c("General"))),
              column(3)
            ),
            # box(id = 'activacion_control_subproceso',
            #     width = 12, align = 'center',
            #     h3("Elija el riesgo que desea activar", align = 'center'),
            #     fluidRow(align = 'center', style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
            #     fluidRow(
            #       column(4),
            #       column(4, selectInput("activar_riesgo_select", "Seleccione el Riesgo", 
            #                             choices = NULL)),
            #       column(4)
            #     ),
            #     br()
            # ),
            box(
              id = 'activacion_control_general',
              width = 12, align = 'center',
              h3("Elija el control que desea activar", align = 'center'),
              fluidRow(align = 'center', style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
              fluidRow(
                column(4),
                column(4, selectInput("activar_control_select_general", "Seleccione el Control", 
                                      choices = NULL)),
                column(4)
              ),
              br()
            ),
            br(),
            fluidRow(
              column(3),
              column(6, actionButton("activar_control_boton", "Activar", style = "color: white; background-color: #A21824; border-color: #A21824;")),
              column(3)
            )
          ),
          # tabPanel(
          #   "Inactivación", value = "inactivacion_control",
          # )
        )
      )
    )
  )
)
