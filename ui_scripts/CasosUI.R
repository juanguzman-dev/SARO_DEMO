###############################################
#
# UI for indicator definitions tab
#
###############################################



CasosTab <- tabPanel(
  "Eventos de Riesgo Operativo",
  div(
    class = "container", style = "padding:20px; text-align: center;",
    h3(textOutput('persona1'), style = "font-weight:600;"),
    hr(),
    p("En el contexto de la gestión de riesgo operativo, EROs se refiere a Eventos de Riesgo Operativo. 
      Estos eventos son situaciones o incidentes que pueden ocurrir en una organización y que tienen el 
      potencial de causar pérdidas financieras, daños a la reputación, interrupción de operaciones u otros 
      impactos negativos en el logro de los objetivos de la empresa.Los EROs pueden incluir una amplia gama 
      de eventos, como errores humanos, fallos de sistemas, fraudes, interrupciones en la cadena de suministro, desastres naturales, cambios regulatorios, entre otros. La identificación, evaluación y gestión efectiva de estos eventos son fundamentales para mitigar los riesgos operativos y proteger el éxito y la estabilidad de la organización.",
      style = "font-size:16px; padding:5px"
    ),
    tabsetPanel(
      tabPanel(
        "Registrar ERO",
        br(),
        fluidRow(actionButton("ReinCampoEROS", "Reiniciar campos", icon = icon("refresh", lib = "glyphicon"))
                 ,align = 'right'),
        fluidRow(
          column(
            7,align = "center",
            h3("Ingrese los campos pertinentes:"),
            fluidRow(
              style = "border-top: 1px solid #eee;",
              column(4),
              column(
                4,
                selectInput(
                  "ero_tipo_riesgo",
                  label = "Tipo de ERO",
                  choices = c('',"Materializado", "Potencial"),
                  selected = ''
                )
              ),
              column(4)
            ),
            fluidRow(
              column(4,selectInput("cambiar_Macroproceso", label = 'Macroproceso', choices = c('',unique(organigrama$Macroproceso)), selected = '')),
              column(4,selectInput("cambiar_Proceso", label = 'Proceso', choices = NULL)),
              column(4,selectInput("cambiar_Subproceso", label = 'Subproceso', choices = NULL))
            ),
            fluidRow(
              column(4, airDatepickerInput("begin_date", label = "Fecha de Inicio:", 
                                           value = NULL, autoClose = TRUE, dateFormat = "yyyy-MM-dd",
                                           clearButton = TRUE, language = 'es',
                                           timepicker = TRUE,
                                           timepickerOpts = list(minutesStep = 5)
                     )),
              column(4, airDatepickerInput("finish_date", label = "Fecha de Finalización:",
                                           value = NULL, autoClose = TRUE, dateFormat = "yyyy-MM-dd",
                                           clearButton = TRUE, language = 'es',
                                           timepicker = TRUE,
                                           timepickerOpts = list(minutesStep = 5)
                                           )),
              column(4, airDatepickerInput("discovery_date", label = "Fecha de Descubrimiento:",
                                           value = NULL, autoClose = TRUE, dateFormat = "yyyy-MM-dd",
                                           clearButton = TRUE, language = 'es',
                                           timepicker = TRUE,
                                           timepickerOpts = list(minutesStep = 5)
                                           ))
            ),
            fluidRow(
              column(12, selectInput("riesgo_casos", label = "Riesgo a Escoger", choices = c(''), selected = '', width="500px"))
            ),
            fluidRow(
              column(12,textOutput('riesgo_casos_escogido'))
            ),
            fluidRow(
              column(4, h3("Riesgo Operacional Nivel 1:")),
              column(4, h3("Riesgo Operacional Nivel 2:")),
              column(4, h3("Riesgo Operacional Nivel 3:"))
            ),
            fluidRow(
              column(4, textOutput("risk_class_1")),
              column(4, textOutput("risk_class_2")),
              column(4, textOutput("risk_class_3"))
            ),
            fluidRow(
              column(6, selectInput("line_1", label = "Línea de Negocio 1: ", choices = c('',unique(lineas_negocio$Lineas_negocio_1)), 
              selected = '')),
              column(6, selectInput("line_2", label = "Línea de Negocio 2: ", choices = NULL)),
            ),
            fluidRow(
              column(4,selectInput("cambiar_departamento", label = 'Departamento', choices = c(unique(catalogo_sacE$Nombre.Departamento),''), selected = '')),
              column(4,selectInput("cambiar_municipio", label = 'Municipio', choices = NULL)),
              column(4,selectInput("cambiar_prioridad", label = 'Prioridad', choices = c('','URGENTE','ALTA', 'NORMAL', 'BAJA'), selected = ''))
            ),
            fluidRow(textAreaInput("ero_descripcion", h3("Descripción del Evento"), width = "100%", rows = 5)),
            fluidRow(
              column(4, selectInput("ero_producto", label = 'Producto', choices = c('',"CUENTA DE AHORROS DIGITAL","TARJETA DÉBITO","CUENTA AHORROS",
                                                                                    "CDTs","FACTORING/TRIANGULACIÓN","CRÉDITO EMPRESARIAL","LEASING","TARJETA CRÉDITO",
                                                                                    "LIBRE INVERSIÓN","AUTOPROPIO","CESIONES DE CRÉDITO MASIVO","TARJETA PREPAGO",
                                                                                    "NO RELACIONADO A PRODUCTOS O SERVICIOS","COMPRA Y VENTA DE DIVISAS","GIROS DIRECTOS Y FINANCIADOS",
                                                                                    "SEGUROS VOLUNTARIOS","DESCUENTOS CARTERA MONEDA EXTRANJERA","CRÉDITO FINAGRO",
                                                                                    "DERIVADOS - FORWARD","CRÉDITO BANCOLDEX"),
                                    selected = '', selectize = F)),
              
              column(4, selectInput("ero_area", label = 'Area', choices = c('','Centro Coltejer Medellín', 'Oviedo Medellín', 'Unicentro Medellín', 'Sandiego Medellín',	
                                                                            'Bogotá Principal',	'Bogotá El Nogal', 'Bogotá Centro Internacional',	'Bogotá Gran Estación',	
                                                                            'Bogotá Santafé',	'Bogotá Centro Mayor', 'Bogotá Plaza Imperial',	'Barranquilla',	'Bucaramanga',
                                                                            'Cúcuta',	'Manizales', 'Pereira', 'Cali',	'Prestige Medellín',	'Dirección Comercio Exterior',
                                                                            'Dirección De Servicio Al Cliente',	'Dirección De Tesorería Y Captaciones',	'Dirección General',
                                                                            'Dirección Operativa De Crédito Masivo',	'Gerencia Administrativa',	'Gerencia Mesa De Dinero',
                                                                            'Gerencia Auditoría',	'Gerencia Contabilidad',	'Gerencia Cumplimiento',	'Gerencia Gestión Humana',
                                                                            'Gerencia De Canales',	'Gerencia Medios De Pago',	'Gerencia Mercadeo Y Comunicaciones',	'Gerencia Operaciones',
                                                                            'Gerencia Planeación Financiera',	'Gerencia De Riesgos',	'Gerencia Normalización Y Cobranza',
                                                                            'Secretaria General',	'Vicepresidencia Crédito',	'Vicepresidencia Tecnología',	'Vicepresidencia Jurídica',
                                                                            'Vicepresidencia Segmento Empresarial',	'Vicepresidencia Segmento Personas'),
                                    selected = '', selectize = F)),
              
              column(4, selectInput("ero_canal", label = 'Canal', choices = c('',"CORREO INSTITUCIONAL","GERENTE DE CUENTA","AGENCIA","COBRANZAS Y NORMALIZACIÓN",
                                                                              "OPERACIONES","PRESIDENCIA","JURÍDICA","DIGIT@L PERSONAS","SERVICIO AL CLIENTE",
                                                                              "DEFENSOR CONSUMIDOR FINANCIERO","SUPERINTENDENCIA FINANCIERA","AUTORREGULADOR DEL MERCADO DE VALORES",
                                                                              "DIGIT@L EMPRESAS","PAGINA WEB","MERCADEO","CONTACT CENTER","REDES SOCIALES","CONTABILIDAD",
                                                                              "SEGURIDAD DE LA INFORMACIÓN","AUDITORÍA","CHAT","REVISORÍA FISCAL","NO APLICA"),
                                    selected = '', selectize = F))
            ),
            br(),
            fluidRow(
              column(4),
              column(4, actionButton("eros_upload", "Enviar Registro", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")),
              column(4)
            )
            
          ),
          column(1),
          column(
            5, align = "center",
            h3("Información"),
            fluidRow(
              style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto; margin-left: 10%;",
              p("Esta sección permite crear casos de eventos de riesgo operacional. Estos eventos serán envíados hacia el escalamiento pertinente de aprobación. 
                Además, en caso de que el evento genere pérdidas de tipo contable, la persona que esté realizando el registro tendrá la posibilidad de escalar 
                el caso a contablidad para verificar los valores ingresados con respecto a las cuantías de pérdida, además del líder del proceo y el coordinador de Riesgos.", align = "justify")
            ),
            fluidRow(
              column(4, h3("ID Macroproceso")),
              column(4, h3("ID Proceso")),
              column(4, h3("ID Subproceso"))
            ),
            fluidRow(
              column(4, textOutput("id_macro_casos_ero")),
              column(4, textOutput("id_proceso_casos_ero")),
              column(4, textOutput("id_subproceso_casos_ero"))
            ),
            
            fluidRow(
              column(6, h3("Responsable")),
              column(6, h3("Correo del Responsable"))
            ),
            fluidRow(
              column(6, p(textOutput("eros_responsable_proceso"))),
              column(6, p(textOutput("eros_correo_responsable")))
            ),
            fluidRow(
              h3("Tipo de Pérdida:  ")
            ),
            fluidRow(
              style = "margin: 0 auto; margin-left: 10%;",
              p("El tipo de Pérdida 'A' hace referencia a los riesgos operacionales ocurridos que generan pérdidas y afectan el estado de resultados de la entidad.\n
                                          Por otro lado, el Tipo de Pérdida 'B' no generan pérdidas contables y por lo tanto no afectan el estado de resultados de la entidad.", align = "justify")
            ),
            fluidRow(
              h3("Nota: ")
            ),
            fluidRow(
              style = "margin: 0 auto; margin-left: 10%;",
              p("Los campos expuestos en esta plantilla rigen la norma establecida por la Superintendencia Financiera de Colombia Sin embargo, de acuerdo a la necesidad de la entidad los campos son parametrizables.", align = "justify")
            )
          )
        )
      )
    )
  ) 
)