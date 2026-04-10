
# Gestion -----------------------------------------------------------------


ui_gestionar_casos <- div(
  br(),
  tabsetPanel(
    ## Creacion ----------------------------------------------------------------
    tabPanel(
      "Gestionar Creación Caso",
      fluidRow(
        column(4),
        column(4, selectInput("gestor_id_caso", label = "ID del Caso", choices = NULL), align = 'center'),
        column(4)
      ),
      fluidRow(
        column(
          4, box(id = "creador_ero", width = 12, align = 'center',
                 fluidRow(
                   h3('Creador del Evento:')
                 ),
                 fluidRow(
                   textOutput("ero_creator")
                 )
          )
        ),
        column(4, selectInput("aprobacion_gestor", label = '¿Desea Aprobar?', choices = c("Sí", "No")), 
               align = 'center'),
        column(4, selectInput("gestor_cambiar_responsable", label = 'Añada otro responsable', choices = unique(organigramaSARO %>% filter(ANALISTA == 1) %>% pull(NOMBRE))),
               align = 'center')
      ),
      fluidRow(
        column(12, actionButton("guardar_gestion_ero", "Guardar"), align = 'center')
      ),
      br(),
      box(id = "gestionar_todos_casos", width = 12, align = "center",
          
          
           ### Riesgos ----------------------------------------------------------
          
          
          box(id = "gestionar_riesgos", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
              fluidRow(h3("Gestione la creación de un nuevo riesgo:"),align = 'center' ),
              box(id = "gestion_campos_riesgos", width = 7, align = "center", style = "margin: 0; padding: 0; border: none;",
                  fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                           h3("Diligencie los campos que desee modificar: "), align = "center"),
                  fluidRow(style = "margin: 0 auto; ",
                           column(6, selectInput("cambiar_tipo_riesgo", label = "Cambiar Tipo: ", choices = c("Riesgo Operativo"))),
                           column(6, selectInput('cambiar_riesgo_materializado', label = 'Materializado', choices = c('Si', 'No')))),
                  fluidRow(
                    column(6, selectInput('cambiar_macro_proceso_asociado_gest', 'Macropoceso', choices = NULL)),
                    column(6, selectInput("cambiar_proceso_asociado_gest", label = "Proceso Asociado: ", choices = NULL))),
                  fluidRow(
                    column(12, selectInput('cambiar_subproceso_asociado_gest', label = "Subproceso Asociado", choices = NULL))),
                  fluidRow(style = "margin: 0 auto; ", column(12,textAreaInput("cambiar_descripcion_riesgo", h3("Descripción del Riesgo"), width = "100%"))),
                  fluidRow(
                    column(4, selectInput("gestor_cambiar_riesgo_operacional1", label = "Riesgo Operacional Nivel 1:", choices = EDRO_1_choices)),
                    column(4, selectInput("gestor_cambiar_riesgo_operacional_2", label = "Riesgo Operacional Nivel 2:", choices = EDRO_2_choices)),
                    column(4, selectInput("gestor_cambiar_riesgo_operacional_3", label = "Riesgo Operacional Nivel 3:", choices = EDRO_3_choices))),
                  fluidRow(column(6, selectInput('cambiar_tipo_impacto', label = 'Tipo Impacto', choices = c('',"Pérdida de capital humano","Demandas y costos legales","Disminución directa de activos financieros",
                                                                                                             "Ingresos dejados de percibir","Pérdida de mercado","Multas y sanciones","Pérdida o daños de activos físicos",
                                                                                                             "Reprocesos","Pérdida reputacional","Sobrecostos","Afectación a la confidencialidad de la información",
                                                                                                             "Afectación a la integridad de la información","Afectación a la disponibilidad de la información"),
                                                 multiple = T)),
                           column(6, selectInput('cambiar_responsable_r_colte', label = 'Responsable', choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                                filter(APROBADOR == 1) %>% 
                                                                                                                                pull(CARGO))))),
                  ),
                  fluidRow(
                    column(12, selectInput('relacionado_con_gestor_riesgo', label = 'Relacionado con:', choices = c('SAC', 'SGSI', 'Seguridad Física', 'SGC', 'SGSST', ''), multiple =  T, selected = '')), align = 'center'
                  ),
                  br(),
                  fluidRow(
                    actionButton("add_agente_btn_gestor", "Añadir Agente Generador",
                                 style = "color: white; background-color: #FE4C02; border-color: #FE4C02;"),
                    align = 'center'
                  ),
                  br(),
                  fluidRow(
                    uiOutput("dynamic_selectors_gestor")
                  ),
                  br(),
                  fluidRow(style = "margin: 0 auto; ",
                           column(2),
                           column(4,numericInput("cambiar_probabilidad_riesgo", label = "Probabilidad Inherente", value = 1, step = 1, min = 1, max = 5)),
                           column(4,numericInput("cambiar_impacto_riesgo", label = "Impacto Inherente", value = 1, step = 1, min = 1, max = 5)),
                           column(2)),
                  fluidRow(style = "margin: 0 auto; ",
                           column(4, h3("Riesgo Inherente")),
                           column(4, h3("Severidad")),
                           column(4, fluidRow(h3('Tratamiento')))),
                  fluidRow(style = "margin: 0 auto; ",
                           # column(2),
                           column(4, textOutput("gestor_riesgo_actual")),
                           column(4, uiOutput("cambiar_gestor_nivel_actual_riesgo")),
                           column(4, textOutput('cambiar_tratamiento_riesgos'))
                  )
              ),
              box(
                id = "gestor_informacion_campos", width = 5, align = "center", style = "margin: 0; padding: 0; border: none;",
                fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",h3("Información Actual: ")),
                fluidRow(column(6, h3("ID Riesgo: ")),
                         column(6, h3("Materializado"))),
                fluidRow(column(6, textOutput("gestor_id_riesgo_activo")),
                         column(6, textOutput("gestor_id_materializado_activo"))),
                fluidRow(
                  column(4, h3("ID_Macroproceso")),
                  column(4, h3("ID_Proceso")),
                  column(4, h3("ID_Subproceso"))
                ),
                fluidRow(
                  column(4, textOutput("gestor_macroproceso_id_actual_riesgo")),
                  column(4, textOutput("gestor_proceso_id_actual_riesgo")),
                  column(4, textOutput("gestor_subproceso_id_actual_riesgo"))
                ),
                fluidRow(column(12, h3("Descripción"))),
                fluidRow(column(12, textOutput("gestor_desripcion_caso"))),
                fluidRow(column(4, h3('Riesgo Operacional Nivel 1:')),
                         column(4, h3('Riesgo Operacional Nivel 2:')),
                         column(4, h3('Riesgo Operacional Nivel 3:'))),
                fluidRow(column(4, textOutput('ropera1')),
                         column(4, textOutput('ropera2')),
                         column(4, textOutput('ropera3'))
                ),
                fluidRow(
                  column(12, h3('Impacto')),
                  # column(6, h3('Responsable'))
                ),
                fluidRow(
                  column(12, textOutput('impacto_activo_1')),
                  # column(6, textOutput('responsable_activo'))
                ),
                fluidRow(
                  column(12, h3('Relacionado con:'))
                ),
                fluidRow(
                  column(12, textOutput('relacionado_con_actual_gestor'))
                ),
                fluidRow(
                  column(12, h3('Agentes Generadores')),
                ),
                fluidRow(
                  column(12, uiOutput("AgentesGeneradores")),
                ),
                fluidRow(column(6, h3("Probabilidad Inherente")),
                         column(6, h3("Impacto Inherente"))
                ),
                fluidRow(column(6, textOutput("prob_activo")),
                         column(6, textOutput("impacto_activo")),
                ),
                fluidRow(
                  column(4, h3("Riesgo Inherente")),
                  column(4, h3("Severidad")),
                  column(4, h3("Tratamiento"))
                ),
                fluidRow(
                  column(4, textOutput("riesgo_inherente_gestor_riesgo_actual")),
                  column(4, textOutput("nivel_inherente_activo")),
                  column(4, textOutput("tratamiento_gestor_riesgo_actual"))
                )
              )
          ),
          
          ### Controles -------------------------------------------------------------
          
          
          box(id = "gestionar_controles", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
              fluidRow(h3("Gestione la creación de un nuevo control y/o una asociación:"),align = 'center' ),
              box(id = "gestion_campos_controles", width = 7, align = "center", style = "margin: 0; padding: 0; border: none;",
                  fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                           h3("Diligencie los campos que desee modificar: "), align = "center"),
                  fluidRow(
                    column(6, textInput('cambiar_nombre_control', label = 'Nombre Control')),
                    column(6, selectInput("cambiar_responsable_control", label = "Responsable del Control", choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                                     filter(APROBADOR == 1) %>% 
                                                                                                                                     pull(CARGO))), selected = ''))
                  ),
                  fluidRow(textAreaInput("cambiar_descripcion_control", h3("Descripción del Control"), width = "100%")),
                  fluidRow(
                    column(4, selectInput("cambiar_colte_clase_control", label = "Clase", choices = c("Automático", "Manual", 'Semiautomático'))),
                    column(4, selectInput("cambiar_colte_tipo_control", label = "Tipo", choices = c("Correctivo", "Detectivo", "Preventivo", "Protección"))),
                    column(4, selectInput("cambiar_colte_documentacion_control", label = "Documentacion", choices = c("Si", "No")))),
                  fluidRow(
                    column(4, selectInput("cambiar_colte_responsable_control", label = "Responsable", choices = c("Si", "No"))),
                    column(4, selectInput("cambiar_colte_complejidad_control", label = "Complejidad", choices = c("Alta", "Media", "Baja"))),
                    column(4, selectInput("cambiar_colte_autoevaluacion", label = "Autoevaluación", choices = c("Continua", "No se hace", "Frecuente")))),
                  fluidRow(
                    column(4),
                    column(4, selectInput("cambiar_colte_evidencia_control", label = 'Evidencia', choices = c('Conservada', 'No conservada', 'No se deja evidencia'))),
                    column(4)),
                  fluidRow(
                    column(6,numericInput('cambiar_control_mitigacion_ocurrencia', label = 'Mitigación Ocurrencia', value = 0, min = 0, max = 100, step = 5)),
                    column(6,numericInput('cambiar_control_mitigacion_impacto', label = 'Mitigación Impacto', value = 0, min = 0, max = 100, step = 5))),
                  fluidRow(
                    h3("Puntaje del Control"), align = 'center'),
                  fluidRow(textOutput("cc_alaga_control_putaje"))),
              box(id = "informacion_control_actual", width = 5, align = "center", style = "margin: 0; padding: 0; border: none;",
                  fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                           h3("Información Actual del Control"), align = "center"),
                  fluidRow(
                    column(6, h3('Nombre del Control')),
                    column(6, h3('Responsable del Control'))
                  ),
                  fluidRow(
                    column(6, textOutput('cc_nombre_actual')),
                    column(6, textOutput("responsable_del_control"))
                  ),
                  fluidRow(h3("Descripción del Control"), align = 'center'),
                  fluidRow(textOutput("cc_descripcion_control_actual")
                  ),
                  fluidRow(
                    column(4, h3("Clase Control")),
                    column(4, h3("Tipo Control")),
                    column(4, h3("Documentación"))
                  ),
                  fluidRow(
                    column(4, textOutput("cc_clase_control")),
                    column(4, textOutput("cc_tipo_control")),
                    column(4, textOutput("cc_doc_control"))
                  ),
                  fluidRow(
                    column(4, h3("Responsable")),
                    column(4, h3("Complejidad")),
                    column(4, h3("Autoevaluacion"))
                  ),
                  fluidRow(
                    column(4, textOutput("cc_responsable_control")),
                    column(4, textOutput("cc_complejidad_control")),
                    column(4, textOutput("cc_autoevaluacion_control"))
                  ),
                  fluidRow(
                    column(4),
                    column(4, h3('Evidencia Control')),
                    column(4)
                  ),
                  fluidRow(
                    column(4),
                    column(4, textOutput('cc_evidencia_control')),
                    column(4)
                  ),
                  fluidRow(
                    column(6, h3('Mitigación Ocurrencia')),
                    column(6, h3 ('Mitigación Impacto'))
                  ),
                  fluidRow(
                    column(6, textOutput('cc_mit_ocurrencia')),
                    column(6, textOutput('cc_mit_impacto'))
                  )
              )
          ),
          
          ### Eros --------------------------------------------------------------------
          
          
          box(id = "gestionar_eros", width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
              fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                       h3 ("Información del ERO Registrado"), align = 'center'),
              box (id = "gestion_campos_eros", width = 7, align = "center", style = "margin: 0; padding: 0; border: none;",
                   fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                            h3("Diligencie los campos que desee modificar: "), align = "center"),
                   fluidRow(selectInput("cambiar_tipo_ero", label = "Tipo de Riesgo",  choices = c("Materializado", "Potencial"))),
                   fluidRow(
                     column(4,selectInput("cambiar_Macroproceso_gestor", label = 'Macroproceso', choices = c('',unique(organigrama$Macroproceso)), selected = '')),
                     column(4,selectInput("cambiar_Proceso_gestor", label = 'Proceso', choices = NULL)),
                     column(4,selectInput("cambiar_Subproceso_gestor", label = 'Subproceso', choices = NULL))
                   ),
                   fluidRow(
                     column(4, airDatepickerInput("cambiar_fecha_inicio", label = "Fecha de Inicio",
                                                  autoClose = TRUE,
                                                  dateFormat = "yyyy-MM-dd",
                                                  clearButton = TRUE,
                                                  language = 'es',
                                                  timepicker = TRUE,
                                                  timepickerOpts = list(minutesStep = 5)
                     )),
                     column(4, airDatepickerInput("cambiar_fecha_finalizacion", label = "Fecha de Finalización",
                                                  autoClose = TRUE,
                                                  dateFormat = "yyyy-MM-dd",
                                                  clearButton = TRUE,
                                                  language = 'es',
                                                  timepicker = TRUE,
                                                  timepickerOpts = list(minutesStep = 5)
                     )),
                     column(4, airDatepickerInput("cambiar_fecha_descubrimiento", label = "Fecha de Descubrimiento",
                                                  autoClose = TRUE,
                                                  dateFormat = "yyyy-MM-dd",
                                                  clearButton = TRUE,
                                                  language = 'es',
                                                  timepicker = TRUE,
                                                  timepickerOpts = list(minutesStep = 5)
                     ))),
                   # fluidRow(
                   #   column(4, timeInput("cambiar_hora_fecha_inicio", label = "Hora de Inicio:")),
                   #   column(4, timeInput("cambiar_hora_fecha_finalizacion", label = "Hora de Finalización")),
                   #   column(4, timeInput("cambiar_hora_fecha_descubrimiento", label = "Hora de Descubrimiento"))),
                   fluidRow(
                     column(12, selectInput("cambiar_riesgo_casos",
                                            label = "Riesgo a Escoger",
                                            choices = NULL))
                   ),
                   fluidRow(
                     column(12, textOutput("id_riesgo_escogido_gestor"))
                   ),
                   fluidRow(
                     column(4, h3("Riesgo Operacional 1:")),
                     column(4, h3("Riesgo Operacional 2:")),
                     column(4, h3("Riesgo Operacional 3:"))
                   ),
                   fluidRow(
                     column(4, textOutput("cambiar_ero_operacional1")),
                     column(4, textOutput("cambiar_ero_operacional2")),
                     column(4, textOutput("cambiar_ero_operacional3"))
                   ),
                   fluidRow(
                     column(6, selectInput("cambiar_linea1_ero", label = "Línea de Negocio 1", choices = c('',unique(lineas_negocio$Lineas_negocio_1)))),
                     column(6, selectInput("cambiar_linea2_ero", label = "Línea de Negocio 2", choices = NULL))),
                   fluidRow(
                     column(4,selectInput("cambiar_departamento_ero_gest", label = 'Departamento', choices = unique(catalogo_sacE$Nombre.Departamento))),
                     column(4,selectInput("cambiar_municipio_ero_gest", label = 'Municipio', choices = NULL)),
                     column(4,selectInput("cambiar_prioridad_ero", label = 'Prioridad', choices = c('URGENTE','ALTA', 'NORMAL', 'BAJA')))
                   ),
                   fluidRow(textAreaInput("cambiar_ero_descripcion", h3("Descripción del Evento"), width = "100%", rows = 5)),
                   fluidRow(
                     column(4, selectInput("cambiar_producto_ero", label = 'Producto', choices = c("CUENTA DE AHORROS DIGITAL","TARJETA DÉBITO","CUENTA AHORROS",
                                                                                                   "CDTs","FACTORING/TRIANGULACIÓN","CRÉDITO EMPRESARIAL","LEASING","TARJETA CRÉDITO",
                                                                                                   "LIBRE INVERSIÓN","AUTOPROPIO","CESIONES DE CRÉDITO MASIVO","TARJETA PREPAGO",
                                                                                                   "NO RELACIONADO A PRODUCTOS O SERVICIOS","COMPRA Y VENTA DE DIVISAS","GIROS DIRECTOS Y FINANCIADOS",
                                                                                                   "SEGUROS VOLUNTARIOS","DESCUENTOS CARTERA MONEDA EXTRANJERA","CRÉDITO FINAGRO",
                                                                                                   "DERIVADOS - FORWARD","CRÉDITO BANCOLDEX"))),
                     
                     column(4, selectInput("cambiar_ero_area", label = 'Area', choices = c('Centro Coltejer Medellín', 'Oviedo Medellín', 'Unicentro Medellín', 'Sandiego Medellín',
                                                                                           'Bogotá Principal',	'Bogotá El Nogal', 'Bogotá Centro Internacional',	'Bogotá Gran Estación',
                                                                                           'Bogotá Santafé',	'Bogotá Centro Mayor', 'Bogotá Plaza Imperial',	'Barranquilla',	'Bucaramanga',
                                                                                           'Cúcuta',	'Manizales', 'Pereira', 'Cali',	'Prestige Medellín',	'Dirección Comercio Exterior',
                                                                                           'Dirección De Servicio Al Cliente',	'Dirección De Tesorería Y Captaciones',	'Dirección General',
                                                                                           'Dirección Operativa De Crédito Masivo',	'Gerencia Administrativa',	'Gerencia Mesa De Dinero',
                                                                                           'Gerencia Auditoría',	'Gerencia Contabilidad',	'Gerencia Cumplimiento',	'Gerencia Gestión Humana',
                                                                                           'Gerencia De Canales',	'Gerencia Medios De Pago',	'Gerencia Mercadeo Y Comunicaciones',	'Gerencia Operaciones',
                                                                                           'Gerencia Planeación Financiera',	'Gerencia De Riesgos',	'Gerencia Normalización Y Cobranza',
                                                                                           'Secretaria General',	'Vicepresidencia Crédito',	'Vicepresidencia Tecnología',	'Vicepresidencia Jurídica',
                                                                                           'Vicepresidencia Segmento Empresarial',	'Vicepresidencia Segmento Personas'))),
                     
                     column(4, selectInput("cambiar_ero_canal", label = 'Canal', choices = c("CORREO INSTITUCIONAL","GERENTE DE CUENTA","AGENCIA","COBRANZAS Y NORMALIZACIÓN",
                                                                                             "OPERACIONES","PRESIDENCIA","JURÍDICA","DIGIT@L PERSONAS","SERVICIO AL CLIENTE",
                                                                                             "DEFENSOR CONSUMIDOR FINANCIERO","SUPERINTENDENCIA FINANCIERA","AUTORREGULADOR DEL MERCADO DE VALORES",
                                                                                             "DIGIT@L EMPRESAS","PAGINA WEB","MERCADEO","CONTACT CENTER","REDES SOCIALES","CONTABILIDAD",
                                                                                             "SEGURIDAD DE LA INFORMACIÓN","AUDITORÍA","CHAT","REVISORÍA FISCAL","NO APLICA")))
                   )
              ),
              box (id = "campos_actuales_eros", width = 5, align = "center", style = "margin: 0; padding: 0; border: none;",
                   fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                            h3("Información Actual del ERO"), align = "center"),
                   fluidRow(h3("Tipo de Riesgo"), align = 'center'),
                   fluidRow(textOutput("tipo_riesgo_ero_actual")),
                   fluidRow(
                     column(4, h3("ID Macroproceso")),
                     column(4, h3("ID Proceso")),
                     column(4, h3("ID Subproceso"))
                   ),
                   fluidRow(
                     column(4, textOutput("id_macro_ero_actual")),
                     column(4, textOutput("id_proceso_ero_actual")),
                     column(4, textOutput("subproceso_ero_actual"))
                   ),
                   fluidRow(h3("Fechas:")),
                   fluidRow(
                     column(4, h3("Inicio")),
                     column(4, h3("Finalización")),
                     column(4, h3("Descubrimiento"))),
                   fluidRow(
                     column(4, textOutput("finicio_actual")),
                     column(4, textOutput("ffinalizacion_actual")),
                     column(4, textOutput("fdescubrimiento_actual"))),
                   fluidRow(
                     column(12, h3("Riesgo Actual"))
                   ),
                   fluidRow(
                     column(12, textOutput("riesgo_actual_gestion_eros"))
                   ),
                   fluidRow(
                     column(6, h3("Linea Neg. 1")),
                     column(6, h3("Linea Neg. 2"))
                   ),
                   fluidRow(
                     column(6, textOutput("linea1_ero_actual")),
                     column(6, textOutput("linea2_ero_actual"))
                   ),
                   fluidRow(
                     column(4, h3("Departamento")),
                     column(4, h3("Municipio")),
                     column(4, h3("Prioridad"))),
                   fluidRow(
                     column(4, textOutput("departamento_actual")),
                     column(4, textOutput("municipio_actual")),
                     column(4, textOutput("prioridad_actual"))),
                   fluidRow(
                     column(4),
                     column(4, h3("Descripcion")),
                     column(4)),
                   fluidRow(uiOutput("descr_ero_actual")),
                   fluidRow(
                     column(4, h3("Producto")),
                     column(4, h3("Area")),
                     column(4, h3("Canal"))
                   ),
                   fluidRow(
                     column(4, textOutput("prod_usuario_ero_actual")),
                     column(4, textOutput("area_ero_actual")),
                     column(4, textOutput("canal_ero_actual"))
                   )
              )
          ),
          box(id = "asociar_controles", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
              box(id = "informacion_control_actual", width = 6, align = "center", style = "margin: 0; padding: 0; border: none;",
                  fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                           h3("Información Actual del Control"), align = "center"),
                  fluidRow(h3('Nombre del Control')),
                  fluidRow(textOutput('ac_nombre_actual')),
                  fluidRow(
                    column(4, h3("Clase Control")),
                    column(4, h3("Tipo Control")),
                    column(4, h3("Documentación"))
                  ),
                  fluidRow(
                    column(4, textOutput("ac_clase_control")),
                    column(4, textOutput("ac_tipo_control")),
                    column(4, textOutput("ac_doc_control"))
                  ),
                  fluidRow(h3("Descripción del Control"), align = 'center'),
                  fluidRow(textOutput("ac_descripcion_control_actual")),
                  fluidRow(
                    column(4, h3("Responsable")),
                    column(4, h3("Complejidad")),
                    column(4, h3("Autoevaluacion"))
                  ),
                  fluidRow(
                    column(4, textOutput("ac_responsable_control")),
                    column(4, textOutput("ac_complejidad_control")),
                    column(4, textOutput("ac_autoevaluacion_control"))
                  ),
                  fluidRow(
                    column(6, h3('Mitigación Ocurrencia')),
                    column(6, h3 ('Mitigación Impacto'))
                  ),
                  fluidRow(
                    column(6, textOutput('ac_mit_ocurrencia')),
                    column(6, textOutput('ac_mit_impacto'))
                  ),
                  fluidRow(
                    column(4),
                    column(4, h3('Evidencia Control')),
                    column(4)
                  ),
                  fluidRow(
                    column(4),
                    column(4, textOutput('ac_evidencia_control')),
                    column(4))
              ),
              box(id = 'informacion_riesgo_actual',
                  fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",h3("Información Actual: ")),
                  fluidRow(column(4, h3("ID Riesgo: ")),
                           column(4, h3("Materializado")),
                           column(4, h3("ID_Proceso"))),
                  fluidRow(column(4, textOutput("ac_gestor_id_riesgo_activo")),
                           column(4, textOutput("ac_gestor_id_materializado_activo")),
                           column(4, textOutput("ac_gestor_tipo_riesgo"))),
                  fluidRow(column(4, h3("Subproceso")),
                           column(4, h3('Impacto')),
                           column(4, h3('Responsable'))),
                  fluidRow(column(4, textOutput('ac_subproceso_activo')),
                           column(4, textOutput('ac_impacto_activo_1')),
                           column(4, textOutput('ac_responsable_activo'))),
                  fluidRow(column(12, h3("Descripción"))),
                  fluidRow(column(12, textOutput("ac_gestor_desripcion_caso"))),
                  fluidRow(column(12, h3('Agenta Generador: '))),
                  fluidRow(column(12, textOutput('ac_agente_generador'))),
                  fluidRow(column(4, h3('R.Oper 1')),
                           column(4, h3('R.Oper 2')),
                           column(4, h3('R.Oper 3'))),
                  fluidRow(column(4, textOutput('ac_ropera1')),
                           column(4, textOutput('ac_ropera2')),
                           column(4, textOutput('ac_ropera3'))),
                  fluidRow(column(4, h3("Probabilidad: ")),
                           column(4, h3("Impacto")),
                           column(4, h3("Riesgo Inherente"))),
                  fluidRow(column(4, textOutput("ac_prob_activo")),
                           column(4, textOutput("ac_impacto_activo")),
                           column(4, textOutput("ac_severidad"))),
                  fluidRow(h3("Severidad")),
                  fluidRow(textOutput("ac_nivel_inherente_activo"))
              )
          )
      ),
      box(id="informacion_general", width = 12,
          fluidRow(h3("¡Bienvenido al Módulo de Gestión!")),
          fluidRow(align = 'center',
                   p("Aún no hay casos  por gestionar. Por favor recarga el aplicativo si esperabas ver algo. \n
                          O selecciona un caso para comenzar con su gestión. "))
      ),
      br(),
      fluidRow(
        box(id="informacion_general_subir", width = 12,
            fluidRow(
              column(4),
              column(4,uiOutput('submit.button')),
              column(4)
            )
        )
      ),
      
      ### Cerrar Ero --------------------------------------------------------------
      
      br(),
      fluidRow(
        box(id="cerrar_ero", width = 12,
            fluidRow(
              column(4),
              column(4, selectInput("cerra_ero_tipo_cierre", "Tipo de cierre", choices = c('No aplica', 'Duplicado',
                                                                                           'Resuelto'), 
                                    selected = 'Resuelto'), 
                     align = 'center'),
              column(4)
            ),
            fluidRow(
              column(4),
              column(4, actionButton("modal_ero", "Verificar Evento"), align = 'center'),
              column(4)
            ),
            br(),
            fluidRow(
              column(4),
              column(4, actionButton("cerrar_caso", "Cerrar Caso", style = "color: white; background-color: #A21824; border-color: #A21824;")),
              column(4)
            )
        )
      )
    ),
    ## Modificación ------------------------------------------------------------
    
    tabPanel(
      "Gestionar Modificación Caso",
      fluidRow(
        column(4),
        column(4, selectInput("gestor_modificar_id_caso", label = "ID del Caso", choices = NULL), align = 'center'),
        column(4)
      ),
      br(),
      fluidRow(
        column(4),
        column(4, actionButton("inhabilitar_mod",
                               label = "Inhabilitar",
                               icon = icon("triangle-exclamation"),
                               style = "color: white; background-color: #A21824; border-color: #A21824;"), align = 'center'),
        column(4)
      ),
      br(),
      fluidRow(
        column(4),
        column(4, actionButton("cancelar_recuperacion_mod",
                               label = "Cancelar Recuperación",
                               icon = icon("undo"),
                               style = "color: white; background-color: #FF8C00; border-color: #FF8C00;"), align = 'center'),
        column(4)
      ),
      box(id = "gestionar_todos_casos_modificar", width = 12, align = "center",
          
          
        ### Riesgos generales ------------------------------------------------------------
          
          br(),
          box(id = "gestionar_riesgos_modificar", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
              fluidRow(h3("Gestione la modificación de un riesgo:"),align = 'center'),
              box(
                id = "gestion_campos_riesgos_modificar", width = 7, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
                fluidRow(
                  column(12, h3("Diligencie los campos a Modificar"), align = 'center')
                ),
                fluidRow(
                  column(12, selectInput("materializado_mod", label = 'Materializado', choices = c("Si", "No")), align = 'center')
                ),
                fluidRow(style = "margin: 0 auto; ", column(12,textAreaInput("cambiar_descripcion_riesgo_mod", h3("Descripción del Riesgo"), width = "100%"))),
                fluidRow(
                  column(4, selectInput("gestor_cambiar_riesgo_operacional1_mod", label = "Riesgo Operacional Nivel 1:", choices = EDRO_1_choices)),
                  column(4, selectInput("gestor_cambiar_riesgo_operacional_2_mod", label = "Riesgo Operacional Nivel 2:", choices = EDRO_2_choices)),
                  column(4, selectInput("gestor_cambiar_riesgo_operacional_3_mod", label = "Riesgo Operacional Nivel 3:", choices = EDRO_3_choices))),
                fluidRow(
                         column(12, selectInput('relacionado_con_gestor_riesgo_mod', label = 'Relacionado con:', choices = c('SAC', 'SGSI', 'Seguridad Física', 'SGC', 'SGSST', ''), multiple =  T, selected = ''),
                                align = 'center')
                    )
                
          ),
          box(
            id = "gestor_informacion_campos_mod", width = 5, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Información Actual"), align = 'center')
            ),
            fluidRow(
              column(12, h3("Materializado"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("materializado_mod_riesgo"), align = 'center')
            ),
            fluidRow(
              column(12, h3("Descripción"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("detalle_riesgo_mod"), align = 'center')
            ),
            fluidRow(
              column(4, h3("Riesgo Operacional Nivel 1:")),
              column(4, h3("Riesgo Operacional Nivel 2:")),
              column(4, h3("Riesgo Operacional Nivel 3:"))
            ),
            fluidRow(
              column(4, textOutput("RON1_mod")),
              column(4, textOutput("RON2_mod")),
              column(4, textOutput("RON3_mod"))
            ),
            fluidRow(
              column(12, h3("Relacionado Con"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("Relacionado_CON_mod"), align = 'center')
            )
          )
        ),
        
        ### Riesgos subproceso -------------------------------------------------
        
        box(
          id = "gestionar_riesgos_sub_modificar", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
          fluidRow(h3("Gestione la modificación de un riesgo por subproceso:"),align = 'center'),
          box(
            id = "gestion_campos_riesgos_sub_modificar", width = 7, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Diligencie los campos a Modificar"), align = 'center')
            ),
            fluidRow(
              column(6, selectInput("responsable_mod_riesgo_sub", "Responsable", choices = c('', unique(organigramaCOLTE %>% 
                                                                                                           filter(APROBADOR == 1) %>% 
                                                                                                           pull(CARGO)))), 
                     align = 'center'),
              column(6, selectInput('cambiar_tipo_impacto_mod_sub', label = 'Tipo Impacto', choices = c("Pérdida de capital humano","Demandas y costos legales","Disminución directa de activos financieros",
                                                                                                        "Ingresos dejados de percibir","Pérdida de mercado","Multas y sanciones","Pérdida o daños de activos físicos",
                                                                                                        "Reprocesos","Pérdida reputacional","Sobrecostos","Afectación a la confidencialidad de la información",
                                                                                                        "Afectación a la integridad de la información","Afectación a la disponibilidad de la información"),
                                    multiple = T))
            ),
            br(),
            fluidRow(
              column(12, actionButton("add_agente_btn_gestor_mod_sub", "Añadir Agente Generador",
                                     style = "color: white; background-color: #FE4C02; border-color: #FE4C02;"),
                     align = 'center')
            ),
            fluidRow(
              column(12, uiOutput("dynamic_selectors_gestor_mod_sub"), align = 'center')
            ),
            br(),
            fluidRow(
                     column(6,numericInput("cambiar_probabilidad_riesgo_mod_sub", label = "Probabilidad Inherente", value = 1, step = 1, min = 1, max = 5)),
                     column(6,numericInput("cambiar_impacto_riesgo_mod_sub", label = "Impacto Inherente", value = 1, step = 1, min = 1, max = 5)),
            ),
            fluidRow(
                     column(4, h3("Riesgo Inherente")),
                     column(4, h3("Severidad")),
                     column(4, h3('Tratamiento'))
            ),
            fluidRow(
                     column(4, textOutput("gestor_riesgo_actual_mod_sub")),
                     column(4, uiOutput("cambiar_gestor_nivel_actual_riesgo_mod_sub")),
                     column(4, textOutput('cambiar_tratamiento_riesgos_mod_sub'))
            ),
            fluidRow(
              column(4, h3("Probabilidad Residual")),
              column(4, h3("Impacto Residual")),
              column(4, h3("Riesgo Residual"))
            ),
            fluidRow(
              column(4, textOutput("prob_residual_cambiar_riesgo_mod")),
              column(4, textOutput("imp_residual_cambiar_riesgo_mod")),
              column(4, textOutput("riesgo_residual_cambiar_riesgo_mod"))
            ),
            fluidRow(
              column(12, h3("Severidad Residual"), align = 'center')
            ),
            fluidRow(
              column(12, uiOutput("sever_residual_cambiar_riesgo_mod"), align = 'center')
            ),
            br(),
            br(),
            fluidRow(
              column(
                12,
                div(
                  withLoader(
                    dataTableOutput('controles_asociados_riesgo_mod_sub'),
                    type = 'image', loader = 'loader.gif'
                  ),
                  style = "font-size:85%"
                )
              )
            ),
            br()
          ),
          box(
            id = "gestor_informacion_campos_mod_riesgo_sub", width = 5, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Información Actual"), align = 'center')
            ),
            fluidRow(column(6, h3("ID Riesgo")),
                     column(6, h3("Materializado"))),
            fluidRow(column(6, textOutput("gestor_id_riesgo_activo_mod_sub")),
                     column(6, textOutput("gestor_id_materializado_activo_mod_sub"))),
            fluidRow(
              column(4, h3("Macroproceso")),
              column(4, h3("Proceso")),
              column(4, h3("Subproceso"))
            ),
            fluidRow(
              column(4, textOutput("gestor_macroproceso_actual_riesgo_mod_sub")),
              column(4, textOutput("gestor_proceso_actual_riesgo_mod_sub")),
              column(4, textOutput("gestor_subproceso_actual_riesgo_mod_sub"))
            ),
            fluidRow(
              column(12, h3("Descripción"), align = 'center')
              ),
            fluidRow(
              column(12, textOutput("gestor_desripcion_caso_mod_sub"), align = 'center')
              ),
            fluidRow(
              column(4, h3('Riesgo Operacional Nivel 1:')),
              column(4, h3('Riesgo Operacional Nivel 2:')),
              column(4, h3('Riesgo Operacional Nivel 3:'))
              ),
            fluidRow(
              column(4, textOutput('ropera1_mod_sub')),
              column(4, textOutput('ropera2_mod_sub')),
              column(4, textOutput('ropera3_mod_sub'))
            ),
            fluidRow(
              column(6, h3("Impacto")),
              column(6, h3("Relacionado con"))
            ),
            fluidRow(
              column(6, textOutput("impacto_riesgo_mod_sub")),
              column(6, textOutput("Relacionado_con_mod_sub"))
            ),
            br(),
            fluidRow(
              column(12, actionButton(inputId = "calificacion_riesgo_modal", 
                                      label = "Caracteristicas Riesgo",
                                      icon = icon("magnifying-glass")))
            )
          )
        ),
        
        ### Controles generales ------------------------------------------------
        
        box(
          id = "gestionar_controles_general_modificar", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
          fluidRow(h3("Gestione la modificación de un control:"),align = 'center'),
          box(
            id = "gestion_campos_control_general_modificar", width = 7, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Diligencie los campos a Modificar"), align = 'center')
            ),
            fluidRow(
              column(6, textInput('cambiar_nombre_control_mod', label = 'Nombre Control')),
              column(6, selectInput("cambiar_responsable_control_mod", label = "Responsable del Control", choices = c('', unique(organigramaCOLTE %>% 
                                                                                                                               filter(APROBADOR == 1) %>% 
                                                                                                                               pull(CARGO))), selected = ''))
            ),
            fluidRow(textAreaInput("cambiar_descripcion_control_mod", h3("Descripción del Control"), width = "100%")),
            fluidRow(
              column(4, selectInput("cambiar_colte_clase_control_mod", label = "Clase", choices = c("Automático", "Manual", 'Semiautomático'))),
              column(4, selectInput("cambiar_colte_tipo_control_mod", label = "Tipo", choices = c("Correctivo", "Detectivo", "Preventivo", "Protección"))),
              column(4, selectInput("cambiar_colte_documentacion_control_mod", label = "Documentacion", choices = c("Si", "No")))),
            fluidRow(
              column(4, selectInput("cambiar_colte_responsable_control_mod", label = "Responsable", choices = c("Si", "No"))),
              column(4, selectInput("cambiar_colte_complejidad_control_mod", label = "Complejidad", choices = c("Alta", "Media", "Baja"))),
              column(4, selectInput("cambiar_colte_autoevaluacion_mod", label = "Autoevaluación", choices = c("Continua", "No se hace", "Frecuente")))),
            fluidRow(
              column(4),
              column(4, selectInput("cambiar_colte_evidencia_control_mod", label = 'Evidencia', choices = c('Conservada', 'No conservada', 'No se deja evidencia'))),
              column(4)),
            fluidRow(
              column(12, h3("Calificación de Diseño"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("calificacion_diseño_mod_control"), align = 'center')
            )
          ),
          box(
            id = "informacion_control_actual", width = 5, align = "center", style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
            fluidRow(
              column(12, h3("Información Actual del Control"), align = "center")
            ),
            fluidRow(
              column(6, h3("Nombre del control")),
              column(6, h3("Responsable"))
            ),
            fluidRow(
              column(6, textOutput("nombre_control_modificar")),
              column(6, textOutput("responsable_control_modificar"))
            ),
            fluidRow(
              column(12, h3("Descripción del Control"), align = 'center')
            ),
            fluidRow(
              column(12, textOutput("descripcion_modificar_control_g"), align = 'center')
            ),
            # br(),
            # fluidRow(
            #   column(12, h3("Calificación del Control"), align = 'center')
            # ),
            # fluidRow(
            #   column(12, htmlOutput("clase_tipo_doc_mod_control"), align = 'center')
            # ),
            # fluidRow(
            #   column(12, htmlOutput("res_com_auto_mod_control"), align = 'center')
            # ),
            # fluidRow(
            #   column(12, htmlOutput("evidencia_mod_control"), align = 'center')
            # ),
            # br(),
            # fluidRow(
            #   column(12, htmlOutput("calificacion_control_mod"), align = 'center')
            # )
          )
        ),
        br(),
        fluidRow(
          column(12, actionButton("boton_modificar_caso", "Modificar Caso", 
                                icon = icon("pen", lib = "font-awesome"),
                                style = "color: white; background-color: #FE4C02; border-color: #FE4C02;"),
                 align = 'center')
        )
      ),
      box(
        id = "no_casos_modificar", width = 12, align = "center", style = "margin: 0; padding: 0; border: none;",
        fluidRow(
          column(12, h3("¡Bienvenido al Módulo de Modificación!"), align = 'center')
        ),
        fluidRow(
          column(12, p("Aún no hay casos para modificar. Por favor recarga el aplicativo si esperabas ver algo."))
        )
      )
    )
  )
)
    

# Seguimiento -------------------------------------------------------------


ui_seguimiento_gestor <- div(
  fluidRow(
    column(12,
           h3("Modulo Seguimiento"),
           p("Este modulo tiene como finalidad generar una interfaz de chat para que se pueda gestionar el caso ERO lo que permite que
                   el que gestiona el caso pueda seleccionar la persona con la que quiera hablar y así puedan tener una conversación fluida")
    )
  ),
  br(),
  fluidRow(
    column(4),
    column(4, selectInput("plan_id_caso", label = "ID del Caso", choices = NULL)),
    column(4)
  ),
  fluidRow(
    box(id = "seguimiento_chat", width = 12, style = "margin: 0; padding: 0; border: none;",
        fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
        box(id = "gestion_plan", width = 4, style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(
              column(12, radioButtons(
                inputId = "intro_manual", label = NULL, 
                choices = c("Mensajeria", "Introducción Manual"),
                selected = "Mensajeria",
                inline = TRUE
              )
              )
            ),
            fluidRow(
              column(12, selectInput("responsable_plan",
                                     label = 'Enviar Mensaje a:',
                                     choices = unique(union(organigramaCOLTE$NOMBRE, organigramaSARO$NOMBRE))))
            ),
            fluidRow(
              column(12, h3("Gestor del Chat")),
            ),
            fluidRow(
              column(12, textOutput("gestor_chat")),
            ),
            fluidRow(
              column(12,
                     h3("Mensajería y Subida de Archivos"))
            ),
            fluidRow(
              column(12,fileInput("file_seguimiento", "Sube un archivo", multiple = TRUE))
            ),
            fluidRow(
              column(12,
                     textInput("mensaje_plan", "Escribe tu mensaje:", value = ""),
                     actionButton("send", "Enviar"))
            ),
            fluidRow(
              column(12,
                     h3('Archivos Subidos'),
                     uiOutput("fileList"))
            )
        ),
        box(id = "chat_plan", width = 8, style = "margin: 0; padding: 0; border: none;",
            #fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
            br(),
            fluidRow(
              column(4),
              column(4),
              column(4, actionButton(inputId = "anular_pregunta_respuesta",
                                     label = "Anular Caso",
                                     icon = icon("triangle-exclamation"),
                                     style = "color: white; background-color: #A21824; border-color: #A21824;"))
            ),
            fluidRow(
              column(12, h3("Chat"),
                     tags$div(style = "height:400px; overflow-y:scroll; border:1px solid #ccc;", uiOutput("chatBox")))
            )
        ),
        box(
          id = 'seguimiento_historico', width = 12, align = 'center',
          
          fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
          fluidRow(
            column(12,
                   h3('Seguimiento Historico', align = 'center')
            )
          ),
          
          fluidRow(
            column(12,
                   p("Esta sección permite descargar el historial de mensajes tanto de un caso en particular como de todos en conjunto,
                     El boton de abajo permite descargar todos los mensajes de todos los casos incluyendo la fecha de envió.
                     Ademas, como segunda función el selector tiene como finalidad buscar entre todos los casos ya creados individualmente
                     para así desplegar el histórico de mensajes y poder visualizar: nombre, mensaje, archivos enviados y fecha del envío del mensaje.", align = 'center')
            )
          ),
          fluidRow(
            column(4, downloadButton("descarga_todos_casos_mensajes", "Descarga los mensajes de todos los casos"), align = 'center'),
            column(4),
            column(4, actionButton("actualizar_mensajes", "Refrescar", icon = icon("refresh", lib = "glyphicon")), align = 'center')
          ),
          fluidRow(
            column(4),
            column(4, selectizeInput("historico_plan_id", label = "ID del Caso", choices = NULL)),
            column(4)
          ),
          fluidRow(
            column(12,
                   div(style = "text-align: center;",
                       actionButton("buscar_historico", "Buscar", style = "color: white; background-color: #A21824; border-color: #A21824;")
                   )
            )
          ),
          br(),
          fluidRow(
            column(12,
                   conditionalPanel(
                     condition = "input.historico_plan_id !== null && input.historico_plan_id !== ''",
                     div(
                       reactableOutput("tabla_plan"),
                       style = "font-size: 100%"
                     )
                   )
            )
          ),
          br(),
          fluidRow(
            column(4, uiOutput("download_mensajes_ui"), align = 'center'),
            column(4),
            column(4, uiOutput("download_button_ui"), align = 'center')
          )
        )
    ),
    box(id = 'no_seguimiento', width = 12, align = 'center',
        br(),
        fluidRow(p("No tienes casos añadidos para gestionar, por favor si esperabas ver uno recarga el aplicativo."))
    )
  )
)

# Contabilidad ------------------------------------------------------------


ui_contabilidad_gestor <- div(
  fluidRow(
    column(12,
           h3("Modulo de Contabilidad"),
           p("Este modulo tiene como finalidad poder generara reportes contables de los casos EROS y poder contactar con el equipo de contabilidad y el equipo SARO")
    )
  ),
  br(),
  tabsetPanel(
    id = 'panel_contabilidad',
    tabPanel(
      'Registro Contable', value = 'loss_panel_ui',
      fluidRow(
        column(4),
        column(4, selectInput("contabilidad_id_caso", label = "ID del Caso", choices = NULL), align = 'center'),
        column(4)
      ),
      fluidRow(
        box(
          id = "datos_cont", width = 12,
          #fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
          fluidRow(h3("Datos Generales")),
          fluidRow(
            column(4),
            column(4, selectInput("cont_t_perdida", label = "Tipo de Pérdida", choices = c("A", "B"), selected = "B")),
            column(4)
          ),
          fluidRow(
            box(
              id = "campos_recuperacion_cont", width = 12, style = "margin: 0; padding: 0; border: none;",
              fluidRow(h3("Ingrese los siguientes campos:")),
              fluidRow(
                column(3, airDatepickerInput("register_date", label = "Fecha de Registro",
                                             autoClose = FALSE,
                                             dateFormat = "yyyy-MM-dd",
                                             clearButton = TRUE,
                                             language = 'es',
                                             timepicker = TRUE,
                                             timepickerOpts = list(minutesStep = 1))),
                column(3, numericInput("brute_q", label = "Cuantía Bruta", value = 0, min = 0)),
                column(3, selectInput("nombre_perdida_puc", label = "Nombre PUC monto de la perdida", choices = c(toupper(cuentas_contables$`Nombre cuenta`), '-'), selected = '-')),
                column(3, selectInput("monto_perdida_puc", label = "Cuenta PUC monto de la perdida", choices = c(cuentas_contables$Subcuenta, '-'), selected = '-'))
              ),
              fluidRow(
                column(4),
                column(3, selectInput("currency", label = "Divisa", choices = c('Bolivar Fuerte','Chelin Austriaco',
                                                                                'Corona Danesa', 'Corona Sueca', 'Dólar Australiano', 'Dólar Canadiense', 'Dólar Neozelandes',
                                                                                'Dólares', 'Euro', 'Florin Holandes', 'Franco Belga', 'Franco Frances', 'Franco Suizo',
                                                                                'Libra Esterlina', 'Lira Italiana', 'Marco Aleman', 'Moneda Cierre Pesos', 'Pesesta Española',
                                                                                'Pesos', 'Tasa Divisa Pesos', 'Unidad de Valor Real', 'Yen Japones', '-'), selected = 'Pesos')),
                column(3, numericInput("tasa_cambio_conta_q_bruta", label = "Ingrese tasa de cambio a pesos colombianos", value = 0, min = 0)),
                column(2)
              ),
              br(),
              fluidRow(
                column(4),
                column(4, selectInput("recovery", label = "¿Hubo Recuperación?", choices = c("Sí", "No"), selected = "No"))
              )
            )
          ),
          fluidRow(
            box(
              id = "recovery_cont", width = 12,
              fluidRow(h3("Ingrese las Cuantías de la Recuperación:")),
              fluidRow(
                column(3, airDatepickerInput("recovery_date_seguros", label = "Fecha de Recuperación por Seguros:",
                                             autoClose = FALSE,
                                             dateFormat = "yyyy-MM-dd",
                                             clearButton = TRUE,
                                             language = 'es',
                                             timepicker = TRUE,
                                             timepickerOpts = list(minutesStep = 1))),
                column(3, numericInput("insurance_q", label = "$ Seguros:", value = 0, min = 0)),
                column(3, selectInput("nombre_puc_recuperado", label = "Nombre PUC monto recuperado seguros", choices = c(toupper(cuentas_contables$`Nombre cuenta`), '-'), selected = '-')),
                column(3, selectInput("monto_puc_recuperado", label = "Cuenta PUC monto recuperado seguros", choices = c(cuentas_contables$Subcuenta, '-'), selected = '-'))
              ),
              fluidRow(
                column(4),
                column(3, selectInput("currency_recovery_s", label = "Divisa", c('Bolivar Fuerte','Chelin Austriaco',
                                                                                 'Corona Danesa', 'Corona Sueca', 'Dólar Australiano', 'Dólar Canadiense', 'Dólar Neozelandes',
                                                                                 'Dólares', 'Euro', 'Florin Holandes', 'Franco Belga', 'Franco Frances', 'Franco Suizo',
                                                                                 'Libra Esterlina', 'Lira Italiana', 'Marco Aleman', 'Moneda Cierre Pesos', 'Pesesta Española',
                                                                                 'Pesos', 'Tasa Divisa Pesos', 'Unidad de Valor Real', 'Yen Japones', '-'), selected = 'Pesos')),
                column(3, numericInput("tasa_cambio_conta_q_seguros", label = "Ingrese tasa de cambio a pesos colombianos", value = 0, min = 0)),
                column(2)
              ),
              br(),
              fluidRow(
                column(3, airDatepickerInput("recovery_date_otros", label = "Fecha de Recuperación por Otros:",
                                             autoClose = FALSE,
                                             dateFormat = "yyyy-MM-dd",
                                             clearButton = TRUE,
                                             language = 'es',
                                             timepicker = TRUE,
                                             timepickerOpts = list(minutesStep = 1))),
                column(3, numericInput("other_q", label = "$ por Otros:", value = 0, min = 0)),
                column(3, selectInput("nombre_puc_otros", label = "Nombre PUC monto recuperado por otros", choices = c(toupper(cuentas_contables$`Nombre cuenta`), '-'), selected = '-')),
                column(3, selectInput("puc_recup_otros", label = "Cuenta PUC monto recuperado por otros", choices = c(cuentas_contables$Subcuenta, '-'), selected = '-'))
              ),
              fluidRow(
                column(4),
                column(3, selectInput("currency_recovery_other", label = "Divisa", c('Bolivar Fuerte','Chelin Austriaco',
                                                                                     'Corona Danesa', 'Corona Sueca', 'Dólar Australiano', 'Dólar Canadiense', 'Dólar Neozelandes',
                                                                                     'Dólares', 'Euro', 'Florin Holandes', 'Franco Belga', 'Franco Frances', 'Franco Suizo',
                                                                                     'Libra Esterlina', 'Lira Italiana', 'Marco Aleman', 'Moneda Cierre Pesos', 'Pesesta Española',
                                                                                     'Pesos', 'Tasa Divisa Pesos', 'Unidad de Valor Real', 'Yen Japones', '-'), selected = 'Pesos')),
                column(3, numericInput("tasa_cambio_conta_q_otros", label = "Ingrese tasa de cambio a pesos colombianos", value = 0, min = 0)),
                column(2)
              )
            )
          ),
          fluidRow(
            column(4, fluidRow(h3("Recuperación Total"), textOutput("recovery_q"))),
            column(4),
            column(4, fluidRow(h3("Pérdida Neta"), textOutput("total_loss")))
          ),
          br(),
          fluidRow(
            box(
              id = "botons_confirm_cont", width = 12, style = "margin: 0; padding: 0; border: none;",
              fluidRow(style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;"),
              br(),
              fluidRow(
                column(6, div(style = "text-align: center;",
                              actionButton("llamar_contabilidad", "Notificar a Contabilidad", style = "color: white; background-color: #A21824; border-color: #A21824;")
                )),
                column(6, div(style = "text-align: center;",
                              actionButton("enviar_contabilidad", "Enviar Registro Contable", style = "color: white; background-color: #A21824; border-color: #A21824;")
                ))
              )
            )
          ),
          br(),
          br(),
          br(),
          br(),
          fluidRow(
            column(
              12, h3('Seguimiento')
            )
          ),
          fluidRow(
            column(1),
            column(
              10, div(withLoader(
                dataTableOutput('tabla_informe_contable_individual'), type = 'image', loader = 'loader.gif'
              ), style = "font-size:85%")
            ),
            column(1)
          ),
        )
      )
    ),
    tabPanel(
      'Seguimiento', value = 'loss_table_UI',
      fluidRow(
        style = "border-top: 1px solid #eee; width: 80%; margin: 0 auto;",
        column(
          12, h3('Seguimiento Contable')
        )
      ),
      fluidRow(
        column(1),
        column(
          10, div(withLoader(
            dataTableOutput('tabla_informe_contable'), type = 'image', loader = 'loader.gif'
          ), style = "font-size:85%")
        ),
        column(1)
      ),
      fluidRow(
        column(4),
        column(4, downloadButton("download_excel", "Descargar Historico")),
        column(4)
      )
    )
  )
)

# Plan de acción ----------------------------------------------------------


ui_plan_de_accion_tab <- div(
  fluidRow(
    column(12,
           h3("Modulo Plan de Acción"),
           p("Este modulo tiene como finalidad generar un plan de acción para un caso o varios casos ERO.")
    )
  ),
  br(),
  fluidRow(
    column(4),
    column(4, selectInput("necesita_plan", label = "Plan de Acción", choices = c("Crear Plan de Acción", "Seleccionar plan de Acción"), selected = "Crear Plan de Acción")), align = 'center',
    column(4)
  ),
  fluidRow(
    box(id = "ingresar_campos", width = 12,
        fluidRow(
          column(12, h3("Ingrese los campos pertinentes"), align = 'center')
        ),
        fluidRow(
          column(4),
          column(4, selectizeInput("eventos_plan_accion", label= "Eventos de Riesgo Relacionados", choices = NULL, selected  ='', multiple = TRUE), align = 'center'),
          column(4)
        ),
        fluidRow(
          column(4, dateInput("start_plan", label = "Fecha Registro Plan: ", format = "yyyy-mm-dd", value = NA), align = 'center'),
          column(4, dateInput("end_plan", label = "Fecha Estimada Fin: ", format = "yyyy-mm-dd", value = NA), align = 'center'),
          column(4, selectInput("objetivo_plan", label  = "Objetivo del plan de acción", choices = list("Disminución de costos", "Mejora al monitoreo y control de procesos",
                                                                                                        "Diseño y documentación de procesos", "Optimización de procesos",
                                                                                                        "Evaluación de Controles de SARLAFT", ''), multiple = TRUE, selected = ''),
                 align = 'center'
          )),
        fluidRow(
          column(4, selectInput("responsable_plan_accion", label = "Responsable del Plan", choices = c(unique(organigramaCOLTE$CARGO), ''), selected = ''), align = 'center'),
          column(4, selectInput("seguimiento_plan_accion", label = "Tiene Seguimiento", choices = c("Sí", "No", ''), selected = ''), align = 'center'),
          column(4, selectInput("area_plan_accion", label = "Area", choices = c('Centro Coltejer Medellín', 'Oviedo Medellín', 'Unicentro Medellín', 'Sandiego Medellín',
                                                                                'Bogotá Principal',	'Bogotá El Nogal', 'Bogotá Centro Internacional',	'Bogotá Gran Estación',
                                                                                'Bogotá Santafé',	'Bogotá Centro Mayor', 'Bogotá Plaza Imperial',	'Barranquilla',	'Bucaramanga',
                                                                                'Cúcuta',	'Manizales', 'Pereira', 'Cali',	'Prestige Medellín',	'Dirección Comercio Exterior',
                                                                                'Dirección De Servicio Al Cliente',	'Dirección De Tesorería Y Captaciones',	'Dirección General',
                                                                                'Dirección Operativa De Crédito Masivo',	'Gerencia Administrativa',	'Gerencia Mesa De Dinero',
                                                                                'Gerencia Auditoría',	'Gerencia Contabilidad',	'Gerencia Cumplimiento',	'Gerencia Gestión Humana',
                                                                                'Gerencia De Canales',	'Gerencia Medios De Pago',	'Gerencia Mercadeo Y Comunicaciones',	'Gerencia Operaciones',
                                                                                'Gerencia Planeación Financiera',	'Gerencia De Riesgos',	'Gerencia Normalización Y Cobranza',
                                                                                'Secretaria General',	'Vicepresidencia Crédito',	'Vicepresidencia Tecnología',	'Vicepresidencia Jurídica',
                                                                                'Vicepresidencia Segmento Empresarial',	'Vicepresidencia Segmento Personas', ''), selected = ''), align = 'center')
        ),
        fluidRow(
          column(4, selectInput("macroproceso_plan_accion", label = "Macroproceso", choices = c('',unique(organigrama$Macroproceso)), selected = ''), align = 'center'),
          column(4, selectInput("proceso_plan_accion", label = "Proceso", choices = NULL), align = 'center'),
          column(4, selectInput("subproceso_plan_accion", label = "Subproceso", choices = NULL), align = 'center')
        ),
        fluidRow(
          column(4, selectInput("riesgos_plan_accion", label = "Riesgos Materializados", choices = c(unique(riesgos_colte$ID_Riesgo_Subproceso), ''), selected = ''), align = 'center'),
          column(4, textInput("aplicativos_plan_accion", label = "Aplicativos Afectados"), align = 'center'),
          column(4, textInput("causa_plan_accion", label = "Causa del evento"), align = 'center')
        ),
        fluidRow(
          column(6, textInput("controles_creados_plan", label = "Controles Creados"), align = 'center'),
          column(6, selectInput("controles_fallos_plan", label = "Controles que Fallaron", choices = c(sort(as.numeric(unique(controles_colte$ID_Control)), decreasing = TRUE),''), multiple = TRUE), align = 'center'),
        ),
        fluidRow(
          column(6, selectInput("continuidad_plan_accion", label = "Afecta Continuidad", choices = c("Sí", "No", ''), selected = ''), align = 'center'),
          column(6, textInput("continuidad_text_plan", label = "Descripción"), align = 'center')
        ),
        fluidRow(
          column(12, textAreaInput("desc_plan_accion", h3("Descripción del Plan de Acción"), width = "100%", rows = 3), align = 'center')
        ),
        br(),
        fluidRow(
          column(12,
                 div(style = "text-align: center;",
                     actionButton("confirmar_plan", "Confirmar Plan", style = "color: white; background-color: #A21824; border-color: #A21824;")
                 )
          )
        )
    ),
    box(
      id = "seleccionar_plan_accion_box", width = 12,
      fluidRow(
        column(12, selectInput("seleccionar_plan_accion", label = "Seleccione Plan de Acción", choices = NULL)), align = 'center'
      ),
      box(
        id = 'datos_plan_actual', width = 12,
        fluidRow(
          column(6),
          column(6, 
                 conditionalPanel(
                   condition = "output.es_personal_saro == true",
                   checkboxInput("editar_plan_accion", "Habilitar Edición", value = FALSE)
                 ), 
                 align = 'center')
        ),
        fluidRow(
          column(12, h3("Eventos de Riesgo Relacionados")), align = 'center'
        ),
        fluidRow(
          column(12, textOutput("eventos_plan_id_seleccionado")), align = "center"
        ),
        fluidRow(
          column(4, h3("Fecha de Registro del Plan")),
          column(4, h3("Fecha Estimada de Finalización")),
          column(4, h3("Objetivo del plan de acción"))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(4, textOutput("fecha_registro_plan_seleccionado")),
            column(4, textOutput("fecha_registro_plan_finalización")),
            column(4, textOutput("objetivo_registro_plan"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(4, dateInput("edit_start_plan", label = NULL, format = "yyyy-mm-dd")),
            column(4, dateInput("edit_end_plan", label = NULL, format = "yyyy-mm-dd")),
            column(4, selectInput("edit_objetivo_plan", label = NULL, choices = list("Disminución de costos", "Mejora al monitoreo y control de procesos",
                                                                                     "Diseño y documentación de procesos", "Optimización de procesos",
                                                                                     "Evaluación de Controles de SARLAFT"), multiple = TRUE))
          )
        ),
        fluidRow(
          column(4, h3("Responsable del Plan")),
          column(4, h3("Seguimiento")),
          column(4, h3("Area"))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(4, textOutput("responsable_plan_seleccionado")),
            column(4, textOutput("seguimiento_plan_seleccionado")),
            column(4, textOutput("area_registro_plan_seleccionado"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(4, selectInput("edit_responsable_plan_accion", label = NULL, choices = c(unique(organigramaCOLTE$CARGO), ''), selected = '')),
            column(4, selectInput("edit_seguimiento_plan_accion", label = NULL, choices = c("Sí", "No", ''), selected = '')),
            column(4, selectInput("edit_area_plan_accion", label = NULL, choices = c('Centro Coltejer Medellín', 'Oviedo Medellín', 'Unicentro Medellín', 'Sandiego Medellín',
                                                                                     'Bogotá Principal',	'Bogotá El Nogal', 'Bogotá Centro Internacional',	'Bogotá Gran Estación',
                                                                                     'Bogotá Santafé',	'Bogotá Centro Mayor', 'Bogotá Plaza Imperial',	'Barranquilla',	'Bucaramanga',
                                                                                     'Cúcuta',	'Manizales', 'Pereira', 'Cali',	'Prestige Medellín',	'Dirección Comercio Exterior',
                                                                                     'Dirección De Servicio Al Cliente',	'Dirección De Tesorería Y Captaciones',	'Dirección General',
                                                                                     'Dirección Operativa De Crédito Masivo',	'Gerencia Administrativa',	'Gerencia Mesa De Dinero',
                                                                                     'Gerencia Auditoría',	'Gerencia Contabilidad',	'Gerencia Cumplimiento',	'Gerencia Gestión Humana',
                                                                                     'Gerencia De Canales',	'Gerencia Medios De Pago',	'Gerencia Mercadeo Y Comunicaciones',	'Gerencia Operaciones',
                                                                                     'Gerencia Planeación Financiera',	'Gerencia De Riesgos',	'Gerencia Normalización Y Cobranza',
                                                                                     'Secretaria General',	'Vicepresidencia Crédito',	'Vicepresidencia Tecnología',	'Vicepresidencia Jurídica',
                                                                                     'Vicepresidencia Segmento Empresarial',	'Vicepresidencia Segmento Personas', ''), selected = ''))
          )
        ),
        fluidRow(
          column(4, h3("Macroproceso")),
          column(4, h3("Proceso")),
          column(4, h3('Subproceso'))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(4, textOutput("macroproceso_plan_seleccionado")),
            column(4, textOutput("proceso_plan_seleccionado")),
            column(4, textOutput("subproceso_plan_seleccionado"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(4, selectInput("edit_macroproceso_plan_accion", label = NULL, choices = c('',unique(organigrama$Macroproceso)), selected = '')),
            column(4, selectInput("edit_proceso_plan_accion", label = NULL, choices = NULL)),
            column(4, selectInput("edit_subproceso_plan_accion", label = NULL, choices = NULL))
          )
        ),
        fluidRow(
          column(4, h3("Riesgos Materializados")),
          column(4, h3("Aplicativos Afectados")),
          column(4, h3("Causa del Evento"))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(4, textOutput("riesgos_materializados_seleccionado")),
            column(4, textOutput("aplicativos_afectados_seleccionado")),
            column(4, textOutput("causa_evento_plan_seleccionado"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(4, selectInput("edit_riesgos_plan_accion", label = NULL, choices = c(unique(riesgos_colte$ID_Riesgo_Subproceso), ''), selected = '')),
            column(4, textInput("edit_aplicativos_plan_accion", label = NULL)),
            column(4, textInput("edit_causa_plan_accion", label = NULL))
          )
        ),
        fluidRow(
          column(4, h3("Controles Creados")),
          column(4, h3("Controles que Fallaron")),
          column(4, h3("Afecta Continuidad"))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(4, textOutput("controles_creados_plan")),
            column(4, textOutput("controles_fallados_plan")),
            column(4, textOutput("afecta_plan_seleccionado"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(4, textInput("edit_controles_creados_plan", label = NULL)),
            column(4, selectInput("edit_controles_fallos_plan", label = NULL, choices = c(sort(as.numeric(unique(controles_colte$ID_Control)), decreasing = TRUE),''), multiple = TRUE)),
            column(4, selectInput("edit_continuidad_plan_accion", label = NULL, choices = c("Sí", "No", ''), selected = ''))
          )
        ),
        fluidRow(
          column(12, h3('Descripción del Plan de Acción'))
        ),
        conditionalPanel(
          condition = "!input.editar_plan_accion",
          fluidRow(
            column(12, textOutput("descripcion_plan_seleccionado"))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          fluidRow(
            column(12, textAreaInput("edit_desc_plan_accion", label = NULL, width = "100%", rows = 3))
          )
        ),
        conditionalPanel(
          condition = "input.editar_plan_accion",
          br(),
          fluidRow(
            column(12,
                   div(style = "text-align: center;",
                       actionButton("actualizar_plan", "Actualizar Plan", style = "color: white; background-color: #FE4C02; border-color: #FE4C02;")
                   )
            )
          )
        )
      ),
      br(),
      box(
        id = 'no_hay_plan_accion', width = 12,
        fluidRow(p("No tiene ningun plan de acción asignado."))
      )
    )
  )
)

# Reporteria --------------------------------------------------------------


ui_reporteria_tab <- div(
  fluidRow(
    column(12,
           h3("Modulo Descarga de Reportes"),
           p("Este modulo tiene como finalidad facilitar la descarga de reportes de todos los casos creados previamente, estos pueden ser descargados ya finalizados y cerrados o también cuando estos estén en proceso de aprobación.")
    )
  ),
  br(),
  fluidRow(
    column(6,
           div(style = "text-align: left;",
               downloadButton("seguimiento_matriz_eventos", "Descargar la matriz de eventos de riesgo")
           )
    ),
    column(6,
           div(style = "text-align: right;",
               downloadButton("seguimiento_matriz_eventos_estructura", "Descargar la matriz de seguimiento a eventos de riesgo")
           )
    )
  )
  ,
  fluidRow(
    column(12,
           selectizeInput("reporte_id_caso", label = "ID del Caso", choices = NULL),
           align = 'center'
    )
  ),
  fluidRow(
    column(1),
    column(
      10, div(withLoader(
        dataTableOutput('tabla_resumen_reporteria'), type = 'image', loader = 'loader.gif'
      ), style = "font-size:85%")
    ),
    column(1)
  ),
  fluidRow(
    column(12,
           actionButton("modal_ero_reporteria", "Visualizar Resumen"),
           align = 'center'
    )
  )
)
