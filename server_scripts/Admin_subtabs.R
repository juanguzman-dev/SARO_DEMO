# Renderizar UI Dinamicamente ---------------------------------------------

output$admin_subtabs <- renderUI({
  req(persona())
  
  # Solo el usuario admin demo puede entrar al módulo Administrador
  req(isTRUE(es_admin_demo()))
  
  available_tabs <- data.frame(
    Titulo = c("Organigrama"),
    ID     = c("organigrama_admin")
  )
  
  nav_panels <- lapply(1:nrow(available_tabs), function(i) {
    nav_panel(
      title = available_tabs$Titulo[i],
      value = available_tabs$ID[i],
      uiOutput(paste0("ui_", available_tabs$ID[i]))
    )
  })
  
  do.call(navset_tab, c(list(id = 'tabsetgestor'), nav_panels))
})

output$ui_delegar_admin <- renderUI({
  ui_delegar_admin
})

output$ui_remover_admin <- renderUI({
  ui_remover_admin
})

output$ui_credenciales_admin <- renderUI({
  ui_credenciales_admin
})

output$ui_organigrama_admin <- renderUI({
  ui_organigrama_admin
})

output$ui_Logs_uso <- renderUI({
  ui_Logs_uso
})


# UIs del Módulo----------------------------------------------------------------------


## Delegar Administrador ---------------------------------------------------

ui_delegar_admin <- div(
  br(),
  box(width = 7, align = 'center', style = "margin: 0; padding: 0; border: none;",
      fluidRow(
        h3("Seleccione la persona a delegar")
      ),
      fluidRow(
        uiOutput("admin_a_delegar")
      ),
      br(),
      actionButton("admin_upload", "Confirmar", style = "color: white; background-color: #A21824; border-color: #A21824;")
  ),
  box(
    width = 5, align = 'center', style = "margin: 0; padding: 0; border: none;",
    fluidRow(
      h3("Coordinadores actuales")
    ),
    fluidRow(
      uiOutput('directores_actuales')
    ),
    fluidRow(
      h3("Numero de coordinadores actuales")
    ),
    fluidRow(
      uiOutput("numero_directores_actuales")
    )
  )
)


## Remover Administradores -----------------------------------------------

ui_remover_admin <- div(
  br(),
  box(width = 7, align = 'center', style = "margin: 0; padding: 0; border: none;",
      fluidRow(
        h3("Seleccione director a remover")
      ),
      fluidRow(
        uiOutput("admin_a_remover")
      ),
      br(),
      actionButton("admin_upload_remover", "Confirmar", style = "color: white; background-color: #A21824; border-color: #A21824;")
  ),
  box(
    width = 5, align = 'center', style = "margin: 0; padding: 0; border: none;",
    fluidRow(
      h3("Coordinadores actuales")
    ),
    fluidRow(
      textOutput('directores_actuales_remover')
    ),
    fluidRow(
      h3("Numero de coordinadores actuales")
    ),
    fluidRow(
      textOutput("numero_directores_actuales_remover")
    )
  )
)


## Credenciales Administrador ----------------------------------------------

ui_credenciales_admin <- div(
  br(),
  box(
    width = 6, align = 'center', style = "margin: 0; padding: 0; border: none;",
    fluidRow(
      h3('Agregar Usuario'), align = 'center'
    ),
    fluidRow(
      column(4, textInput('nombre_credencial', label = 'Nombre')),
      column(4, textInput('correo_credencial', label = 'Correo')),
      column(4, textInput('cedula_credencial', label = 'Cedula'))
    ),
    fluidRow(
      column(4, selectInput("documento_tipo", label = 'Tipo de documento', choices = c('CC', 'TI', ''), selected = '')),
      column(4),
      column(4, textInput('cargo_agregar_cred', label = 'Cargo'))
    ),
    fluidRow(
      column(1),
      column(5, selectInput("agregar_lider", label = 'Rol Lider', choices = c('Sí', 'No', ''), selected = '')),
      column(5, selectInput("agregar_equipo_saro", label = 'Rol Equipo Saro', choices = c('Sí', 'No', ''), selected = '')),
      column(1)
    ),
    br(),
    br(),
    fluidRow(
      column(4),
      column(
        4, actionButton(inputId = 'enviar_credenciales',
                        label = 'Subir Credencial',
                        width = '100%',
                        icon = icon("circle-user"),
                        style = "color: white; background-color: #A21824; border-color: #A21824;"),
        align = 'center'
      )
    )
  ),
  box(
    width = 6, align = 'center', style = "margin: 0; padding: 0; border: none;",
    fluidRow(
      h3('Eliminar Usuario')
    ),
    fluidRow(
      column(3),
      column(6, uiOutput('eliminar_usuario_select')),
      column(3)
    ),
    br(),
    br(),
    fluidRow(
      column(4),
      column(
        4, actionButton(inputId = 'eliminar_usuario',
                        label = 'Eliminar Credencial',
                        width = '100%',
                        icon = icon("circle-user"),
                        style = "color: white; background-color: #A21824; border-color: #A21824;"),
        align = 'center'
      )
    )
  ),
  br(),
  box(
    width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
    fluidRow(
      h3('Asignar o Remover Perfil Líder o SARO'), align = 'center'
    ),
    br(),
    fluidRow(
      column(
        12,
        h4('Cambiar Perfil de Usuario'),
        uiOutput('usuario_cambio_perfil'),
        br(),
        uiOutput('estado_usuario_actual'),
        br(),
        h5('Perfil Líder'),
        checkboxInput('es_lider', 'Es Líder', value = FALSE),
        br(),
        h5('Perfil Analista SARO'),
        checkboxInput('es_saro', 'Es Analista SARO', value = FALSE),
        br(),
        actionButton('aplicar_cambio_perfil', 'Aplicar Cambios',
                     style = "color: white; background-color: #A21824; border-color: #A21824;")
      )
    )
  )
)


## Organigrama -------------------------------------------------------------

ui_organigrama_admin <- div(
  br(),
  fluidRow(
    p("Esta pestaña te permite crear o eliminar un Macroproceso, proceso o subproceso"), align = 'center'
  ),
  navlistPanel(
    widths = c(3, 9),
    tabPanel(
      "Creación", value = "creacion_macro_admin",
      box(
        width = 12, align = 'center',
        fluidRow(h3('Creación'), align = 'center'),
        fluidRow(
          column(12, selectInput("crear_organigrama", "Seleccione tipo de creación",
                                 choices = c("Macroproceso", "Proceso", "Subproceso"),
                                 selected = "Macroproceso"), align = 'center')
        ),
        box(id = "crear_macroproceso",
            width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(column(12, HTML("
              <p style='text-align: justify;'>
                <strong>NOTA</strong>: Para la creación de un nuevo macroproceso por favor tenga en cuenta las siguientes consideraciones:<br>
                El ID del macroproceso tiene que seguir la estructura 'M#', siendo M la sigla de macroproceso y # el número,
                seguido de esto colocar el nombre de este macroproceso.<br>
                El ID de proceso tiene que seguir la estructura 'P#', siendo P la sigla de proceso y # el número,
                seguido de esto colocar el nombre de este macroproceso.<br>
                el ID del subproceso tiene que seguir la estructura '01, 02, ...', en forma de secuencia,
                seguido de esto colocar el nombre de este subproceso.<br><br>
                <strong>IMPORTANTE:</strong> El número del macroproceso tiene que ser diferente a los ya incluidos.<br>
                Es altamente recomendable cerrar o refrescar la herramienta antes de continuar.
              </p>
            "))),
            fluidRow(column(12, h3("Macroprocesos ya incluidos"))),
            fluidRow(column(12, textOutput("macroprocesos_incluidos"))),
            fluidRow(
              column(6, textInput("nombre_id_macroproceso_crear", label = "ID Macroproceso"), align = 'center'),
              column(6, textInput("nombre_macroproceso_crear", label = "Nombre Macroproceso"), align = 'center')
            ),
            fluidRow(
              column(6, textInput("id_proceso_crear", label = "ID Proceso"), align = 'center'),
              column(6, textInput("nombre_subproceso_crear", label = "Nombre Subproceso"), align = 'center')
            ),
            fluidRow(
              column(6, textInput("id_subproceso_crear", label = "ID Subproceso"), align = 'center'),
              column(6, textInput("nombre_proceso_crear", label = "Nombre Proceso"), align = 'center')
            )
        ),
        box(id = "crear_proceso",
            width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(column(12, HTML("
              <p style='text-align: justify;'>
                <strong>NOTA</strong>: Para la creación de un nuevo proceso por favor tenga en cuenta las siguientes consideraciones:<br>
                Se tiene que escoger un subproceso inicial para continuar, para esto se tendra un selector,
                el ID del proceso tiene que seguir la estructura 'P#', siendo P la sigla de proceso y # el número,
                seguido de esto colocar el nombre de este Proceso.<br>
                el ID del subproceso tiene que seguir la estructura '01, 02, ...', en forma de secuencia,
                <strong>IMPORTANTE:</strong> El proceso nuevo no puede exitir dentro de los procesos ya existentes para el macroproceso escogido.<br>
                Es altamente recomendable cerrar o refrescar la herramienta antes de continuar.
              </p>
            "))),
            fluidRow(column(12, selectInput("seleccion_macro_crear_proceso", label = "Seleccione el Macroproceso", choices = NULL), align = 'center')),
            fluidRow(column(12, h3("Procesos ya incluidos"))),
            fluidRow(column(12, textOutput("procesos_incluidos"))),
            fluidRow(
              column(6, textInput("nombre_id_proceso_crear_pro", label = "ID Proceso"), align = 'center'),
              column(6, textInput("nombre_proceso_crear_pro", label = "Nombre Proceso"), align = 'center')
            ),
            fluidRow(
              column(6, textInput("nombre_id_subproceso_crear_pro", label = "ID Subproceso"), align = 'center'),
              column(6, textInput("nombre_subproceso_crear_pro", label = "Nombre Subproceso"), align = 'center')
            )
        ),
        box(id = "crear_subproceso",
            width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(column(12, HTML("
              <p style='text-align: justify;'>
                <strong>NOTA</strong>: Para la creación de un nuevo subproceso por favor tenga en cuenta las siguientes consideraciones:<br>
                Se tiene que escoger un macroproceso y proceso inicial para continuar, para esto se tendra un selector,
                el ID del subproceso tiene que seguir la estructura '01, 02, ...', en forma de secuencia,
                seguido de esto colocar el nombre de este subproceso.<br><br>
                <strong>IMPORTANTE:</strong> El subproceso nuevo no puede exitir dentro de los subprocesos ya existentes para el macroproceso y proceso escogido.<br>
                Es altamente recomendable cerrar o refrescar la herramienta antes de continuar.
              </p>
            "))),
            fluidRow(
              column(6, selectInput("seleccion_macro_crear_subproceso", label = "Seleccione el Macroproceso", choices = NULL), align = 'center'),
              column(6, selectInput("seleccion_pro_crear_subproceso", label = "Seleccione el Proceso", choices = NULL), align = 'center')
            ),
            fluidRow(column(12, h3("Subprocesos ya incluidos"))),
            fluidRow(column(12, textOutput("subprocesos_incluidos"))),
            fluidRow(
              column(6, textInput("nombre_id_subproceso_crear_subpro", label = "ID Subproceso"), align = 'center'),
              column(6, textInput("nombre_subproceso_crear_subpro", label = "Nombre Subproceso"), align = 'center')
            )
        ),
        br(),
        br(),
        fluidRow(column(12, uiOutput("tipo_organigrama")))
      )
    ),
    tabPanel(
      "Modificación", value = "modificacion_macro_admin",
      box(
        width = 12, align = 'center',
        fluidRow(h3('Modificación y Eliminación'), align = 'center'),
        fluidRow(
          column(12, selectInput("tipo_modificacion", "Seleccione tipo de modificación",
                                 choices = c("Editar"),
                                 selected = ""), align = 'center')
        ),
        box(id = "editar_organigrama",
            width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(
              column(4, selectInput("macro_editar", "Macroproceso", choices = NULL), align = 'center'),
              column(4, selectInput("proceso_editar", "Proceso", choices = NULL), align = 'center'),
              column(4, selectInput("subproceso_editar", "Subproceso", choices = NULL), align = 'center')
            ),
            br(),
            fluidRow(
              column(12, checkboxInput("habilitar_edicion_organigrama", "Habilitar Edición", value = FALSE), align = 'center')
            ),
            br(),
            conditionalPanel(
              condition = "!input.habilitar_edicion_organigrama",
              fluidRow(column(12, h4("Información del elemento seleccionado:"))),
              fluidRow(
                column(6,
                       h5("ID:"),
                       div(textOutput("id_elemento_readonly"), style = "font-family: inherit; font-size: 14px; padding: 8px; border: 1px solid #ccc; border-radius: 4px; background-color: #f9f9f9; min-height: 34px; display: flex; align-items: center;"),
                       align = 'center'),
                column(6,
                       h5("Nombre:"),
                       div(textOutput("nombre_elemento_readonly"), style = "font-family: inherit; font-size: 14px; padding: 8px; border: 1px solid #ccc; border-radius: 4px; background-color: #f9f9f9; min-height: 34px; display: flex; align-items: center;"),
                       align = 'center')
              )
            ),
            conditionalPanel(
              condition = "input.habilitar_edicion_organigrama",
              fluidRow(column(12, h4("Editar elemento:"))),
              fluidRow(
                column(6, textInput("edit_id_elemento", label = "ID"), align = 'center'),
                column(6, textInput("edit_nombre_elemento", label = "Nombre"), align = 'center')
              ),
              br(),
              fluidRow(
                column(12, actionButton("confirmar_edicion", "Actualizar",
                                        style = "color: white; background-color: #A21824; border-color: #A21824;"), align = 'center')
              )
            )
        ),
        box(id = "eliminar_organigrama",
            width = 12, align = 'center', style = "margin: 0; padding: 0; border: none;",
            br(),
            fluidRow(
              column(12, selectInput("nivel_eliminar", "Seleccione nivel a eliminar",
                                     choices = c("", "Macroproceso", "Proceso", "Subproceso"),
                                     selected = ""), align = 'center')
            ),
            fluidRow(
              column(4, selectInput("macro_eliminar", "Macroproceso", choices = NULL), align = 'center'),
              column(4, selectInput("proceso_eliminar", "Proceso", choices = NULL), align = 'center'),
              column(4, selectInput("subproceso_eliminar", "Subproceso", choices = NULL), align = 'center')
            ),
            fluidRow(column(12, h4("Información del elemento seleccionado:"))),
            fluidRow(column(12, uiOutput("info_elemento_eliminar"))),
            br(),
            fluidRow(
              column(12, actionButton("eliminar_elemento", "Eliminar",
                                      style = "color: white; background-color: #dc3545; border-color: #dc3545;"), align = 'center')
            )
        )
      )
    )
  )
)


## Logs --------------------------------------------------------------------

ui_Logs_uso <- div(
  br(),
  box(
    width = 12, align = "center",
    style = "margin: 0; padding: 0; border: none;",
    fluidRow(h3("Tabla con la información de los Logs de Auditoría")),
    fluidRow(
      column(12, textOutput("rango_trimestre_logs")),
      br(),
      column(12, actionButton("btn_actualizar", "Actualizar")),
      br(),
      column(12, withLoader(DTOutput("tabla_logs"), type = "html", loader = "loader6")),
      br(),
      column(
        12, align = "center",
        pickerInput(
          inputId  = "trimestre_descarga",
          label    = "Trimestre a descargar:",
          choices  = generar_trimestres_choices(),
          selected = "2025-4"
        ),
        br(),
        downloadButton("btn_descargar_logs", "Descargar en Excel")
      )
    )
  )
)