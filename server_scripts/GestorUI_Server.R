source(file.path("ui_scripts/Gestor_modulos_individuales.R"), local = TRUE)$value

# Renderizar UI Dinamicamente ---------------------------------------------

output$gestor_subtabs <- renderUI({
  req(persona())
  
  available_tabs <- data.frame(
    Titulo = c("Gestionar Casos", "Contabilidad", "Reporteria"),
    ID     = c("gestionar_casos", "contabilidad_gestor", "reporteria_tab")
  )
  
  nav_panels <- lapply(1:nrow(available_tabs), function(i) {
    nav_panel(
      title = available_tabs$Titulo[i],
      value = available_tabs$ID[i],
      uiOutput(paste0("ui_", available_tabs$ID[i]))
    )
  })
  
  navset_tab(
    id = 'tabsetgestor',
    !!!nav_panels
  )
})

output$ui_casos_aprobacion = renderUI({
  div(
    id = "Tabla.gestor", class = "table", style = "padding:5px",
    h3("Tabla de Casos Disponibles:"),
    width = 12, align = "center",
    br(),
    tabsetPanel(
      tabPanel(
        "Riesgo",
        br(),
        fluidRow(
          align = "center",
          withLoader(reactableOutput("tabla_gestor_casos_riesgo"),type = 'image',loader = 'loader.gif')
        )
      ),
      tabPanel(
        "Controles",
        br(),
        fluidRow(
          align = "center",
          withLoader(reactableOutput("tabla_gestor_casos_controles"),type = 'image',loader = 'loader.gif')
        )
      ),
      tabPanel(
        "Eventos de Riesgo Operativo",
        br(),
        uiOutput("director_eros"),
      )
    ),
    br(),
    uiOutput("botones_para_jefes")
  )
})

output$ui_gestionar_casos <- renderUI({
  ui_gestionar_casos
})

output$ui_seguimiento_gestor <- renderUI({
  ui_seguimiento_gestor
})

output$ui_contabilidad_gestor <- renderUI({
  ui_contabilidad_gestor
})

output$ui_plan_de_accion_tab <- renderUI({
  ui_plan_de_accion_tab
})

output$ui_reporteria_tab <- renderUI({
  ui_reporteria_tab
})