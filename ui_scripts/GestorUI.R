###############################################
#
# UI for indicator definitions tab
#
###############################################



GestorTab <- tabPanel(
  "Gestión de Riesgo Operativo",textOutput('persona3'),
  div(
    class = "container", style = "padding:20px; text-align: center;",
    h3(textOutput('persona3')),
    hr(),
    p("Este modulo permite la gestión de los casos creados en la gestión de riesgos opeartivos. 
      Particularmente, el usuario estará en la capacidad de revisar los eventos que estén pendientes por aprobación o creados por el mismo. 
      Además, este módulo tiene la lógica detrás que permite la aprobación escalada por los líderes del proceso y el Coordinador de Riesgos.",
      style = "font-size:16px; padding:5px"
    ),
    #textOutput('usuario_microsoft'),
    uiOutput("gestor_subtabs")
  )
)
