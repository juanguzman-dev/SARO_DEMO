###############################################
#
# UI para estructura de procesos
#
###############################################

AdminTab <- tabPanel(
  "Estructura de Procesos", value = "AdminUI",
  div(
    class = "container", style = "padding:20px; text-align: center;",
    h3("Gestión de Macroprocesos, Procesos y Subprocesos", style = "font-weight:600;"),
    hr(),
    p(
      "En este módulo se administra la estructura de procesos del aplicativo. 
      Aquí se pueden crear, editar o eliminar macroprocesos, procesos y subprocesos.",
      style = "font-size:16px; padding:5px"
    ),
    uiOutput("admin_subtabs")
  )
)