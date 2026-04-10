
# Limpieza de área de trabajo ---------------------------------------------

rm(list = ls())

# Librerías ---------------------------------------------------------------

library(readxl)
library(rio)
library(odbc)
library(DBI)
library(tidyr)
library(stringr)
library(dplyr)
library(AzureStor)
library(lubridate)
library(readr)
#library(timetk)

options(scipen = 999)

# Verro -------------------------------------------------------------------


bl_endp_key <- storage_endpoint("https://pronuscontrolprdstgeacct.blob.core.windows.net",
                                sas="?sv=2022-11-02&ss=bfqt&srt=sco&sp=rwdlacupiytfx&se=2028-01-01T02:05:50Z&st=2025-01-01T18:05:50Z&spr=https&sig=jRF6%2BnKDlRrtERToLLiJRzYgLjIt0MT%2BM87G1Y8mZlg%3D")
cont <- storage_container(bl_endp_key, "rcp")

fname <- paste0(tempfile(),'.rds')
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases.rds",fname,overwrite=T)
bases = readRDS(fname)
list2env(bases,envir = .GlobalEnv)

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases_IPI.rds",fname,overwrite=T)
bases=readRDS(fname)
list2env(bases,envir = .GlobalEnv)

fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/Data_RCP/bases_IPISFC.rds",fname,overwrite=T)
bases=readRDS(fname)
list2env(bases,envir = .GlobalEnv)

# Ejemplo '2025-mes anterior-01' 
#FECHA_CORTE_VERRO = floor_date(Sys.Date() %m-% months(1), unit = "month")   # Se automatizo

# hoy <- as.Date(format(Sys.Date(), "%Y-%m-01")) - 1

hoy <- Sys.Date()
# hoy = as.Date("2025-11-30")
# hoy = as.Date("2025-11-30")
primer_dia_mes_actual <- as.Date(format(hoy, "%Y-%m-01"))

Fecha_corte = primer_dia_mes_actual - days(1)

fecha_corte = Fecha_corte

mes_abb <- toupper(gsub("\\.", "", format(Fecha_corte, "%b")))
anio    <- format(Fecha_corte, "%Y")       
mes_anio <- paste0(mes_abb, anio)              
NOMBRE_ARCHIVO_VERRO <- paste0(
  "Coltefinanciera/SARO/Mayores/",
  "LIBRO MAYOR ENERO 2020-",
  mes_anio,
  ".xlsx"
)


NOMBRE_ARCHIVO_VERRO


# 1. Lectura de los balances ----------------------------------------------



archivo_termporal = paste0(tempfile(),'xlsx')
storage_download(cont, NOMBRE_ARCHIVO_VERRO, archivo_termporal,overwrite=T)
nombre_paginas = excel_sheets(archivo_termporal)



lista_mayores = list()

for (pagina in nombre_paginas) {
  
  mayor_corte = read_excel(archivo_termporal,
                           skip = 3,
                           range = 'A4:G5000',sheet = pagina,
                           col_types = c("text", "text", "numeric", "numeric",
                                         "numeric", "numeric", "numeric"))
  
  corte_archivo = read_excel(archivo_termporal,range = 'C3:C3',
                             col_names = F,sheet = pagina) %>%
    unlist() %>%
    str_extract( "\\d{4}-\\d{2}-\\d{2}$") %>%
    as.Date()
  
  lista_mayores[[pagina]] = mayor_corte %>%
    filter(!is.na(Cuenta)) %>%
    mutate(fecha_corte = corte_archivo)
  
  if (is.na(corte_archivo)) {
    warning(paste0('El archivo',archivo,'No contiene la fecha de cote'))
  }
  
}

df_mayores = bind_rows(lista_mayores)

df_mayores_arreglado = df_mayores %>% 
  group_by(Cuenta,Descripción) %>% 
  arrange(fecha_corte) %>% 
  mutate(ingresos_operaciones = grepl('^4',Cuenta) | grepl('^5',Cuenta),
         valor_mensual = case_when(
           !ingresos_operaciones ~ NA,
           month(fecha_corte) == 1 ~ `Nuevo Saldo`,
           T ~ `Nuevo Saldo` - lag(`Nuevo Saldo`)
         ))
df_mayores <- df_mayores %>%
  mutate(`Nuevo Saldo` = parse_number(as.character(`Nuevo Saldo`)))


# 3. VerRo ----------------------------------------------------------------
fecha_corte_calculo = Fecha_corte

fn_promedio_3_years = function(df_mayores_arreglado,fecha_corte_calculo,cuentas,ingreso = T){
  

  
  promedio_3_years_inicial = df_mayores_arreglado %>% 
    filter(Cuenta %in% cuentas,
           fecha_corte <= fecha_corte_calculo & 
             fecha_corte >= fecha_corte_calculo %m-% years(3)) %>% 
    group_by(Cuenta) %>% 
    filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo))))
  
  
  fechas_necesarias_corte = data.frame(
    years = rep(seq(year(fecha_corte_calculo)-3,year(fecha_corte_calculo)),2)[-8] %>% sort(),
    months = c(rep(c(month(fecha_corte_calculo),12),3),month(fecha_corte_calculo))
  ) %>% 
    mutate(fecha = ceiling_date(make_date(years,months,1),
                                'month') - days(1)) %>% 
    select(fecha)
  
  if (month(fecha_corte_calculo) == 12) {
    promedio_3_years_intermedio = promedio_3_years_inicial %>% 
      tidyr::complete(fecha_corte = unique(fechas_necesarias_corte$fecha)) %>% 
      mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
      arrange(desc(fecha_corte)) %>% 
      mutate(valor_anual = lead(`Nuevo Saldo`) - 
               lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
      filter(row_number() %in% c(1,2,3))
    
    promedio_3_years = promedio_3_years_intermedio %>%
      reframe(promedio_anual = -mean(`Nuevo Saldo`,na.rm = T))
    
    suma_promedios = sum(promedio_3_years$promedio_anual)
    
    
  } else {
    promedio_3_years_intermedio = promedio_3_years_inicial %>% 
      tidyr::complete(fecha_corte = unique(fechas_necesarias_corte$fecha)) %>% 
      mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
      arrange(desc(fecha_corte)) %>% 
      mutate(valor_anual = lead(`Nuevo Saldo`) - 
               lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
      filter(row_number() %in% c(1,3,5)) %>% 
      select(Cuenta, fecha_corte, valor_anual)
    
    promedio_3_years = promedio_3_years_intermedio %>% 
      reframe(promedio_anual = -mean(valor_anual,na.rm = T)) 
    
    suma_promedios = sum(promedio_3_years$promedio_anual)
  }

  
  
  
  return(
    list(
      informacion_entrada = promedio_3_years_inicial,
      informacion_intermedia = promedio_3_years_intermedio,
      valor_x_cuenta = promedio_3_years,
      promedio = ifelse(ingreso,suma_promedios,-suma_promedios)
    )
  )
}
  
# fn_promedio_3_years = function(df_mayores_arreglado,fecha_corte_calculo,cuentas,ingreso = T){
#   
#   
#   
#   
#   promedio_3_years_inicial = df_mayores_arreglado %>%
#     
#     filter(Cuenta %in% cuentas,
#            
#            fecha_corte <= fecha_corte_calculo &
#              
#              fecha_corte >= fecha_corte_calculo %m-% years(3)) %>%
#     
#     group_by(Cuenta) %>%
#     
#     filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo))))
#   
#   
#   fechas_necesarias_corte = data.frame(
#     
#     years = rep(seq(year(fecha_corte_calculo)-3,year(fecha_corte_calculo)),2)[-8] %>% sort(),
#     
#     months = c(rep(c(month(fecha_corte_calculo),12),3),month(fecha_corte_calculo))
#     
#   ) %>%
#     
#     mutate(fecha = ceiling_date(make_date(years,months,1),
#                                 
#                                 'month') - days(1)) %>%
#     
#     select(fecha)
#   
#   if (month(fecha_corte_calculo) == 12) {
#     
#     promedio_3_years_intermedio = promedio_3_years_inicial %>%
#       
#       tidyr::complete(fecha_corte = unique(fechas_necesarias_corte$fecha)) %>%
#       
#       mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>%
#       
#       arrange(desc(fecha_corte)) %>%
#       
#       mutate(valor_anual = lead(`Nuevo Saldo`) -
#                
#                lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>%
#       
#       filter(row_number() %in% c(1,2,3)) %>%
#       
#       reframe(promedio_anual = -mean(`Nuevo Saldo`,na.rm = T)) %>%
#       select(Cuenta, fecha_corte, valor_anual)
#     
#     
#     promedio_3_years = promedio_3_years_intermedio %>%
#       
#       reframe(promedio_anual = -mean(`Nuevo Saldo`,na.rm = T))
#     
#     suma_promedios = sum(promedio_3_years$promedio_anual)
#     
#   } else {
#     
#     promedio_3_years_intermedio = promedio_3_years_inicial %>%
#       
#       tidyr::complete(fecha_corte = unique(fechas_necesarias_corte$fecha)) %>%
#       
#       mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>%
#       
#       arrange(desc(fecha_corte)) %>%
#       
#       mutate(valor_anual = lead(`Nuevo Saldo`) -
#                
#                lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>%
#       
#       filter(row_number() %in% c(1,3,5)) %>%
#       
#       select(Cuenta, fecha_corte, valor_anual)
#     
#     promedio_3_years = promedio_3_years_intermedio %>%
#       
#       reframe(promedio_anual = -mean(valor_anual,na.rm = T))
#     
#     suma_promedios = sum(promedio_3_years$promedio_anual)
#     
#   }
  
## 1.1. CILD -----------------------------------------------------------------
# COMPONENTE DE INTERESES OPERACIONES DE LEASIN Y DIVIDENDOS

### 1.1.1 Ingresos netos -----------------------------------------------------

#### 1.1.1.1 Ingresos por intereses y operaciones de leasing -----------------
  
cuentas_ingresos_x_intereses_leasing = c(
  "410202", "410204", "410206", "410208", "410210", "410212", "410214", "410216", "410218", "410220",
  "410222", "410224", "410228", "410230", "410232", "410234", "410236", "410238", "410240", "410242",
  "410244", "410246", "410248", "410250", "410295", "410515", "410905", "411005", "411010", "411015",
  "412700", "413005", "413010", "413095", "414505", "414510", "414515", "414595", "418050", "419605",
  "419610", "419615", "419620", "419625", "419630", "419635", "419640"
)
  
ingresos_x_intereses_leasing = fn_promedio_3_years(df_mayores_arreglado,
                                                   fecha_corte_calculo,
                                                   cuentas_ingresos_x_intereses_leasing)
  
#### 1.1.1.2 Gastos por intereses y operaciones de leasing -------------------
  
cuentas_gastos_x_intereses_leasing = c(
  "510205", "510210", "510215", "510220", "510225", "510230", "510235", "510240", "510295", "510305",
  "510310", "510315", "510320", "510325", "510330", "510335", "510340", "510345", "510350", "510395",
  "510505", "510510", "511005", "511010", "511015", "511020", "511025", "511030", "511035", "511095",
  "512605", "512610", "512705", "513115", "519075"
)
  
gastos_x_intereses_leasing = fn_promedio_3_years(df_mayores_arreglado,
                                                 fecha_corte_calculo,
                                                 cuentas_gastos_x_intereses_leasing,
                                                 ingreso = F)
  
  ### 1.1.2 Activos que devengan intereses -------------------------------------
  
cuentas_activos_intereses = c(
  "1110", "1115", "1404", "1408", "1410", "1412", "1414", "1416", "1418", "160510",
  "160520", "160522", "160530", "160540", "160542", "160810", "160820", "160822", "160830", "160840",
  "160842", "161305", "161310", "161330", "161335", "161355", "163605", "163705", "163710", "163805",
  "163905", "163910", "181605", "181610", "181615", "181620", "181625", "181630", "181635", "181640",
  "181695", "181696"
)
  
promedio_activos_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_activos_intereses,
         fecha_corte <= fecha_corte_calculo & fecha_corte > fecha_corte_calculo %m-% years(3))

fechas_necesarias_corte = data.frame(
  years = rep(seq(year(fecha_corte_calculo)-3,year(fecha_corte_calculo)),2)[-8] %>% sort(),
  months = c(rep(c(month(fecha_corte_calculo),12),3),month(fecha_corte_calculo))
) %>% 
  mutate(fecha = ceiling_date(make_date(years,months,1),
                              'month') - days(1)) %>% 
  select(fecha)
  
promedio_activos_3_years = promedio_activos_3_years %>% 
  group_by(Cuenta) %>% 
  tidyr::complete(fecha_corte = ceiling_date(seq(from = floor_date(min(fechas_necesarias_corte$fecha),unit = 'month'),to = floor_date(max(fechas_necesarias_corte$fecha),unit = 'month'),by = 'month'),unit =  'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(year = case_when(row_number() %in% c(1:12) ~ '1',
                          row_number() %in% c(13:24) ~ '2',
                          row_number() %in% c(25:36) ~ '3')) %>% 
  group_by(Cuenta,year) %>% 
  reframe(valor_anual = sum(`Nuevo Saldo`) / 12) %>% 
  group_by(Cuenta) %>% 
  filter(!is.na(year)) %>% 
  reframe(valor_anual = mean(valor_anual))

activos_x_intereses = sum(promedio_activos_3_years$valor_anual)
  
  
### 1.1.3 Ingresos por dividendos --------------------------------------------
  
cuentas_ingresos_x_dividendos = c(
  "411415", "414005", "414010", "415005", "415010", "415015", "415020", "415500", "415800"
)

ingresos_x_dividendos = fn_promedio_3_years(df_mayores_arreglado,
                                            fecha_corte_calculo,
                                            cuentas_ingresos_x_dividendos)

CILD = min(abs(ingresos_x_intereses_leasing$promedio - gastos_x_intereses_leasing$promedio),
           activos_x_intereses*0.0225) +
  ingresos_x_dividendos$promedio
  
  ## 1.2. CS -------------------------------------------------------------------
  # COMPONENTE DE SERVICIOS
  
  ### 1.2.1 Otros ingresos de operación ----------------------------------------
  
cuentas_ingresos_operacion = c(
  "419105", "419110", "419205", "419210", "419215", "419220", "419225", "419230", "419235",
  "419295"
)

ingresos_operacion = fn_promedio_3_years(df_mayores_arreglado,
                                         fecha_corte_calculo,
                                         cuentas_ingresos_operacion)
  
  ### 1.2.2 Otros gastos de operación ------------------------------------------
  
cuentas_gastos_operacion = c(
  "513305", "513310", "513315", "513320", "513325", "513330", "513335", "513340", "513345", "513395",
  "517205", "517210", "517215", "517220", "517225", "517230", "517235", "517240", "517245", "517250",
  "517255", "517295", "510297", "510397", "510497", "510597", "511397", "511497", "511597", "511697",
  "511797", "511897", "512097", "512197", "512297", "512497", "512597", "512697", "512797", "513097",
  "513197", "514097", "514597", "514997", "515097", "515197", "515297", "515397", "515497", "515597",
  "515697", "515797", "516097", "516397", "516597", "516997", "517497", "519097", "570597"
)

gastos_operacion = fn_promedio_3_years(df_mayores_arreglado,
                                       fecha_corte_calculo,
                                       cuentas_gastos_operacion,
                                       ingreso = F)
  
  ### 1.2.3 Ingresoso por honorarios y comisiones ------------------------------
  
cuentas_ingresos_x_honorarios = c(
  "411325", "411330", "411335", "411340", "411345", "411350", "411375", "411382", "411385", "411387",
  "411395", "411502", "411504", "411506", "411508", "411510", "411512", "411514", "411516", "411518",
  "411520", "411522", "411524", "411526", "411528", "411530", "411532", "411534", "411536", "411538",
  "411540", "411542", "411544", "411546", "411548", "411550", "411552", "411554", "411556", "411558",
  "411560", "411561", "411562", "411563", "411564", "411565", "411566", "411567", "411568", "411569",
  "411570", "411571", "411572", "411573", "411574", "411575", "411576", "411577", "411578", "411579",
  "411580", "411595", "411700", "419505", "419510", "419595"
)

ingresos_x_honorarios = fn_promedio_3_years(df_mayores_arreglado,
                                            fecha_corte_calculo,
                                            cuentas_ingresos_x_honorarios)
  
  ### 1.2.4 Gastos por honorarios y comisiones ---------------------------------
  
cuentas_gastos_x_honorarios = c(
  "511305", "511310", "511315", "511320", "511325", "511330", "511335", "511340", "511345", "511395",
  "511503", "511506", "511509", "511512", "511515", "511518", "511521", "511524", "511527", "511530",
  "511533", "511536", "511539", "511542", "511545", "511548", "511551", "511554", "511557", "511560",
  "511563", "511566", "511569", "511595"
)
  
gastos_x_honorarios = fn_promedio_3_years(df_mayores_arreglado,
                                          fecha_corte_calculo,
                                          cuentas_gastos_x_honorarios,
                                          ingreso = F)
  
CS = max(ingresos_operacion$promedio,gastos_operacion$promedio) + 
  max(ingresos_x_honorarios$promedio,gastos_x_honorarios$promedio)
  
  ## 1.3. CF -------------------------------------------------------------
  # COMPONENTE FINANCIERO
  
  ### 1.3.1 Beneficio neto portafolio de inversiones a valor razonable ---------
  
cuentas_ingresos_porta_vr = c(
  "410705", "410805", "411205", "411210", "412505", "412510", "412520", "412805", "412810", "412815",
  "412820", "412895", "412905", "412907", "412910", "412912", "412915", "412917", "412920", "412922",
  "412925", "412927", "412930", "412932", "412935", "412937", "412940", "412942", "412945", "412947",
  "412950", "412952", "412955", "412957", "412960", "413505", "413510", "413515", "413520", "413525",
  "413530", "413535", "413540", "413905", "413907", "413910", "413912", "413915", "413917", "413920",
  "413922", "413925", "413927", "413930", "413932", "413935", "413937", "413940", "413942", "413945",
  "413947", "413950", "413952", "413955", "413957", "413960"
)
  
ingresos_porta_vr = fn_promedio_3_years(df_mayores_arreglado,
                                        fecha_corte_calculo,
                                        cuentas_ingresos_porta_vr)
  
cuentas_gastos_porta_vr = c(
  "510605", "510805", "511205", "511210", "512505", "512510", "512520", "512805", "512810", "512815",
  "512820", "512895", "512905", "512907", "512910", "512912", "512915", "512917", "512920", "512922",
  "512925", "512927", "512930", "512932", "512935", "512937", "512940", "512942", "512945", "512947",
  # "512950", "512952", "512955", "512957", "512960",
  # "513505", "513510", "513515", "513520", "513525",
  # "513530", "513535", "513540",
  "513905", "513907", "513910", "513912", "513915", "513917", "513920",
  "513922", "513925", "513927", "513930", "513932", "513935", "513937", "513940", "513942", "513945",
  "513947", "513950", "513952", "513955", "513957", "513960"
)
  
gastos_porta_vr = fn_promedio_3_years(df_mayores_arreglado,
                                      fecha_corte_calculo,
                                      cuentas_gastos_porta_vr,
                                      ingreso = F)
  
  ### 1.3.2 Beneficio neto portafolio de inversiones a costo amortizado --------
  
cuentas_ingresos_porta_ca = c(
  "410305", "410310", "410315", "410320", "410325", "410330", "410335", "410340",
  "410345", "410350", "410355", "410360", "410365", "410370", "410375", "410380",
  "410385", "410390", "410395", "410605", "410610", "411105", "411405", "411410",
  "411420", "411495", "412305", "412310", "412315", "412515", "412525", "412530"
)
  
ingresos_porta_ca = fn_promedio_3_years(df_mayores_arreglado,
                                        fecha_corte_calculo,
                                        cuentas_ingresos_porta_ca)
  
cuentas_gastos_porta_ca = c(
  "510405", "510410", "510415", "510420", "510425", "510430", "510435", "510440", "510445", "510450",
  "510460", "510465", "510470", "510475", "510495", "510705", "511905", "511910", "512305", "512310",
  "512315", "512515", "513505", "513510", "513515", "513520", "513525", "513530", "513535", "513540"
)

gastos_porta_ca = fn_promedio_3_years(df_mayores_arreglado,
                                      fecha_corte_calculo,
                                      cuentas_gastos_porta_ca,
                                      ingreso = F)
  
CF = ingresos_porta_vr$promedio - gastos_porta_vr$promedio +
  - ingresos_porta_ca$promedio + gastos_porta_ca$promedio
  
  ## 1.4. IN Consolidado --------------------------------------------------------
  
IN = CILD + CS + CF
  
  # 2. CRO ------------------------------------------------------------
  
CRO = 0.12           # EL CRO Y EL IPI CAMBIA CADA AÑO
  

CIN = IN * CRO

  # 3. IPI ------------------------------------------------------------
  
# IPI = 1.5

source("Bases/VerRo/Cálculo del IPI - Ajuste SFC.R")
# source(file = 'Bases/VerRo/Cálculo del IPI.R')
  
  # 4. Verro ----------------------------------------------------------------
  
Verro = IN * CRO * IPI
  
resultado = data.frame(
  fecha_corte = fecha_corte_calculo,
  `Ingresos por intereses y operaciones de leasing` = ingresos_x_intereses_leasing$promedio,
  `Gastos por intereses y operaciones de leasing` = gastos_x_intereses_leasing$promedio,
  `Activos que devengan intereses` = activos_x_intereses,
  `Ingresos por dividendos` = ingresos_x_dividendos$promedio,
  CILD = CILD,
  `Otros ingresos de operacion` = ingresos_operacion$promedio,
  `Otros gastos de operación` = gastos_operacion$promedio,
  `Ingresos por honorarios y comisiones` = ingresos_x_honorarios$promedio,
  `Gastos por honorarios y comisiones` = gastos_x_honorarios$promedio,
  CS = CS,
  `Ingresos portafolio de inversiones a valor razonable` = ingresos_porta_vr$promedio,
  `Gastos portafolio de inversiones a valor razonable` = gastos_porta_vr$promedio,
  `Ingresos portafolio de inversiones a costo amortizado` = ingresos_porta_ca$promedio,
  `Gastos portafolio de inversiones a costo amortizado` = gastos_porta_ca$promedio,
  `Beneficio portafolio de inversiones a valor razonable` = ingresos_porta_vr$promedio - gastos_porta_vr$promedio,
  `Beneficio portafolio de inversiones a costo amortizado` = ingresos_porta_ca$promedio - gastos_porta_ca$promedio,
  CF = CF,
  IN = IN,
  CRO = CRO,
  CIN = CIN,
  IPI = IPI,
  Verro = Verro
)
  





df_verro = df_verro %>% 
  filter(fecha_corte < Fecha_corte) %>% 
  bind_rows(resultado)

df_verro <- df_verro %>%
  dplyr::mutate(
    IN  = suppressWarnings(as.numeric(IN)),
    CRO = suppressWarnings(as.numeric(CRO)),
    # si CIN no existe o está NA, lo calculamos; si ya tiene valor, lo respetamos
    CIN = dplyr::if_else(
      is.na(CIN),
      IN * CRO,
      suppressWarnings(as.numeric(CIN))
    )
  ) %>%
  dplyr::relocate(CIN, .after = CRO)

# library(dplyr)
# library(writexl)
# 
# df_verro_export <- df_verro %>% 
#   filter(fecha_corte < Fecha_corte) %>% 
#   bind_rows(resultado) %>% 
#   transmute(
#     fecha_corte,
#     IN,
#     CRO,
#     CIN = IN * CRO
#   )
# 
# write_xlsx(
#   df_verro_export,
#   path = "df_verro.xlsx"
# )




# 5. Información para Comparar --------------------------------------------

# install.packages("openxlsx")  # si no lo tienes
library(openxlsx)
library(dplyr)

# ---- Helpers ----
as_plain_df <- function(x) {
  # Convierte grouped_df/tibble a data.frame "plano"
  x %>%
    dplyr::ungroup() %>%
    as.data.frame()
}

write_list_side_by_side <- function(wb, sheet_name, obj_list,
                                    order = c("informacion_entrada",
                                              "informacion_intermedia",
                                              "valor_x_cuenta"),
                                    blank_cols = 2,
                                    start_row = 1,
                                    start_col = 1) {
  addWorksheet(wb, sheet_name)
  
  current_col <- start_col
  
  # Escribe cada DF de la lista en horizontal con espacios
  for (nm in order) {
    if (!is.null(obj_list[[nm]])) {
      df <- as_plain_df(obj_list[[nm]])
      writeData(wb, sheet = sheet_name, x = df,
                startRow = start_row, startCol = current_col,
                withFilter = TRUE)
      current_col <- current_col + ncol(df) + blank_cols + 1  # +1 porque startCol es 1-based
    }
  }
  
  # Si existe "promedio" (double[1]), lo escribimos como tabla aparte a la derecha
  if (!is.null(obj_list[["promedio"]])) {
    prom_df <- data.frame(metrica = "promedio", valor = as.numeric(obj_list[["promedio"]]))
    writeData(wb, sheet = sheet_name, x = prom_df,
              startRow = start_row, startCol = current_col,
              colNames = TRUE)
  }
  
  # Congelar fila 1 (headers)
  freezePane(wb, sheet = sheet_name, firstRow = TRUE)
}

write_df_sheet <- function(wb, sheet_name, df) {
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet = sheet_name, x = as_plain_df(df),
            startRow = 1, startCol = 1, withFilter = TRUE)
  freezePane(wb, sheet = sheet_name, firstRow = TRUE)
}

# ---- Tu export ----
export_financial_excel <- function(path = "salidas_financieras.xlsx",
                                   ingresos_x_intereses_leasing,
                                   gastos_x_intereses_leasing,
                                   promedio_activos_3_years,
                                   ingresos_x_dividendos,
                                   ingresos_operacion,
                                   gastos_operacion,
                                   ingresos_x_honorarios,
                                   gastos_x_honorarios,
                                   ingresos_porta_vr,
                                   gastos_porta_vr,
                                   ingresos_porta_ca,
                                   gastos_porta_ca) {
  
  wb <- createWorkbook()
  
  # Listas (side-by-side)
  write_list_side_by_side(wb, "ingresos_x_intereses_leasing", ingresos_x_intereses_leasing)
  write_list_side_by_side(wb, "gastos_x_intereses_leasing",   gastos_x_intereses_leasing)
  
  write_list_side_by_side(wb, "ingresos_x_dividendos", ingresos_x_dividendos)
  write_list_side_by_side(wb, "ingresos_operacion",    ingresos_operacion)
  write_list_side_by_side(wb, "gastos_operacion",      gastos_operacion)
  
  write_list_side_by_side(wb, "ingresos_x_honorarios", ingresos_x_honorarios)
  write_list_side_by_side(wb, "gastos_x_honorarios",   gastos_x_honorarios)
  
  write_list_side_by_side(wb, "ingresos_porta_vr", ingresos_porta_vr)
  write_list_side_by_side(wb, "gastos_porta_vr",   gastos_porta_vr)
  
  write_list_side_by_side(wb, "ingresos_porta_ca", ingresos_porta_ca)
  write_list_side_by_side(wb, "gastos_porta_ca",   gastos_porta_ca)
  
  # DF directo (una hoja normal)
  write_df_sheet(wb, "promedio_activos_3_years", promedio_activos_3_years)
  
  saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

# ---- Ejecución (asumiendo que esos objetos ya existen en tu ambiente) ----
export_financial_excel(
  path = "reporte_financiero.xlsx",
  ingresos_x_intereses_leasing = ingresos_x_intereses_leasing,
  gastos_x_intereses_leasing   = gastos_x_intereses_leasing,
  promedio_activos_3_years     = promedio_activos_3_years,
  ingresos_x_dividendos        = ingresos_x_dividendos,
  ingresos_operacion           = ingresos_operacion,
  gastos_operacion             = gastos_operacion,
  ingresos_x_honorarios        = ingresos_x_honorarios,
  gastos_x_honorarios          = gastos_x_honorarios,
  ingresos_porta_vr            = ingresos_porta_vr,
  gastos_porta_vr              = gastos_porta_vr,
  ingresos_porta_ca            = ingresos_porta_ca,
  gastos_porta_ca              = gastos_porta_ca
)


ruta_bases <- "Coltefinanciera/SARO/Data_RCP/bases.rds"

# 1) Intentar leer el bases.rds existente desde Azure (si no existe, creamos lista vacía)
tmp_in <- tempfile(fileext = ".rds")
bases <- list()

ok_descarga <- tryCatch({
  storage_download(cont, ruta_bases, tmp_in, overwrite = TRUE)
  TRUE
}, error = function(e) FALSE)

if (ok_descarga) {
  bases <- readRDS(tmp_in)
  if (!is.list(bases)) bases <- list()
}

# 2) Actualizar SOLO df_verro dentro de la lista
bases[["df_verro"]] <- df_verro

# 3) Guardar y subir de nuevo
tmp_out <- tempfile(fileext = ".rds")
saveRDS(bases, tmp_out)

storage_multiupload(cont, tmp_out, ruta_bases)





