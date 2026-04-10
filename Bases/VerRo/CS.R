# Ingresos Netos ----------------------------------------------------------

fecha_corte_calculo = as.Date('2024-06-30')

# CS ----------------------------------------------------------------------

## Otros ingresos de operación -------------------------------------------

cuentas_ingresos_operacion = c(
  "419105", "419110", "419205", "419210", "419215", "419220", "419225", "419230", "419235",
  "419295"
)

promedio_ingresos_operacion_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_operacion,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_operacion = sum(promedio_ingresos_operacion_3_years$promedio_anual)


## Otros gastos de operación ---------------------------------------------

cuentas_gastos_operacion = c(
  "513305", "513310", "513315", "513320", "513325", "513330", "513335", "513340", "513345", "513395",
  "517205", "517210", "517215", "517220", "517225", "517230", "517235", "517240", "517245", "517250",
  "517255", "517295", "510297", "510397", "510497", "510597", "511397", "511497", "511597", "511697",
  "511797", "511897", "512097", "512197", "512297", "512497", "512597", "512697", "512797", "513097",
  "513197", "514097", "514597", "514997", "515097", "515197", "515297", "515397", "515497", "515597",
  "515697", "515797", "516097", "516397", "516597", "516997", "517497", "519097", "570597"
)

promedio_gastos_operacion_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_gastos_operacion,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = mean(valor_anual,na.rm = T))

gastos_x_operacion = sum(promedio_gastos_operacion_3_years$promedio_anual)

## Ingresoso por honorarios y comisiones ---------------------------------

cuentas_ingresos_x_honorarios = c(
  "411325", "411330", "411335", "411340", "411345", "411350", "411375", "411382", "411385", "411387",
  "411395", "411502", "411504", "411506", "411508", "411510", "411512", "411514", "411516", "411518",
  "411520", "411522", "411524", "411526", "411528", "411530", "411532", "411534", "411536", "411538",
  "411540", "411542", "411544", "411546", "411548", "411550", "411552", "411554", "411556", "411558",
  "411560", "411561", "411562", "411563", "411564", "411565", "411566", "411567", "411568", "411569",
  "411570", "411571", "411572", "411573", "411574", "411575", "411576", "411577", "411578", "411579",
  "411580", "411595", "411700", "419505", "419510", "419595"
)

promedio_ingresos_honorarios_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_x_honorarios,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_honorarios = sum(promedio_ingresos_honorarios_3_years$promedio_anual)


## Gastos por honorarios y comisiones -------------------------------------

cuentas_gastos_x_honorarios = c(
  "511305", "511310", "511315", "511320", "511325", "511330", "511335", "511340", "511345", "511395",
  "511503", "511506", "511509", "511512", "511515", "511518", "511521", "511524", "511527", "511530",
  "511533", "511536", "511539", "511542", "511545", "511548", "511551", "511554", "511557", "511560",
  "511563", "511566", "511569", "511595"
)

promedio_gastos_honorarios_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_gastos_x_honorarios,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = mean(valor_anual,na.rm = T))

gastos_x_honorarios = sum(promedio_gastos_honorarios_3_years$promedio_anual)
