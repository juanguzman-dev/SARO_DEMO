# Ingresos Netos ----------------------------------------------------------

fecha_corte_calculo = as.Date('2024-06-30')

# CF ----------------------------------------------------------------------


## Beneficio neto valor razonable ------------------------------------------


### Ingresos portafolio VR -----------------------------------------------

cuentas_ingresos_porta_vr = c(
  "410705", "410805", "411205", "411210", "412505", "412510", "412520", "412805", "412810", "412815",
  "412820", "412895", "412905", "412907", "412910", "412912", "412915", "412917", "412920", "412922",
  "412925", "412927", "412930", "412932", "412935", "412937", "412940", "412942", "412945", "412947",
  "412950", "412952", "412955", "412957", "412960", "413505", "413510", "413515", "413520", "413525",
  "413530", "413535", "413540", "413905", "413907", "413910", "413912", "413915", "413917", "413920",
  "413922", "413925", "413927", "413930", "413932", "413935", "413937", "413940", "413942", "413945",
  "413947", "413950", "413952", "413955", "413957", "413960"
)

promedio_ingresos_porta_vr_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_porta_vr,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_porta_vr = sum(promedio_ingresos_porta_vr_3_years$promedio_anual)


### Gastos portafolio VR -------------------------------------------------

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

promedio_gastos_porta_vr_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_gastos_porta_vr,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = mean(valor_anual,na.rm = T))

gastos_x_porta_vr = sum(promedio_gastos_porta_vr_3_years$promedio_anual)

## Beneficio neto costo amortizado -----------------------------------------


### Ingresos portafolio CA ------------------------------------------------

cuentas_ingresos_porta_ca = c(
  "410305", "410310", "410315", "410320", "410325", "410330", "410335", "410340",
  "410345", "410350", "410355", "410360", "410365", "410370", "410375", "410380",
  "410385", "410390", "410395", "410605", "410610", "411105", "411405", "411410",
  "411420", "411495", "412305", "412310", "412315", "412515", "412525", "412530",
  "412535", "412540", "412545", "412595"
)

promedio_ingresos_porta_ca_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_porta_ca,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_porta_ca = sum(promedio_ingresos_porta_ca_3_years$promedio_anual)


### Gastos portafolio CA --------------------------------------------------

cuentas_gastos_porta_ca = c(
  "510405", "510410", "510415", "510420", "510425", "510430", "510435", "510440", "510445", "510450",
  "510460", "510465", "510470", "510475", "510495", "510705", "511905", "511910", "512305", "512310",
  "512315", "512515", "513505", "513510", "513515", "513520", "513525", "513530", "513535", "513540"
)

promedio_gastos_porta_ca_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_gastos_porta_ca,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = mean(valor_anual,na.rm = T))

gastos_x_porta_ca = sum(promedio_gastos_porta_ca_3_years$promedio_anual)

