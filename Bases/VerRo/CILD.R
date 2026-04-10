# Ingresos Netos ----------------------------------------------------------

fecha_corte_calculo = as.Date('2024-06-30')

# CLID --------------------------------------------------------------------

## Ingresos por intereses y operaciones de leasing -------------------------

cuentas_ingresos_x_intereses_leasing = c(
  "410202", "410204", "410206", "410208", "410210", "410212", "410214", "410216", "410218", "410220",
  "410222", "410224", "410228", "410230", "410232", "410234", "410236", "410238", "410240", "410242",
  "410244", "410246", "410248", "410250", "410295", "410515", "410905", "411005", "411010", "411015",
  "412700", "413005", "413010", "413095", "414505", "414510", "414515", "414595", "418050", "419605",
  "419610", "419615", "419620", "419625", "419630", "419635", "419640"
)

promedio_ingresos_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_x_intereses_leasing,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>%
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_intereses = sum(promedio_ingresos_3_years$promedio_anual)

# El ultimo del año pasado- el del año pasado a ese corte + el último
## Gastos por intereses y operaciones de leasing ---------------------------

cuentas_gastos_x_intereses_leasing = c(
  "510205", "510210", "510215", "510220", "510225", "510230", "510235", "510240", "510295", "510305",
  "510310", "510315", "510320", "510325", "510330", "510335", "510340", "510345", "510350", "510395",
  "510505", "510510", "511005", "511010", "511015", "511020", "511025", "511030", "511035", "511095",
  "512605", "512610", "512705", "513115", "519075"
)

promedio_gastos_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_gastos_x_intereses_leasing,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>% 
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = mean(valor_anual,na.rm = T))

gastos_x_intereses = sum(promedio_gastos_3_years$promedio_anual,na.rm = T)

# Activos que devengan intereses ------------------------------------------

cuentas_activos_intereses = c(
  "1110", "1115", "1404", "1408", "1410", "1412", "1414", "1416", "1418", "160510",
  "160520", "160522", "160530", "160540", "160542", "160810", "160820", "160822", "160830", "160840",
  "160842", "161305", "161310", "161330", "161335", "161355", "163605", "163705", "163710", "163805",
  "163905", "163910", "181605", "181610", "181615", "181620", "181625", "181630", "181635", "181640",
  "181695", "181696"
)

promedio_activos_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_activos_intereses,
         fecha_corte <= fecha_corte_calculo & fecha_corte > fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3) + 1,to = as.Date(fecha_corte_calculo),by = '1 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(year = case_when(row_number() %in% c(1:12) ~ '1',
                          row_number() %in% c(13:24) ~ '2',
                          row_number() %in% c(25:36) ~ '3')) %>% 
  group_by(Cuenta,year) %>% 
  reframe(valor_anual = sum(`Nuevo Saldo`) / 12) %>% 
  group_by(Cuenta) %>% 
  reframe(valor_anual = mean(valor_anual))
  
activos_x_intereses = sum(promedio_activos_3_years$valor_anual)

# Ingresos por dividendos -------------------------------------------------

cuentas_ingresos_x_dividendos = c(
  "411415", "414005", "414010", "415005", "415010", "415015", "415020", "415500", "415800"
)

promedio_dividendos_3_years = df_mayores_arreglado %>% 
  filter(Cuenta %in% cuentas_ingresos_x_dividendos,
         fecha_corte <= fecha_corte_calculo & fecha_corte >= fecha_corte_calculo - years(3)) %>% 
  group_by(Cuenta) %>% 
  filter(month(fecha_corte) %in% c(12,month(max(fecha_corte_calculo)))) %>% 
  tidyr::complete(fecha_corte = ceiling_date(seq(from = as.Date(fecha_corte_calculo) - years(3),to = as.Date(fecha_corte_calculo),by = '6 month'),'month') - days(1)) %>% 
  mutate(`Nuevo Saldo` = ifelse(is.na(`Nuevo Saldo`),0,`Nuevo Saldo`)) %>% 
  arrange(desc(fecha_corte)) %>% 
  mutate(valor_anual = lead(`Nuevo Saldo`) - lead(`Nuevo Saldo`,n = 2) + `Nuevo Saldo`) %>% 
  filter(row_number() %in% c(1,3,5)) %>% 
  reframe(promedio_anual = -mean(valor_anual,na.rm = T))

ingresos_x_dividendos = sum(promedio_dividendos_3_years$promedio_anual)

# CLID --------------------------------------------------------------------

