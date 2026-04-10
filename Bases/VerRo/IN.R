# Cálculo del CLID --------------------------------------------------------

corte_verro = as.Date('2024-05-31')

promedios_moviles = df_mayores_arreglado %>% 
  filter(fecha_corte <= corte_verro,
         fecha_corte >= corte_verro - years(3)) %>% 
  group_by(Cuenta,Descripción) %>% 
  summarise_by_time(.date_var = fecha_corte,.by = 'year',
                    saldo = sum(`Nuevo Saldo`,na.rm = T))

  

ingresos_1 = 1
ingresos_2 = 1
ingresos_3 = 1

ingresos_x_intereses = mean(ingresos_1,ingresos_2,ingresos_3)

gastos_x_intereses = 9
activos_devengan_intereses = 5
ingresos_x_dividendos = 4

CLID = min(c(ingresos_x_intereses - gastos_x_intereses),
           0.025*activos_devengan_intereses) + ingresos_x_dividendos
