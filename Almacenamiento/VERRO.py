import pandas as pd
import numpy as np
from datetime import datetime
import sys
import dataframe
from azure.storage.blob import BlobServiceClient


# Listas de códigos
ingresos_intereses = [
410202, 410204, 410206, 410208, 410210, 410212, 410214, 410216, 410218, 410220,
410222, 410224, 410228, 410230, 410232, 410234, 410236, 410238, 410240, 410242,
410244, 410246, 410248, 410250, 410295, 410515, 410905, 411005, 411010, 411015,
412700, 413005, 413010, 413095, 414505, 414510, 414515, 414595, 418050, 419605,
419610, 419615, 419620, 419625, 419630, 419635, 419640
]

gastos_intereses = [
510205, 510210, 510215, 510220, 510225, 510230, 510235, 510240, 510295, 510305,
510310, 510315, 510320, 510325, 510330, 510335, 510340, 510345, 510350, 510395,
510505, 510510, 511005, 511010, 511015, 511020, 511025, 511030, 511035, 511095,
512605, 512610, 512705, 513115, 519075
]

activos_devengan = [
1110, 1115, 1404, 1408, 1410, 1412, 1414, 1416, 1418, 160510,
160520, 160522, 160530, 160540, 160542, 160810, 160820, 160822, 160830, 160840,         #Cambiar no es acumulativo
160842, 161305, 161310, 161330, 161335, 161355, 163605, 163705, 163710, 163805,
163905, 163910, 181605, 181610, 181615, 181620, 181625, 181630, 181635, 181640,
181695, 181696
]

dividendos = [
411415, 414005, 414010, 415005, 415010, 415015, 415020, 415500, 415800
]


ingresos_operacion = [
419105, 419110, 419205, 419210, 419215, 419220, 419225, 419230, 419235,
419295
]

gastos_operacion = [
    513305, 513310, 513315, 513320, 513325, 513330, 513335, 513340, 513345, 513395,
    517205, 517210, 517215, 517220, 517225, 517230, 517235, 517240, 517245, 517250,
    517255, 517295, 510297, 510397, 510497, 510597, 511397, 511497, 511597, 511697,
    511797, 511897, 512097, 512197, 512297, 512497, 512597, 512697, 512797, 513097,
    513197, 514097, 514597, 514997, 515097, 515197, 515297, 515397, 515497, 515597,
    515697, 515797, 516097, 516397, 516597, 516997, 517497, 519097, 570597
]

ingresos_honorarios = [
411325, 411330, 411335, 411340, 411345, 411350, 411375, 411382, 411385, 411387,
411395, 411502, 411504, 411506, 411508, 411510, 411512, 411514, 411516, 411518,
411520, 411522, 411524, 411526, 411528, 411530, 411532, 411534, 411536, 411538,
411540, 411542, 411544, 411546, 411548, 411550, 411552, 411554, 411556, 411558,
411560, 411561, 411562, 411563, 411564, 411565, 411566, 411567, 411568, 411569,
411570, 411571, 411572, 411573, 411574, 411575, 411576, 411577, 411578, 411579,
411580, 411595, 411700, 419505, 419510, 419595
]

gastos_honorarios = [
511305, 511310, 511315, 511320, 511325, 511330, 511335, 511340, 511345, 511395,
511503, 511506, 511509, 511512, 511515, 511518, 511521, 511524, 511527, 511530,
511533, 511536, 511539, 511542, 511545, 511548, 511551, 511554, 511557, 511560,
511563, 511566, 511569, 511595
]


ingresos_portafolio_VR = [
    410705, 410805, 411205, 411210, 412505, 412510, 412520, 412805, 412810, 412815,
    412820, 412895, 412905, 412907, 412910, 412912, 412915, 412917, 412920, 412922,
    412925, 412927, 412930, 412932, 412935, 412937, 412940, 412942, 412945, 412947,
    412950, 412952, 412955, 412957, 412960, 413505, 413510, 413515, 413520, 413525,
    413530, 413535, 413540, 413905, 413907, 413910, 413912, 413915, 413917, 413920,
    413922, 413925, 413927, 413930, 413932, 413935, 413937, 413940, 413942, 413945,
    413947, 413950, 413952, 413955, 413957, 413960
]

gastos_portafolio_VR = [
    510605, 510805, 511205, 511210, 512505, 512510, 512520, 512805, 512810, 512815,
    512820, 512895, 512905, 512907, 512910, 512912, 512915, 512917, 512920, 512922,
    512925, 512927, 512930, 512932, 512935, 512937, 512940, 512942, 512945, 512947,
    512950, 512952, 512955, 512957, 512960, 513505, 513510, 513515, 513520, 513525,
    513530, 513535, 513540, 513905, 513907, 513910, 513912, 513915, 513917, 513920,
    513922, 513925, 513927, 513930, 513932, 513935, 513937, 513940, 513942, 513945,
    513947, 513950, 513952, 513955, 513957, 513960
]

ingresos_portafolio_CA = [
    410305, 410310, 410315, 410320, 410325, 410330, 410335, 410340,
    410345, 410350, 410355, 410360, 410365, 410370, 410375, 410380,
    410385, 410390, 410395, 410605, 410610, 411105, 411405, 411410,
    411420, 411495, 412305, 412310, 412315, 412515, 412525, 412530,
    412535, 412540, 412545, 412595
]

gastos_portafolio_CA = [
    510405, 510410, 510415, 510420, 510425, 510430, 510435, 510440, 510445, 510450,
    510460, 510465, 510470, 510475, 510495, 510705, 511905, 511910, 512305, 512310,
    512315, 512515, 513505, 513510, 513515, 513520, 513525, 513530, 513535, 513540
]


# CODIGOS 1 CON ACTIVOS CODIGOS 2 SIN ACTIVOS
codigos1 = ingresos_intereses + gastos_intereses + activos_devengan + dividendos + ingresos_operacion + gastos_operacion + ingresos_honorarios + gastos_honorarios + ingresos_portafolio_VR + gastos_portafolio_VR + ingresos_portafolio_CA + gastos_portafolio_CA
codigos2 = ingresos_intereses + gastos_intereses + dividendos + ingresos_operacion + gastos_operacion + ingresos_honorarios + gastos_honorarios + ingresos_portafolio_VR + gastos_portafolio_VR + ingresos_portafolio_CA + gastos_portafolio_CA


# Cargar el archivo Excel ESTO SE CARGA DESDE EL LOCAL CAMBIAR A AZURE

connect_str = 'DefaultEndpointsProtocol=https;AccountName=pronuscontrolprdstgeacct;AccountKey=Nrzu/ZzrHutwj+GbzU4GGXuF6uXgdixUE28ZLzw5xeJ6L2GqUtwFtGSewEr5i34OOGacAT7hSHOo+AStt7TU3g==;EndpointSuffix=core.windows.net'
libro_colte_historico = dataframe.cargar_dataframe(codigos1, connect_str)

#libro_colte_historico = dataframe.cargar_honor(codigos1)

# libro_colte_historico['Cuenta'] = libro_colte_historico['Cuenta'].astype(str)
# libro_colte_historico['Cuenta'] = libro_colte_historico['Cuenta'].apply(dataframe.add_zeros)

VERROS = {}

# Cargar eros

eros = dataframe.cargar_EROS()

# Convertir la columna 'FechaRegistro' en datetime si aún no lo está
eros['FechaRegistro'] = pd.to_datetime(eros['FechaRegistro'])

eros['Año'] = eros['FechaRegistro'].dt.year

ero = True

# Agrupar por año y sumar las pérdidas
perdidas_por_año = eros.groupby('Año')['QBruta'].sum()

promedio_perdidas = perdidas_por_año.mean()                               #PREGUNTAR  Cuantia Neta? Bruta? perdida por año? perdida historica?
#promedio_perdidas = eros['QBruta'].mean()

activos_df = dataframe.activos_df(libro_colte_historico, activos_devengan)

libro_colte_3_años, j = dataframe.dataframe_filtrado(libro_colte_historico, False, 3)

IN_list = []
CILD_list = []
CS_list = []
CF_list = []
CRO_list = []
IPI_list = []
Verro_list = []
fecha_list = []

while j == True:

    # Convertir las columnas 'Cuenta' y 'Nuevo Saldo' a numéricas usando .loc
    libro_colte_3_años.loc[:, 'Cuenta'] = pd.to_numeric(libro_colte_3_años['Cuenta'], errors='coerce')
    libro_colte_3_años.loc[:, 'Nuevo Saldo'] = pd.to_numeric(libro_colte_3_años['Nuevo Saldo'], errors='coerce')

    filtro = libro_colte_3_años['Cuenta'].isin(activos_devengan)
    #activos_df = libro_colte_3_años[filtro]
    #activos_df = activos_df[['Fecha_orden', 'Cuenta', 'Nuevo Saldo', 'Año', 'Mes_num', 'Mes', 'Fecha']]
    #activos_df = activos_df[['Fecha_orden', 'Cuenta', 'Nuevo Saldo', 'Año', 'Mes']]
    #activos_df = dataframe.prueba(activos_df)


    libro_colte_3_años = dataframe.tabla_pivot(libro_colte_3_años, codigos1)

    #libro_colte_3_años = pd.concat([libro_colte_3_años, activos_df], ignore_index=True)


    # Filtrar el dataframe para el ultimo año de los ultimos 3 años

    suma_ingresos_intereses_array = []
    suma_gastos_intereses_array = []
    suma_activos_array = []
    suma_dividendos_array = []

    suma_ingresos_operacion_array = []
    suma_gastos_operacion_array = []
    suma_ingresos_honorarios_array = []
    suma_gastos_honorarios_array = []

    suma_neto_ingresos_VR_array = []
    suma_neto_gastos_VR_array = []
    suma_neto_ingresos_CA_array = []
    suma_neto_gastos_CA_array = []


    year = True

    for i in range(1,4):

        libro_colte, j = dataframe.dataframe_filtrado(libro_colte_3_años, year, i)
        #(libro_colte['Fecha'].unique())
        #print('----------------------------------------------------')


        # CILD  --------------------------------------------

        # Crear un filtro usando las listas de códigos

        suma_ingresos_intereses_array = dataframe.suma_variables(libro_colte, ingresos_intereses, suma_ingresos_intereses_array)
        suma_gastos_intereses_array = dataframe.suma_variables(libro_colte, gastos_intereses, suma_gastos_intereses_array)



        #suma_activos_array = dataframe.suma_variables(libro_colte, activos_devengan, suma_activos_array)

        valor_activo = activos_df.loc[libro_colte.iloc[-1]['Fecha']]['Total Saldo']
        suma_activos_array.append(valor_activo)
        print("VALOR ACTIVO",libro_colte.iloc[-1]['Fecha'], valor_activo)

        suma_dividendos_array = dataframe.suma_variables(libro_colte, dividendos, suma_dividendos_array)



        # CS --------------------------------------------------------------------

        suma_ingresos_operacion_array = dataframe.suma_variables(libro_colte, ingresos_operacion, suma_ingresos_operacion_array)
        suma_gastos_operacion_array = dataframe.suma_variables(libro_colte, gastos_operacion, suma_gastos_operacion_array)

        suma_ingresos_honorarios_array = dataframe.suma_variables(libro_colte, ingresos_honorarios, suma_ingresos_honorarios_array)
        suma_gastos_honorarios_array = dataframe.suma_variables(libro_colte, gastos_honorarios, suma_gastos_honorarios_array)



        # Componente Financiero --------------------------------------------------

        suma_neto_ingresos_VR_array = dataframe.suma_variables(libro_colte, ingresos_portafolio_VR, suma_neto_ingresos_VR_array)
        suma_neto_gastos_VR_array = dataframe.suma_variables(libro_colte, gastos_portafolio_VR, suma_neto_gastos_VR_array)
        suma_neto_ingresos_CA_array = dataframe.suma_variables(libro_colte, ingresos_portafolio_CA, suma_neto_ingresos_CA_array)
        suma_neto_gastos_CA_array = dataframe.suma_variables(libro_colte, gastos_portafolio_CA, suma_neto_gastos_CA_array)



    # Convertir las listas a array
    suma_ingresos_intereses_array = abs(np.array(suma_ingresos_intereses_array))
    suma_gastos_intereses_array = abs(np.array(suma_gastos_intereses_array))
    suma_activos_array = abs(np.array(suma_activos_array))
    suma_dividendos_array = abs(np.array(suma_dividendos_array))

    suma_ingresos_operacion_array = abs(np.array(suma_ingresos_operacion_array))
    suma_gastos_operacion_array = abs(np.array(suma_gastos_operacion_array))
    suma_ingresos_honorarios_array = abs(np.array(suma_ingresos_honorarios_array))
    suma_gastos_honorarios_array = abs(np.array(suma_gastos_honorarios_array))

    suma_neto_ingresos_VR_array = abs(np.array(suma_neto_ingresos_VR_array))
    suma_neto_gastos_VR_array = abs(np.array(suma_neto_gastos_VR_array))
    suma_neto_ingresos_CA_array = abs(np.array(suma_neto_ingresos_CA_array))
    suma_neto_gastos_CA_array = abs(np.array(suma_neto_gastos_CA_array))




    # Calcular los ingresos netos y calcular el promedio de los tres años
    ingresos_netos = abs(suma_ingresos_intereses_array - suma_gastos_intereses_array)


    ingresos_netos_avg = np.average(ingresos_netos)
    suma_activos_avg = np.average(suma_activos_array)
    suma_dividendos_avg = np.average(suma_dividendos_array)

    ingresos_operacion_avg = np.average(suma_ingresos_operacion_array)
    gastos_operacion_avg = np.average(suma_gastos_operacion_array)
    ingresos_honorarios_avg = np.average(suma_ingresos_honorarios_array)
    gastos_honorarios_avg = np.average(suma_gastos_honorarios_array)

    portafolio_inv_VR_avg = np.average(suma_neto_ingresos_VR_array - suma_neto_gastos_VR_array)
    portafolio_inv_CA_avg = np.average(suma_neto_ingresos_CA_array - suma_neto_gastos_CA_array)
    print(f'ACTIVOSSSS {suma_activos_array} Y PROMEDIO {suma_activos_avg}')
    print("")
    print(f"Portafolio VA ingresos {suma_neto_ingresos_VR_array}, gastos {suma_neto_gastos_VR_array}, resta y promedio {portafolio_inv_VR_avg}")
    print("")
    print(f"Portafolio CA ingresos {suma_neto_ingresos_CA_array}, gastos {suma_neto_gastos_CA_array}, resta y promedio {portafolio_inv_CA_avg}")
    print("")
    print(f"Ingresos netos por año: {ingresos_netos}, Ingresos: {suma_ingresos_intereses_array}, gastos: {suma_gastos_intereses_array}")
    print("")
    print('Ingresos Netos: ', ingresos_netos_avg, 'Activos que devengan: ', suma_activos_avg, 'dividendos: ', suma_dividendos_avg)
    print("")
    print(f"Promedio de ingresos operación: {ingresos_operacion_avg}, gastos operacion: {gastos_operacion_avg}, ingresos honorarios: {ingresos_honorarios_avg}, gastos honorarios: {gastos_honorarios_avg}")
    print("")
    CILD = min(ingresos_netos_avg, 0.0225*suma_activos_avg) + suma_dividendos_avg
    print('El CILD es: ',CILD)
    CILD_list.append(CILD)

    #print(f'ingresos operación {ingresos_operacion_avg} gastos operacion {gastos_operacion_avg}')
    CS = max(ingresos_operacion_avg, gastos_operacion_avg) + max(ingresos_honorarios_avg, gastos_honorarios_avg)
    print('El componente de servicio (CS) es: ', CS)
    CS_list.append(CS)

    CF = abs(portafolio_inv_VR_avg) + abs(portafolio_inv_CA_avg)
    print('El componente financiero (CF) es: ', CF)
    CF_list.append(CF)


    # Tratamiento del indicador de negocio ------------------------------------------

    IN = CILD + CS + CF

    print('El indicador de negocio (IN) es: ', IN)
    IN_list.append(IN)


    #   Añadir a la lista si es necesario
    años = [2021, 2022, 2023]
    ipc = [0.0562, 0.1312, 0.0928]


    intervalo = 3e12

    fecha_actual = datetime.now()
    año_actual = fecha_actual.year
    mes_actual = fecha_actual.month

    if int(libro_colte_3_años.iloc[-1]['Año']) > 2021:
        if año_actual > años[-1] + 1:
            sys.exit('Digite el ultimo IPC y año en la lista')

        # Calcula la diferencia de años desde 2021
        dif = int(libro_colte_3_años.iloc[-1]['Año']) - 2021

        for i in range(dif):
            intervalo *= (1 + ipc[i])

    intervalo = np.ceil(intervalo/1E9)*1E9


    #print(IN/1E12)

    if IN >= intervalo:
        IN = IN - intervalo
        CRO = 0.15
        CIN = IN * CRO + intervalo * 0.12
    else:
        CRO = 0.12
        CIN = IN * CRO
    #CIN = IN * 0.12
    CRO_list.append(CRO)

    print('El componenete de indicador de negocio (CIN) es: ', CIN)

    # Componenete de perdida ---------------------------------------------------

    # Calcular el Componente de Pérdida (CP)
    CP = 15 * promedio_perdidas

    print(f"Componente de Pérdida (CP): {CP}")

    try:
        C = CP/CIN
    except ZeroDivisionError:
        print("No se puede dividir en cero")


    if C >= 0 and C <= 0.2:
        IPI = 0.7
    elif C > 0.2 and C <= 0.4:
        IPI = 0.8
    elif C > 0.4 and C <= 0.7:
        IPI = 0.9
    elif C > 0.7 and C <= 1:
        IPI = 1
    elif C > 1 and C <= 1.4:
        IPI = 1.1
    elif C > 1.4 and C <= 1.8:
        IPI = 1.2
    elif C > 1.8 and C <= 2.3:
        IPI = 1.3
    elif C > 2.3 and C <= 2.9:
        IPI = 1.4
    elif C > 2.9 and C <= 3.6:
        IPI = 1.5
    elif C > 3.6 and C <= 4.4:
        IPI = 1.6
    else:
        IPI = 1.7

    if IPI < 1.5:
        IPI = 1.5
    print('IPI actual: ', IPI)
    IPI_list.append(IPI)

    if año_actual >= 2026:                #PREGUNTAR
        sys.exit('Verifique el nuevo IPI segun la norma')

    print('C: ', C)
    #IPI = 1.5
    VERRO = CIN*IPI
    Verro_list.append(VERRO)
    fecha_list.append(libro_colte_3_años.iloc[-1]['Fecha'])
    #VERRO = CIN*1.5

    VERROS[libro_colte_3_años.iloc[-1]['Fecha']] = float(VERRO)


    print(f"El VERRO para {libro_colte_3_años.iloc[-1]['Fecha']} es : {VERRO}")



    ultimo_mes = libro_colte_historico['Fecha_orden'].dt.to_period('M').max()
    print("Último mes en el DataFrame:", ultimo_mes)

    libro_colte_historico = libro_colte_historico[libro_colte_historico['Fecha_orden'].dt.to_period('M') != ultimo_mes]

    year = False
    libro_colte_3_años, j = dataframe.dataframe_filtrado(libro_colte_historico, year, 3)
    print('-------------------------------------')

print("Los VERROS son: ", VERROS)

data = {'CILD': CILD_list, 'CS': CS_list, 'CF': CF_list, 'IN': IN_list, 'CRO': CRO_list, 'IPI': IPI_list,
        'VERRO': Verro_list, 'Fecha': fecha_list}

df_verro = pd.DataFrame(data= data)
df_verro.to_excel('verro.xlsx', index=False)

# SUBIR A AZURE ---------------------------------------------------------------

blob_service_client = BlobServiceClient.from_connection_string(connect_str)
container_client = blob_service_client.get_container_client(container='rcp')
with open('verro.xlsx', mode="rb") as data:
    blob_client = container_client.upload_blob(name="Coltefinanciera/SARO/Verro/verro.xlsx", data=data, overwrite=True)
    print('El archivo se subio exitosamente')