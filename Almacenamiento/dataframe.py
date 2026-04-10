import pandas as pd
from pandas.tseries.offsets import MonthBegin
import os
import pyodbc
from azure.storage.blob import BlobServiceClient
from alive_progress import alive_bar
import tempfile

def cargar_honor(codigos):

    df = pd.read_excel('CALCULADORA VERO BALANCES CAJA HONOR.xlsx', usecols='D:J', sheet_name='Hoja1')
    df['FECHA_CORTE'] = pd.to_datetime(df['FECHA_CORTE'])

    # Extraer el año y el mes y crear nuevas columnas
    df['Año'] = df['FECHA_CORTE'].dt.year
    df['Mes'] = df['FECHA_CORTE'].dt.month

    filtro = df['CUENTA'].isin(codigos)

    df3 = df[filtro]

    df3['Fecha_orden'] = pd.to_datetime(
        df3[['Año', 'Mes']].rename(columns={'Año': 'year', 'Mes': 'month'}).assign(day=1)
    )

    df3 = df3.rename(columns={'CUENTA':'Cuenta', 'VALOR':'Nuevo Saldo'})  


    # Ordenar el DataFrame por la nueva columna de fecha
    df3 = df3.sort_values(by='Fecha_orden').reset_index(drop=True)

    return df3

#Esta funcion no tiene la barra de carga
def cargar_dataframe1(codigos):
    # Conexión al servicio de Azure Blob
    connect_str = 'DefaultEndpointsProtocol=https;AccountName=pronuscontrolprdstgeacct;AccountKey=Nrzu/ZzrHutwj+GbzU4GGXuF6uXgdixUE28ZLzw5xeJ6L2GqUtwFtGSewEr5i34OOGacAT7hSHOo+AStt7TU3g==;EndpointSuffix=core.windows.net'
    blob_service_client = BlobServiceClient.from_connection_string(connect_str)
    container_client = blob_service_client.get_container_client(container='rcp')
    
    # Crear un directorio temporal para almacenar los archivos descargados
    with tempfile.TemporaryDirectory() as temp_dir:
        # Lista de blobs en el contenedor que coincidan con el patrón deseado
        blob_list = container_client.list_blobs(name_starts_with="Coltefinanciera/SARO/Mayores/")
        
        # Descargar cada archivo en el directorio temporal
        for blob in blob_list:
            blob_client = blob_service_client.get_blob_client(container='rcp', blob=blob.name)
            file_name = os.path.basename(blob.name)
            temp_file_path = os.path.join(temp_dir, file_name)
            
            with open(file=temp_file_path, mode="wb") as temp_file:
                download_stream = blob_client.download_blob()
                temp_file.write(download_stream.readall())

        # Obtener una lista de archivos descargados en el directorio temporal
        archivos = [f for f in os.listdir(temp_dir) if f.endswith('.xlsx')]

        dataframes = []
        for archivo in archivos:
            df = pd.read_excel(os.path.join(temp_dir, archivo), header=3, usecols='A:G')
            fecha = archivo[12:-5]
            df['Fecha'] = fecha
            dataframes.append(df)

        libro_colte = pd.concat(dataframes, ignore_index=True)
        libro_colte['Mes'] = libro_colte['Fecha'].apply(lambda x: x.split()[0])
        libro_colte['Año'] = libro_colte['Fecha'].apply(lambda x: x.split()[1])

        meses = {
            'ENERO': 1, 'FEBRERO': 2, 'MARZO': 3, 'ABRIL': 4,
            'MAYO': 5, 'JUNIO': 6, 'JULIO': 7, 'AGOSTO': 8,
            'SEPTIEMBRE': 9, 'OCTUBRE': 10, 'NOVIEMBRE': 11, 'DICIEMBRE': 12
        }

        # Mapear los meses a números
        libro_colte['Mes_num'] = libro_colte['Mes'].map(meses)

        libro_colte['Fecha_orden'] = pd.to_datetime(
            libro_colte[['Año', 'Mes_num']].rename(columns={'Año': 'year', 'Mes_num': 'month'}).assign(day=1)
        )

        # Ordenar el DataFrame por la nueva columna de fecha
        libro_colte = libro_colte.sort_values(by='Fecha_orden').reset_index(drop=True)

        filtro = libro_colte['Cuenta'].isin(codigos)

        df = libro_colte[filtro]

        return df


def cargar_dataframe(codigos, connect_str):
    blob_service_client = BlobServiceClient.from_connection_string(connect_str)
    container_client = blob_service_client.get_container_client(container='rcp')
    
    # Crear un directorio temporal para almacenar los archivos descargados
    with tempfile.TemporaryDirectory() as temp_dir:
        # Lista de blobs en el contenedor que coincidan con el patrón deseado
        blob_list = container_client.list_blobs(name_starts_with="Coltefinanciera/SARO/Mayores/")
        
        # Contar el número de blobs para la barra de progreso
        blob_count = sum(1 for _ in blob_list)
        blob_list = container_client.list_blobs(name_starts_with="Coltefinanciera/SARO/Mayores/")

        # Descargar cada archivo en el directorio temporal con una barra de progreso
        with alive_bar(blob_count, title="Descargando archivos") as bar:
            for blob in blob_list:
                blob_client = blob_service_client.get_blob_client(container='rcp', blob=blob.name)
                file_name = os.path.basename(blob.name)
                temp_file_path = os.path.join(temp_dir, file_name)
                
                with open(file=temp_file_path, mode="wb") as temp_file:
                    download_stream = blob_client.download_blob()
                    temp_file.write(download_stream.readall())
                
                # Actualizar la barra de progreso
                bar()

        # Obtener una lista de archivos descargados en el directorio temporal
        archivos = [f for f in os.listdir(temp_dir) if f.endswith('.xlsx')]

        dataframes = []
        for archivo in archivos:
            df = pd.read_excel(os.path.join(temp_dir, archivo), header=3, usecols='A:G')
            fecha = archivo[12:-5]
            df['Fecha'] = fecha
            dataframes.append(df)

        libro_colte = pd.concat(dataframes, ignore_index=True)
        libro_colte['Mes'] = libro_colte['Fecha'].apply(lambda x: x.split()[0])
        libro_colte['Año'] = libro_colte['Fecha'].apply(lambda x: x.split()[1])

        meses = {
            'ENERO': 1, 'FEBRERO': 2, 'MARZO': 3, 'ABRIL': 4,
            'MAYO': 5, 'JUNIO': 6, 'JULIO': 7, 'AGOSTO': 8,
            'SEPTIEMBRE': 9, 'OCTUBRE': 10, 'NOVIEMBRE': 11, 'DICIEMBRE': 12
        }

        # Mapear los meses a números
        libro_colte['Mes_num'] = libro_colte['Mes'].map(meses)

        libro_colte['Fecha_orden'] = pd.to_datetime(
            libro_colte[['Año', 'Mes_num']].rename(columns={'Año': 'year', 'Mes_num': 'month'}).assign(day=1)
        )

        # Ordenar el DataFrame por la nueva columna de fecha
        libro_colte = libro_colte.sort_values(by='Fecha_orden').reset_index(drop=True)

        filtro = libro_colte['Cuenta'].isin(codigos)

        df = libro_colte[filtro]

        return df


def add_zeros(cuenta):
    
    if len(cuenta) < 6:
        return cuenta + "00"
    return cuenta


def activos_df(df, codigos):

    filtro = df['Cuenta'].isin(codigos)
    resultado = df[filtro]
    resultado['Nuevo Saldo'] = pd.to_numeric(resultado['Nuevo Saldo'], errors='coerce')

    #resultado['Nuevo Saldo'] = resultado['Nuevo Saldo'].abs()
    pivot_table = resultado.pivot_table(
        index='Fecha', 
        columns='Cuenta',
        values='Nuevo Saldo',
        aggfunc='sum', 
        fill_value=0
    )

    pivot_table['Total Saldo'] = pivot_table.sum(axis=1)

    return pivot_table

# Funcion para filtrar el df a los ultimos 3 años --------------------------------------
def dataframe_filtrado(df, year, i):

    ultimo_mes = df['Fecha_orden'].max()

    # Generar el rango de fechas de los últimos 3 años o el ultimo año
    if year == False:
        rango_fechas = pd.date_range(start=ultimo_mes - pd.DateOffset(years=i) + MonthBegin(1), end=ultimo_mes, freq='MS')
        sub_df = df[df['Fecha_orden'].isin(rango_fechas)]
    
    else:
        rango_fechas = pd.date_range(start=ultimo_mes - pd.DateOffset(years=i) + MonthBegin(1), end=ultimo_mes - pd.DateOffset(years=i-1), freq='MS')
        sub_df = df[df['Fecha_orden'].isin(rango_fechas)]

    fechas_faltantes = set(rango_fechas) - set(sub_df['Fecha_orden'])

    if fechas_faltantes:
        print(f"Faltan los siguientes meses en el rango de fechas: {sorted(fechas_faltantes)}")
        j = False
    else:
        print("Todos los meses están presentes en el rango.")
        j = True

    return sub_df, j

# Tabla Pivot --------------------------------------------------------------

def tabla_pivot(df, codigos):
    filtro = df['Cuenta'].isin(codigos)

    # Filtrar el DataFrame
    df = df[filtro]

    df2 = df.groupby(['Cuenta', 'Fecha_orden']).agg({'Nuevo Saldo':'sum'}).reset_index()

    tabla_pivot = df2.pivot_table(index=['Fecha_orden'], columns='Cuenta', values='Nuevo Saldo', fill_value=0)

    diferencias = tabla_pivot.diff()

    # Ajustar para que el primer mes de cada año mantenga su valor original
    for year in range(tabla_pivot.index.year.min(), tabla_pivot.index.year.max() + 1):
        # Obtener el primer mes disponible para cada año
        primer_mes = tabla_pivot.loc[tabla_pivot.index.year == year].first_valid_index()
        if primer_mes:
            diferencias.loc[primer_mes] = tabla_pivot.loc[primer_mes]

    df_normal = diferencias.stack().reset_index()
    df_normal.columns = ['Fecha_orden', 'Cuenta', 'Nuevo Saldo']  

    df_normal['Año'] = df_normal['Fecha_orden'].dt.year
    df_normal['Mes_num'] = df_normal['Fecha_orden'].dt.month

    meses = {
        1: 'ENERO', 2:'FEBRERO', 3: 'MARZO', 4:'ABRIL',
        5:'MAYO', 6:'JUNIO', 7:'JULIO', 8:'AGOSTO',
        9:'SEPTIEMBRE', 10:'OCTUBRE', 11:'NOVIEMBRE', 12: 'DICIEMBRE'
    }

    # Mapear los meses a números
    df_normal['Mes'] = df_normal['Mes_num'].map(meses)

    df_normal['Fecha'] = df_normal['Mes'] + " " + df_normal['Año'].astype(str)

    return df_normal


def suma_variables(df, codigo, lista):
    filtro = df['Cuenta'].isin(codigo)
    resultado = df[filtro]
    suma = resultado['Nuevo Saldo'].sum()
    lista.append(suma)

    return lista


# CONECCIÓN CON SQL SERVER ------------------------------------------------


def cargar_EROS():
    
    # Configurar los detalles de la conexión
    connection_string = (
        "Driver={ODBC Driver 17 for SQL Server};"
        "Server=coltefinanciera-rcp-server.database.windows.net;"
        "Database=ColtefinancieraDBpruebas;"
        "UID=admin_colte;"
        "PWD=Pronus2024*;"
    )

    # Conectar a la base de datos
    try:
        con_pronus_dg = pyodbc.connect(connection_string)
        print("Conexión establecida exitosamente.")
        
        # Descargar una tabla
        query = "SELECT ID_Ero, Proceso, FechaRegistro, Pneta, QBruta FROM EROS"
        eros = pd.read_sql_query(query, con_pronus_dg)
        print("Tabla descargada exitosamente.")

    
        con_pronus_dg.close()

    except pyodbc.Error as e:
        print("Error al conectar a la base de datos:", e)

    return eros
